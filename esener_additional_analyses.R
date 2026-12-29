## ESENER 2024 (GESIS ZA9058): additional analyses
## A  Hazard-matched gaps, 20+ employees, all six organisational factors
## B  Sensitivity analyses reporting every organisational term
## C  Neither a stress action plan nor any preventive measure (exploratory)
## D  Number of internal arrangements in place, 0 to 5 (exploratory)
## E  Coverage of psychosocial aspects in risk assessment (exploratory)
## F  Coverage finding: sensitivity analyses and standardised predictions
## G  Coverage finding: specificity, matched gaps and country estimates (exploratory)
## The script is self-contained: open it in RStudio and click Source.
## The data preparation is copied unchanged from esener_main_analysis.R.

## 0. Setup
## Data are read from the Downloads folder and results are saved there
home      <- Sys.getenv("USERPROFILE", unset = path.expand("~"))
downloads <- file.path(home, "Downloads")
found <- list.files(downloads, pattern = "^ZA9058.*\\.dta$", full.names = TRUE, ignore.case = TRUE)
if (length(found) == 0)
  found <- list.files(downloads, pattern = "^ZA9058.*\\.dta$", full.names = TRUE,
                      ignore.case = TRUE, recursive = TRUE)
if (length(found) == 1) {
  data_path <- found
} else {
  message("Please select the ESENER 2024 .dta file in the window that opens.")
  data_path <- file.choose()
}
out_dir   <- file.path(downloads, "ESENER_additional_results")
wvar      <- "estprop"             # pooled cross-national establishment weight
set.seed(20241119)

pkgs <- c("haven", "dplyr", "tidyr", "survey", "lme4", "sandwich",
          "ggplot2", "MASS", "mice")
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(need) > 0) install.packages(need)
## MASS and mice are called with :: and not attached (both mask common functions)
invisible(lapply(setdiff(pkgs, c("MASS", "mice")), library, character.only = TRUE))
options(survey.lonely.psu = "adjust")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

## 1. Load and recode
raw <- haven::read_dta(data_path)
dat <- haven::as_factor(raw)          # value labels become factor levels
message("Rows: ", nrow(dat), " | Columns: ", ncol(dat))

## Keep the study number, version and DOI stored inside the file, since the
## version in the file can differ from the one in the file name.
ds_info <- unlist(lapply(intersect(c("za_nr", "version", "doi"), names(dat)),
                         function(v) paste0(v, ": ", paste(unique(as.character(dat[[v]])),
                                                           collapse = ", "))))
ds_info <- c(paste0("File read: ", basename(data_path)), ds_info)
writeLines(ds_info, file.path(out_dir, "dataset_version.txt"))
message(paste(ds_info, collapse = " | "))

yn <- function(x) {                   # Yes/No factor to 1/0, anything else NA
  x <- as.character(x)
  dplyr::case_when(x == "Yes" ~ 1L, x == "No" ~ 0L, TRUE ~ NA_integer_)
}
yn_fac <- function(x, lev = c("Yes", "No")) {
  x <- as.character(x)
  factor(ifelse(x %in% c("Yes", "No"), x, NA_character_), levels = lev)
}
role_short <- function(x) {
  x <- as.character(x)
  dplyr::case_when(
    startsWith(x, "Owner of a firm")          ~ "Owner / managing director",
    startsWith(x, "Manager without specific") ~ "Manager, no OSH tasks",
    startsWith(x, "Manager with specific")    ~ "Manager with OSH tasks",
    startsWith(x, "OSH specialist")           ~ "OSH specialist",
    startsWith(x, "Employee representative")  ~ "Employee representative",
    startsWith(x, "Another employee")         ~ "Other employee in charge",
    startsWith(x, "External OSH")             ~ "External consultant",
    TRUE ~ NA_character_)
}

sector_lab <- c(
  "A"                = "Agriculture (A)",
  "B, D, E, F"       = "Mining, utilities, construction (B,D,E,F)",
  "C"                = "Manufacturing (C)",
  "G, H, I, R"       = "Trade, transport, hospitality, arts (G,H,I,R)",
  "J, K, L, M, N, S" = "Information, finance, professional, admin, other (J-N,S)",
  "O"                = "Public administration (O)",
  "P"                = "Education (P)",
  "Q"                = "Health and social work (Q)")
sector_order <- unname(sector_lab[c("C", "A", "B, D, E, F", "G, H, I, R",
                                    "J, K, L, M, N, S", "O", "P", "Q")])

d <- dat %>%
  dplyr::transmute(
    id        = dplyr::row_number(),
    country   = factor(as.character(country)),
    eu27      = tolower(as.character(EU27)) == "yes",
    interview = factor(as.character(Mode)),
    size      = factor(as.character(size),
                       levels = c("5-9", "10-49", "50-249", "250+")),
    sector    = factor(unname(sector_lab[as.character(Sectorgrp)]),
                       levels = sector_order),
    resp_role = factor(role_short(Q113),
                       levels = c("Owner / managing director",
                                  "Manager, no OSH tasks",
                                  "Manager with OSH tasks", "OSH specialist",
                                  "Employee representative",
                                  "Other employee in charge",
                                  "External consultant")),
    w         = .data[[wvar]],
    s20       = !is.na(Q300),         # routed to the 20+ employee module

    ## hazards (all establishments)
    tp = yn(Q201_1), pc = yn(Q201_2), fj = yn(Q201_3),
    dc = yn(Q201_4), lh = yn(Q201_5),
    haz_known = rowSums(!is.na(cbind(tp, pc, fj, lh))),
    haz_yes   = rowSums(cbind(tp, pc, fj, lh), na.rm = TRUE),
    haz_any   = dplyr::case_when(haz_yes >= 1 ~ 1L, haz_known == 4 ~ 0L,
                                 TRUE ~ NA_integer_),
    haz_n     = dplyr::if_else(haz_known == 4, as.integer(haz_yes),
                               NA_integer_),
    haz_f     = factor(haz_n, levels = 0:4),

    ## formal measures (20+ only)
    plan = yn(Q300), bully = yn(Q301), viol = yn(Q302),
    emp_survey = yn(Q303a),

    ## prevention measures (all establishments)
    m1 = yn(Q304_1), m2 = yn(Q304_2), m3 = yn(Q304_3),
    m4 = yn(Q304_4), m5 = yn(Q304_5),
    m_known = rowSums(!is.na(cbind(m1, m2, m3, m4, m5))),
    any_m   = dplyr::if_else(m_known == 5,
                             as.integer(rowSums(cbind(m1, m2, m3, m4, m5)) > 0),
                             NA_integer_),

    ## response gaps (hazard present AND matching measure absent)
    gap_plan = dplyr::if_else(haz_any %in% 1 & !is.na(plan), 1L - plan,
                              NA_integer_),
    gap_tp   = dplyr::if_else(tp %in% 1 & !is.na(m1), 1L - m1, NA_integer_),
    gap_lh   = dplyr::if_else(lh %in% 1 & !is.na(m4), 1L - m4, NA_integer_),
    gap_pc   = dplyr::if_else(pc %in% 1 & !is.na(m2) & !is.na(m3),
                              as.integer(m2 == 0 & m3 == 0), NA_integer_),
    gap_dc   = dplyr::if_else(dc %in% 1 & !is.na(viol), 1L - viol,
                              NA_integer_),

    ## tiered gaps among hazard-exposed 20+ establishments
    gap_t2   = dplyr::if_else(haz_any %in% 1 & !is.na(plan) & !is.na(any_m),
                              as.integer(plan == 0L & any_m == 0L), NA_integer_),
    gap_t3   = dplyr::if_else(haz_any %in% 1 & !is.na(plan) & !is.na(any_m) & !is.na(bully),
                              as.integer(plan == 0L & any_m == 0L & bully == 0L),
                              NA_integer_),
    m_given_noplan = dplyr::if_else(gap_plan %in% 1 & !is.na(any_m), any_m,
                                    NA_integer_),

    ## organisational factors
    top_mgmt = factor(ifelse(as.character(Q162) %in%
                               c("Regularly", "Occasionally",
                                 "Practically never"),
                             as.character(Q162), NA_character_),
                      levels = c("Regularly", "Occasionally",
                                 "Practically never")),
    line_mgr = factor(dplyr::case_when(
                        as.character(Q163) == "Yes"               ~ "Yes",
                        as.character(Q163) == "Just some of them" ~ "Some",
                        as.character(Q163) == "No"                ~ "No",
                        TRUE ~ NA_character_),
                      levels = c("Yes", "Some", "No")),
    resp_doc  = yn_fac(Q155, c("Yes", "No")),
    inspected = yn_fac(Q154, c("No", "Yes")),
    wra       = yn_fac(Q250, c("Yes", "No")),
    psych     = yn_fac(Q151_2, c("No", "Yes")),

    ## binary versions used for random slopes, strata and interaction tests
    top_not_reg  = dplyr::case_when(as.character(Q162) == "Regularly" ~ 0L,
                                    as.character(Q162) %in% c("Occasionally", "Practically never") ~ 1L,
                                    TRUE ~ NA_integer_),
    line_not_all = dplyr::case_when(as.character(Q163) == "Yes" ~ 0L,
                                    as.character(Q163) %in% c("Just some of them", "No") ~ 1L,
                                    TRUE ~ NA_integer_),
    wra_no   = dplyr::case_when(yn(Q250) == 1L ~ 0L, yn(Q250) == 0L ~ 1L, TRUE ~ NA_integer_),
    doc_no   = dplyr::case_when(yn(Q155) == 1L ~ 0L, yn(Q155) == 0L ~ 1L, TRUE ~ NA_integer_),
    insp_yes = yn(Q154),
    resp_grp = factor(dplyr::case_when(
      role_short(Q113) %in% c("Owner / managing director", "Manager, no OSH tasks",
                              "Manager with OSH tasks", "Other employee in charge")
                                          ~ "Management respondent",
      role_short(Q113) %in% c("OSH specialist", "Employee representative",
                              "External consultant")
                                          ~ "OSH specialist / rep / consultant",
      TRUE ~ NA_character_),
      levels = c("Management respondent", "OSH specialist / rep / consultant")),
    rep_type  = factor(dplyr::case_when(
      as.character(Q350_4) == "No"                                 ~ "No safety rep",
      as.character(Q351) == "Elected by the employees"             ~ "Elected",
      as.character(Q351) == "Selected by the employer"             ~ "Employer-selected",
      as.character(Q351) ==
        "Partly elected by employees, partly selected by employer" ~ "Partly elected",
      TRUE ~ NA_character_),
      levels = c("No safety rep", "Elected", "Employer-selected",
                 "Partly elected")),

    ## digital technologies (descriptive)
    monitor = yn(Q310_5), autoalloc = yn(Q310_4), ai_use = yn(Q310_7)
  ) %>%
  as.data.frame()

if (anyNA(d$sector)) warning("Some sector labels were not recognised; check sector_lab.")
if (anyNA(d$size))   warning("Some size labels were not recognised.")

flow <- c("All establishments"                  = nrow(d),
          "20+ employees (formal items asked)"  = sum(d$s20),
          "  with >=1 of 4 hazards"             = sum(d$s20 & d$haz_any %in% 1),
          "  ... and valid Q300 (gap_plan)"     = sum(!is.na(d$gap_plan)))
print(flow)

des <- survey::svydesign(ids = ~1, strata = ~country, weights = ~w, data = d)

## 2. Helper functions
describe_cat <- function(var) {
  x  <- d[[var]]
  tn <- table(x)
  wt <- tapply(d$w, x, sum, na.rm = TRUE)
  data.frame(variable = var, level = names(tn), n = as.integer(tn),
             pct_unweighted = 100 * as.numeric(tn) / sum(tn),
             pct_weighted   = 100 * as.numeric(wt[names(tn)]) / sum(wt, na.rm = TRUE),
             row.names = NULL)
}

prev_by <- function(design, var, by = "size") {
  keep <- !is.na(design$variables[[var]])
  sub  <- design[keep, ]
  f1 <- stats::as.formula(paste0("~", var))
  f2 <- stats::as.formula(paste0("~", by))
  g   <- survey::svyby(f1, f2, sub, survey::svymean, vartype = "ci", na.rm = TRUE)
  all <- survey::svymean(f1, sub, na.rm = TRUE)
  ci  <- stats::confint(all)
  nby <- table(sub$variables[[by]])
  rbind(
    data.frame(measure = var, group = "All",
               est = 100 * as.numeric(stats::coef(all)),
               lo = 100 * ci[1, 1], hi = 100 * ci[1, 2], n = sum(keep)),
    data.frame(measure = var, group = as.character(g[[1]]),
               est = 100 * g[[var]], lo = 100 * g[["ci_l"]],
               hi = 100 * g[["ci_u"]],
               n = as.integer(nby[as.character(g[[1]])])))
}

or_table <- function(fit, vc = NULL) {
  if (inherits(fit, "merMod")) {
    cf <- lme4::fixef(fit); V <- as.matrix(stats::vcov(fit))
  } else {
    cf <- stats::coef(fit); cf <- cf[!is.na(cf)]
    V  <- if (is.null(vc)) as.matrix(stats::vcov(fit)) else vc
  }
  se <- sqrt(diag(V)); nm <- intersect(names(cf), names(se))
  data.frame(term = nm, OR = exp(cf[nm]),
             lo = exp(cf[nm] - 1.96 * se[nm]), hi = exp(cf[nm] + 1.96 * se[nm]),
             p = 2 * stats::pnorm(-abs(cf[nm] / se[nm])), row.names = NULL)
}

ctrl <- lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
fit_glmer <- function(formula, data) {
  lme4::glmer(formula, data = data, family = binomial, control = ctrl)
}
re_stats <- function(m) {
  v <- as.data.frame(lme4::VarCorr(m))$vcov[1]
  c(country_variance = v, ICC_latent = v / (v + pi^2 / 3),
    MOR = exp(sqrt(2 * v) * stats::qnorm(0.75)))
}

## Standardised predicted probabilities (g-computation) with simulation CIs
std_pred <- function(fit, var, vc, nsim = 1000) {
  mf <- stats::model.frame(fit)
  b  <- stats::coef(fit); b <- b[!is.na(b)]
  vc <- vc[names(b), names(b)]
  draws <- MASS::mvrnorm(nsim, b, vc)
  lv <- levels(mf[[var]])
  tt <- stats::delete.response(stats::terms(fit))
  P <- sapply(lv, function(l) {
    nd <- mf
    nd[[var]] <- factor(rep(l, nrow(nd)), levels = lv)
    X <- stats::model.matrix(tt, nd, contrasts.arg = fit$contrasts)[, names(b), drop = FALSE]
    colMeans(stats::plogis(X %*% t(draws)))
  })
  D <- P - P[, 1]
  data.frame(variable = var, level = lv, pred_pct = 100 * colMeans(P),
             lo = 100 * apply(P, 2, stats::quantile, 0.025),
             hi = 100 * apply(P, 2, stats::quantile, 0.975),
             diff_vs_ref_pp = 100 * colMeans(D),
             diff_lo = 100 * apply(D, 2, stats::quantile, 0.025),
             diff_hi = 100 * apply(D, 2, stats::quantile, 0.975),
             row.names = NULL)
}


## Additional analyses
org_terms <- "size + sector + interview + resp_role + top_mgmt + line_mgr + resp_doc + inspected + wra + rep_type"
need_cc <- c(strsplit(org_terms, " \\+ ")[[1]], "country")
f <- function(y, rhs = org_terms) stats::as.formula(paste(y, "~", rhs, "+ (1 | country)"))
prep <- function(y, keep) droplevels(d[keep & !is.na(d[[y]]) & stats::complete.cases(d[, need_cc]), ])
cc1 <- prep("gap_plan", d$haz_any %in% 1)

## A. Matched gaps, 20+ employees, all six organisational factors
A <- dplyr::bind_rows(lapply(c("gap_tp", "gap_lh", "gap_pc", "gap_dc"), function(y) {
  dd <- prep(y, d$s20); t <- or_table(fit_glmer(f(y), dd)); t$outcome <- y; t$n <- nrow(dd); t$events <- sum(dd[[y]]); t }))
write.csv(A, file.path(out_dir, "addA_matched_gaps_20plus.csv"), row.names = FALSE)

## B. Sensitivity analyses, every organisational term
keep <- function(t, lab) { t <- t[grepl("^(top_mgmt|line_mgr|resp_doc|inspected|wra|rep_type)", t$term), ]
  data.frame(spec = lab, term = t$term, OR = t$OR, lo = t$lo, hi = t$hi, p = t$p) }
rhs_fe <- paste("gap_plan ~", org_terms, "+ country")
fe <- glm(as.formula(rhs_fe), data = cc1, family = binomial)
svyfit <- function(x) { ds <- survey::svydesign(ids = ~1, strata = ~country, weights = ~w, data = x)
  or_table(survey::svyglm(as.formula(rhs_fe), design = ds, family = quasibinomial())) }
mm <- function(x, rhs = org_terms) or_table(fit_glmer(f("gap_plan", rhs), droplevels(x)))
B <- rbind(
  keep(mm(cc1), "Primary"),
  keep(or_table(fe, sandwich::vcovHC(fe, type = "HC1")), "Country fixed effects"),
  keep(svyfit(cc1), "Survey-weighted"),
  keep(mm(cc1[cc1$eu27, ]), "EU-27"),
  keep(mm(cc1[cc1$interview == "CATI", ], sub("interview \\+ ", "", org_terms)), "Telephone only"),
  keep(mm(cc1[!is.na(cc1$psych), ], paste(org_terms, "+ psych")), "Plus psychologist"),
  keep(mm(cc1[cc1$size != "10-49", ]), "50+ employees"),
  keep(svyfit(droplevels(cc1[!tolower(as.character(cc1$country)) %in% c("de", "fr"), ])), "Weighted, excl. DE and FR"))
write.csv(B, file.path(out_dir, "addB_sensitivity_all_terms.csv"), row.names = FALSE)

## C. Neither a plan nor any of the five Q304 measures
ccC <- prep("gap_t2", d$haz_any %in% 1)
C <- or_table(fit_glmer(f("gap_t2"), ccC)); C$n <- nrow(ccC); C$events <- sum(ccC$gap_t2)
write.csv(C, file.path(out_dir, "addC_no_plan_no_measure.csv"), row.names = FALSE)

## D. Number of internal arrangements in place (0-5)
x <- cc1
x$score <- (x$top_mgmt == "Regularly") + (x$line_mgr == "Yes") + (x$resp_doc == "Yes") +
           (x$wra == "Yes") + (x$rep_type != "No safety rep")
x$score_f <- factor(pmax(x$score, 1), levels = 5:1, labels = c("5", "4", "3", "2", "0-1"))
print(table(x$score))
base <- "size + sector + interview + resp_role + inspected"
D1 <- or_table(fit_glmer(f("gap_plan", paste("score +", base)), x))
D2m <- fit_glmer(f("gap_plan", paste("score_f +", base)), x)
g <- glm(as.formula(paste("gap_plan ~ score_f +", base, "+ country")), data = x, family = binomial)
set.seed(20241119)
pr <- std_pred(g, "score_f", sandwich::vcovHC(g, type = "HC1"))
pr$n <- as.integer(table(x$score_f))
write.csv(rbind(D1[D1$term == "score", ], or_table(D2m)[grepl("^score_f", or_table(D2m)$term), ]),
          file.path(out_dir, "addD_score_OR.csv"), row.names = FALSE)
write.csv(pr, file.path(out_dir, "addD_score_predicted.csv"), row.names = FALSE)
o <- function(t) print(t[!grepl("sector|resp_role|Intercept|interview", t$term), ], digits = 3, row.names = FALSE)
o(A); o(C); o(D1); o(or_table(D2m)); print(pr, digits = 3)
B$est <- sprintf("%.2f (%.2f-%.2f)", B$OR, B$lo, B$hi)
for (s in unique(B$spec)) { cat("\n==", s, "\n"); print(B[B$spec == s, c("term", "est")], row.names = FALSE) }

stopifnot(nrow(d) == nrow(dat))
d$a <- yn(dat$Q252_5); d$b <- yn(dat$Q252_6)
d$cover <- factor(dplyr::case_when(d$wra == "No" ~ "No regular assessment",
  d$wra == "Yes" & d$a + d$b == 2 ~ "Both aspects", d$wra == "Yes" & d$a + d$b == 1 ~ "One aspect",
  d$wra == "Yes" & d$a + d$b == 0 ~ "Neither aspect"),
  levels = c("Both aspects", "One aspect", "Neither aspect", "No regular assessment"))
rhs <- "cover + size + sector + interview + resp_role + top_mgmt + line_mgr + resp_doc + inspected + rep_type"
v <- c("gap_plan","cover","size","sector","interview","resp_role","top_mgmt","line_mgr","resp_doc","inspected","rep_type","country")
x <- droplevels(d[d$haz_any %in% 1 & stats::complete.cases(d[, v]), ])
m <- lme4::glmer(as.formula(paste("gap_plan ~", rhs, "+ (1 | country)")), data = x, family = binomial,
                 control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
t <- or_table(m); print(nrow(x)); print(table(x$cover)); print(round(100 * tapply(x$gap_plan, x$cover, mean), 1))
print(t[!grepl("sector|resp_role|Intercept|interview", t$term), ], digits = 3)
write.csv(t, file.path(out_dir, "addE_assessment_coverage.csv"), row.names = FALSE)

## F (exploratory): robustness of the coverage finding, with standardised predictions
base_rhs <- "cover + size + sector + interview + resp_role + top_mgmt + line_mgr + resp_doc + inspected + rep_type"
fe_f <- as.formula(paste("gap_plan ~", base_rhs, "+ country"))
ff <- function(dd, rhs = base_rhs) or_table(lme4::glmer(as.formula(paste("gap_plan ~", rhs, "+ (1 | country)")),
  data = droplevels(dd), family = binomial,
  control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))))
sv <- function(dd) { ds <- survey::svydesign(ids = ~1, strata = ~country, weights = ~w, data = droplevels(dd))
  or_table(survey::svyglm(fe_f, design = ds, family = quasibinomial())) }
pick <- function(t, lab, n) data.frame(spec = lab, t[grepl("^cover", t$term), c("term", "OR", "lo", "hi", "p")], n = n)
noDF <- x[!tolower(as.character(x$country)) %in% c("de", "fr"), ]
g <- glm(fe_f, data = x, family = binomial)
F1 <- rbind(
  pick(ff(x), "Primary", nrow(x)),
  pick(or_table(g, sandwich::vcovHC(g, type = "HC1")), "Country fixed effects", nrow(x)),
  pick(sv(x), "Survey-weighted", nrow(x)),
  pick(sv(noDF), "Weighted, excl. DE and FR", nrow(noDF)),
  pick(ff(x[x$eu27, ]), "EU-27", sum(x$eu27)),
  pick(ff(x[x$interview == "CATI", ], sub("interview \\+ ", "", base_rhs)), "Telephone only", sum(x$interview == "CATI")),
  pick(ff(x[x$size != "10-49", ]), "50+ employees", sum(x$size != "10-49")))
write.csv(F1, file.path(out_dir, "addF_coverage_sensitivity.csv"), row.names = FALSE)
set.seed(20241119)
pr <- std_pred(g, "cover", sandwich::vcovHC(g, type = "HC1"))
pr$n <- as.integer(table(x$cover))
pr$observed_pct <- round(100 * as.numeric(tapply(x$gap_plan, x$cover, mean)), 1)
write.csv(pr, file.path(out_dir, "addF_coverage_predicted.csv"), row.names = FALSE)
print(F1, digits = 3, row.names = FALSE); print(pr, digits = 3)


## G (exploratory): is the coverage finding specific to psychosocial aspects, does it
## extend to the hazard-matched gaps, and is its direction consistent across countries?
## Q252_1 machines and equipment, Q252_3 postures and physical demands,
## Q252_4 noise, vibration, heat or cold. All are asked of every establishment that assesses.
not_done <- function(v) factor(ifelse(yn(v) == 1, "Yes", "No"), levels = c("Yes", "No"))
d$no_machines <- not_done(dat$Q252_1); d$no_posture <- not_done(dat$Q252_3); d$no_physical <- not_done(dat$Q252_4)
phys  <- c("no_machines", "no_posture", "no_physical")
base  <- c("size", "sector", "interview", "resp_role", "top_mgmt", "line_mgr", "resp_doc", "inspected", "rep_type")
fitG  <- function(y, terms, dd) or_table(fit_glmer(
  stats::as.formula(paste(y, "~", paste(terms, collapse = " + "), "+ (1 | country)")), dd))
cells <- function(t, pattern) t[grepl(pattern, t$term), c("term", "OR", "lo", "hi", "p")]
G1 <- list(); G2 <- list()
for (y in c("gap_plan", "gap_tp", "gap_lh", "gap_pc", "gap_dc", "gap_t2")) {
  keep <- if (y %in% c("gap_plan", "gap_t2")) d$haz_any %in% 1 else d$s20
  full <- droplevels(d[keep & stats::complete.cases(d[, c(y, "cover", base, "country")]), ])
  G2[[y]] <- data.frame(outcome = y, cells(fitG(y, c("cover", base), full), "^cover"),
                        n = nrow(full), events = sum(full[[y]]))
  ass <- droplevels(full[full$wra == "Yes" & stats::complete.cases(full[, phys]), ])
  G1[[y]] <- rbind(
    data.frame(outcome = y, model = "Without physical items",
               cells(fitG(y, c("cover", base), ass), "^cover"), n = nrow(ass)),
    data.frame(outcome = y, model = "With physical items",
               cells(fitG(y, c("cover", phys, base), ass), "^(cover|no_)"), n = nrow(ass)))
}
G1 <- do.call(rbind, G1); G2 <- do.call(rbind, G2)
write.csv(G1, file.path(out_dir, "addG_specificity.csv"), row.names = FALSE)
write.csv(G2, file.path(out_dir, "addG_coverage_matched_gaps.csv"), row.names = FALSE)

## Country by country (at least 250 complete cases), then DerSimonian-Laird pooling
z <- x
z$top_not_reg  <- as.integer(z$top_mgmt != "Regularly")
z$line_not_all <- as.integer(z$line_mgr != "Yes")
big <- names(which(table(z$country) >= 250))
S1 <- do.call(rbind, lapply(big, function(k) {
  g <- droplevels(z[z$country == k, ])
  m <- stats::glm(gap_plan ~ cover + size + top_not_reg + line_not_all, data = g, family = binomial)
  s <- summary(m)$coefficients; s <- s[grepl("^cover", rownames(s)), , drop = FALSE]
  data.frame(country = k, term = rownames(s), b = s[, 1], se = s[, 2], n = nrow(g), row.names = NULL)
}))
S1 <- S1[is.finite(S1$se) & S1$se < 5, ]
P <- do.call(rbind, lapply(split(S1, S1$term), function(a) {
  v <- a$se^2; w <- 1 / v; k <- nrow(a); fe <- sum(w * a$b) / sum(w); Q <- sum(w * (a$b - fe)^2)
  tau2 <- max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w)))
  ws <- 1 / (v + tau2); mu <- sum(ws * a$b) / sum(ws); se <- sqrt(1 / sum(ws))
  h <- stats::qt(0.975, k - 2) * sqrt(tau2 + se^2)
  data.frame(term = a$term[1], k = k, OR = exp(mu), lo = exp(mu - 1.96 * se), hi = exp(mu + 1.96 * se),
             I2 = 100 * max(0, (Q - (k - 1)) / Q), pi_lo = exp(mu - h), pi_hi = exp(mu + h),
             countries_above_1 = sum(a$b > 0))
}))
write.csv(S1, file.path(out_dir, "addG_coverage_by_country.csv"), row.names = FALSE)
write.csv(P, file.path(out_dir, "addG_coverage_pooled.csv"), row.names = FALSE)
for (t in list(G1, G2, P)) print(t, digits = 3, row.names = FALSE)

writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
message("\nDone. Results are in: ", normalizePath(out_dir))
