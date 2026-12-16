## ESENER 2024 (GESIS ZA9058)
## Organisational factors and gaps in the management of psychosocial risks
## Okeke PC, Musa IA
##
## Run from the repository root with the Stata file saved in data/.
## n_imp below sets the number of imputed datasets (0 skips the imputation).
##
## Analytic decisions
## Unit of analysis is the establishment (5+ employees) in 30 countries.
## Q300 (stress action plan), Q301 (bullying procedure), Q302 (violence procedure)
## and Q303a (employee survey) are routed to establishments with 20+ employees
## only. Q201 (hazards) and Q304 (prevention measures) were asked of all
## establishments.
## Hazards used: time pressure (Q201_1), poor communication (Q201_2), fear of
## job loss (Q201_3) and long or irregular hours (Q201_5). Difficult customers
## (Q201_4) is analysed separately with Q302.
## "Don't know" and "No answer" are set to missing, not to "No".
## Descriptive estimates use the weight in wvar with countries as strata. The
## regression models are unweighted multilevel logistic models with a random
## country intercept; a survey-weighted model with country fixed effects is run
## as a sensitivity analysis.
## Q350_1 to Q350_3 were not asked in some countries, so safety representation
## is taken from Q350_4 together with Q351 (elected or selected).
## Primary outcome: gap_plan, no formal stress action plan (Q300) among
## establishments with 20+ employees that report at least one of the four
## hazards. Everything else is secondary or a sensitivity analysis.
## No formal plan does not mean nothing is done: most of these establishments
## report at least one Q304 measure (m_given_noplan in table2), so the tiered
## gaps gap_t2 and gap_t3 are reported next to the primary outcome.
## Country heterogeneity is examined with random slopes and a two-stage
## random-effects meta-analysis (section 9b).

## 0. Setup
data_path <- file.path("data", "ZA9058_v2-0-0.dta")
out_dir   <- "results"             # tables and figures are written here
wvar      <- "estprop"             # pooled cross-national establishment weight
n_imp     <- 20                    # imputed datasets for the missing-data analysis
                                   # (0 skips it; 20 datasets can take an hour or more)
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

## 3. Sample description
tab1 <- dplyr::bind_rows(lapply(c("size", "sector", "interview", "resp_role"),
                                describe_cat))
utils::write.csv(tab1, file.path(out_dir, "table1_sample.csv"), row.names = FALSE)
ctry <- describe_cat("country")
utils::write.csv(ctry, file.path(out_dir, "table1b_countries.csv"), row.names = FALSE)
print(tab1)

## Table 1 (main text): characteristics by stress action plan status among
## hazard-exposed establishments with 20+ employees. Counts are unweighted;
## column percentages are within each status group. P-values are Pearson
## chi-square tests, descriptive only (they ignore clustering by country).
t1_dat  <- droplevels(d[d$haz_any %in% 1 & !is.na(d$gap_plan), ])
t1_vars <- c(size      = "Establishment size (employees)",
             sector    = "Sector (NACE group)",
             interview = "Interview mode",
             resp_role = "Respondent role",
             top_mgmt  = "Top management discusses OSH",
             line_mgr  = "Line managers trained in OSH",
             resp_doc  = "Document allocating OSH responsibilities",
             inspected = "Labour inspection in last 3 years",
             wra       = "Regular workplace risk assessment",
             rep_type  = "Safety representative",
             psych     = "Psychologist or similar service used")

make_t1 <- function(dat, vars, y = "gap_plan") {
  grp <- factor(dat[[y]], levels = c(0, 1), labels = c("Has action plan", "No action plan"))
  n_g <- table(grp)
  n_t <- nrow(dat)
  rows <- lapply(names(vars), function(v) {
    x   <- dat[[v]]
    xx  <- factor(ifelse(is.na(x), "Missing", as.character(x)),
                  levels = c(levels(x), if (anyNA(x)) "Missing"))
    tb  <- table(xx, grp)
    ## this table uses establishments with 20+ employees only, so the 10-49 band is 20-49
    if (v == "size") rownames(tb)[rownames(tb) == "10-49"] <- "20-49"
    p   <- tryCatch(suppressWarnings(
             stats::chisq.test(tb[rownames(tb) != "Missing", , drop = FALSE])$p.value),
             error = function(e) NA_real_)
    ptxt <- if (is.na(p)) "" else if (p < 0.001) "<0.001" else sprintf("%.3f", p)
    k <- nrow(tb)
    data.frame(
      Variable = c(unname(vars[v]), rep("", k - 1)),
      Level    = rownames(tb),
      Total    = sprintf("%d (%.1f)", as.integer(rowSums(tb)), 100 * rowSums(tb) / n_t),
      Has_plan = sprintf("%d (%.1f)", as.integer(tb[, 1]), 100 * tb[, 1] / n_g[1]),
      No_plan  = sprintf("%d (%.1f)", as.integer(tb[, 2]), 100 * tb[, 2] / n_g[2]),
      p_value  = c(ptxt, rep("", k - 1)),
      row.names = NULL, stringsAsFactors = FALSE)
  })
  out <- dplyr::bind_rows(rows)
  names(out)[3:5] <- c(sprintf("Total (n=%d)", n_t),
                       sprintf("Has action plan (n=%d)", n_g[1]),
                       sprintf("No action plan (n=%d)", n_g[2]))
  out
}
tab1_gap <- make_t1(t1_dat, t1_vars)
utils::write.csv(tab1_gap, file.path(out_dir, "table1c_characteristics_by_gap.csv"), row.names = FALSE)
print(tab1_gap)

## 4. Weighted prevalence by establishment size (hazards, measures, gaps)
meas <- c("tp", "pc", "fj", "dc", "lh",                  # hazards
          "m1", "m2", "m3", "m4", "m5", "any_m",         # Q304 (all sizes)
          "plan", "bully", "viol", "emp_survey",         # formal (20+)
          "gap_plan", "gap_tp", "gap_lh", "gap_pc", "gap_dc",
          "gap_t2", "gap_t3", "m_given_noplan")          # tiers (20+)
tab2 <- dplyr::bind_rows(lapply(meas, function(v) prev_by(des, v, "size")))
## Items asked only of establishments with 20+ employees: their "10-49" band is
## really 20-49 and is labelled that way in the exported table (tab2 keeps the
## survey size classes, which the figures use).
only20 <- c("plan", "bully", "viol", "emp_survey", "gap_plan", "gap_dc",
            "gap_t2", "gap_t3", "m_given_noplan")
tab2_out <- tab2
tab2_out$group[tab2_out$measure %in% only20 & tab2_out$group == "10-49"] <- "20-49"
utils::write.csv(tab2_out, file.path(out_dir, "table2_prevalence_by_size.csv"), row.names = FALSE)
print(subset(tab2_out, measure %in% c("gap_plan", "gap_tp", "gap_lh", "gap_pc", "gap_dc",
                                      "gap_t2", "gap_t3", "m_given_noplan")))

## Exposure-response (descriptive): action plan by number of hazards (20+)
tab2b <- prev_by(des, "plan", "haz_f")
utils::write.csv(tab2b, file.path(out_dir, "table2b_plan_by_hazard_count.csv"), row.names = FALSE)
print(tab2b)

## 5. Primary model: gap_plan among establishments with 20+ employees and at least one hazard
org_terms <- "size + sector + interview + resp_role + top_mgmt + line_mgr + resp_doc + inspected + wra + rep_type"
need_cc   <- c("size", "sector", "interview", "resp_role", "top_mgmt", "line_mgr",
               "resp_doc", "inspected", "wra", "rep_type", "country")

cc1 <- d[d$haz_any %in% 1 & !is.na(d$gap_plan) &
           stats::complete.cases(d[, need_cc]), ]
cc1 <- droplevels(cc1)
message("Primary model sample: n = ", nrow(cc1), " in ", nlevels(cc1$country), " countries")

m0 <- fit_glmer(gap_plan ~ 1 + (1 | country), cc1)
m1 <- fit_glmer(stats::as.formula(paste("gap_plan ~", org_terms, "+ (1 | country)")), cc1)

re_tab <- rbind(null_model = re_stats(m0), adjusted_model = re_stats(m1))
print(round(re_tab, 3))
utils::write.csv(round(re_tab, 4), file.path(out_dir, "table3_country_variance.csv"))

or_m1 <- or_table(m1)
utils::write.csv(or_m1, file.path(out_dir, "table3_primary_multilevel_OR.csv"), row.names = FALSE)
print(or_m1[!grepl("sector|resp_role", or_m1$term), ], digits = 3)

## Fixed-effects logit with HC1 robust SEs, same covariates (used for the standardised predictions)
m1_fe <- stats::glm(stats::as.formula(paste("gap_plan ~", org_terms, "+ country")),
                    data = cc1, family = binomial)
vc_fe <- sandwich::vcovHC(m1_fe, type = "HC1")
or_fe <- or_table(m1_fe, vc_fe)

ame <- dplyr::bind_rows(std_pred(m1_fe, "top_mgmt", vc_fe),
                        std_pred(m1_fe, "line_mgr", vc_fe),
                        std_pred(m1_fe, "rep_type", vc_fe),
                        std_pred(m1_fe, "wra", vc_fe))
utils::write.csv(ame, file.path(out_dir, "table4_standardised_predictions.csv"), row.names = FALSE)
print(ame, digits = 3)

## 5b. Missing data: who drops out of the primary model, and does multiple
## imputation change the estimates?
## table3b is missingness by covariate, table3c included against excluded
## establishments, table3d the primary model as complete-case and as multiply
## imputed (Rubin's rules)
base1    <- d[d$haz_any %in% 1 & !is.na(d$gap_plan), ]
cov_vars <- setdiff(need_cc, "country")

miss_tab <- data.frame(variable  = cov_vars,
                       n_missing = vapply(cov_vars, function(v) sum(is.na(base1[[v]])), integer(1)),
                       row.names = NULL)
miss_tab$pct_missing <- round(100 * miss_tab$n_missing / nrow(base1), 2)
miss_tab <- miss_tab[order(-miss_tab$n_missing), ]
utils::write.csv(miss_tab, file.path(out_dir, "table3b_missingness.csv"), row.names = FALSE)
print(miss_tab)

keep1 <- stats::complete.cases(base1[, need_cc])
inc_tab <- data.frame(
  group = c("Included (complete cases)", "Excluded (missing 1+ covariates)"),
  n     = c(sum(keep1), sum(!keep1)),
  pct_of_sample          = round(100 * c(sum(keep1), sum(!keep1)) / nrow(base1), 1),
  no_plan_pct_unweighted = round(100 * c(mean(base1$gap_plan[keep1]),
                                         mean(base1$gap_plan[!keep1])), 1),
  no_plan_pct_weighted   = round(100 * c(stats::weighted.mean(base1$gap_plan[keep1], base1$w[keep1]),
                                         stats::weighted.mean(base1$gap_plan[!keep1], base1$w[!keep1])), 1))
utils::write.csv(inc_tab, file.path(out_dir, "table3c_included_vs_excluded.csv"), row.names = FALSE)
print(inc_tab)

## Rubin's rules with the Barnard-Rubin small-sample degrees of freedom.
## fits holds one list per imputed dataset: b (coefficients), v (their variances)
## and n (sample size). The fitted models themselves are not kept, to save memory.
pool_rubin <- function(fits) {
  m   <- length(fits)
  Q   <- sapply(fits, function(f) f$b)
  U   <- sapply(fits, function(f) f$v)
  qb  <- rowMeans(Q); ub <- rowMeans(U); b <- apply(Q, 1, stats::var)
  tt  <- ub + (1 + 1 / m) * b
  lam <- (1 + 1 / m) * b / tt
  r   <- (1 + 1 / m) * b / ub
  dfc <- fits[[1]]$n - length(qb)
  df_old <- ifelse(lam > 0, (m - 1) / lam^2, Inf)
  df_obs <- ((dfc + 1) / (dfc + 3)) * dfc * (1 - lam)
  df  <- ifelse(is.finite(df_old), df_old * df_obs / (df_old + df_obs), df_obs)
  se  <- sqrt(tt); crit <- stats::qt(0.975, df)
  data.frame(term = names(qb), OR = exp(qb),
             lo = exp(qb - crit * se), hi = exp(qb + crit * se),
             p = 2 * stats::pt(-abs(qb / se), df),
             fmi = (r + 2 / (df + 3)) / (r + 1), row.names = NULL)
}

if (n_imp > 0) {
## mice sets its own seed, so the session seed is saved here and restored afterwards
rng_state <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
imp_dat <- droplevels(base1[, c("gap_plan", "country", cov_vars)])
imp     <- mice::mice(imp_dat, m = n_imp, maxit = 3, seed = 20241119, printFlag = FALSE)
if (!is.null(rng_state)) assign(".Random.seed", rng_state, envir = globalenv())
message("Multiple imputation: ", n_imp, " datasets, n = ", nrow(imp_dat),
        " | logged events: ", if (is.null(imp$loggedEvents)) 0 else nrow(imp$loggedEvents))

f_prim  <- stats::as.formula(paste("gap_plan ~", org_terms, "+ (1 | country)"))
mi_fits <- lapply(seq_len(n_imp), function(i) {
  fi  <- fit_glmer(f_prim, mice::complete(imp, i))
  out <- list(b = lme4::fixef(fi), v = diag(as.matrix(stats::vcov(fi))), n = stats::nobs(fi))
  rm(fi)
  message("  model fitted on imputed dataset ", i, " of ", n_imp)
  out
})
mi_tab  <- pool_rubin(mi_fits)

mi_cmp <- data.frame(
  term = or_m1$term,
  OR_complete_case = or_m1$OR, lo_cc = or_m1$lo, hi_cc = or_m1$hi,
  OR_imputed = mi_tab$OR[match(or_m1$term, mi_tab$term)],
  lo_mi = mi_tab$lo[match(or_m1$term, mi_tab$term)],
  hi_mi = mi_tab$hi[match(or_m1$term, mi_tab$term)],
  p_mi  = mi_tab$p[match(or_m1$term, mi_tab$term)],
  fmi   = mi_tab$fmi[match(or_m1$term, mi_tab$term)],
  n_complete_case = nrow(cc1), n_imputed = nrow(imp_dat), n_imputations = n_imp)
utils::write.csv(mi_cmp, file.path(out_dir, "table3d_multiple_imputation.csv"), row.names = FALSE)
print(mi_cmp[!grepl("sector|resp_role|Intercept", mi_cmp$term),
             c("term", "OR_complete_case", "lo_cc", "hi_cc", "OR_imputed", "lo_mi", "hi_mi", "fmi")],
      digits = 3)
} else message("Multiple imputation skipped (n_imp = 0).")

## 6. Elected versus employer-selected safety representative (20+ with a representative)
## Outcome: no stress action plan, not conditional on hazards
cc_rep <- d[d$s20 & d$rep_type %in% c("Elected", "Employer-selected", "Partly elected") &
              !is.na(d$plan) & stats::complete.cases(d[, c("size", "sector", "interview", "country")]), ]
cc_rep$rep_type <- factor(as.character(cc_rep$rep_type),
                          levels = c("Employer-selected", "Elected", "Partly elected"))
cc_rep$no_plan <- 1L - cc_rep$plan
cc_rep <- droplevels(cc_rep)
m_rep <- stats::glm(no_plan ~ rep_type + size + sector + interview + country,
                    data = cc_rep, family = binomial)
or_rep <- or_table(m_rep, sandwich::vcovHC(m_rep, type = "HC1"))
or_rep <- or_rep[grepl("^rep_type", or_rep$term), ]
message("Rep-selection sample: n = ", nrow(cc_rep))
print(or_rep, digits = 3)
utils::write.csv(or_rep, file.path(out_dir, "table5_rep_elected_vs_employer.csv"), row.names = FALSE)

## 7. Exposure-response: does the response scale with the number of hazards?
er_plan <- d[d$s20 & !is.na(d$haz_n) & !is.na(d$plan) &
               stats::complete.cases(d[, c("size", "sector", "interview", "country")]), ]
er_plan <- droplevels(er_plan)
m_er1 <- fit_glmer(plan ~ haz_n + size + sector + interview + (1 | country), er_plan)

er_any <- d[!is.na(d$haz_n) & !is.na(d$any_m) &
              stats::complete.cases(d[, c("size", "sector", "interview", "country")]), ]
er_any <- droplevels(er_any)
m_er2 <- fit_glmer(any_m ~ haz_n + size + sector + interview + (1 | country), er_any)

er_tab <- rbind(
  cbind(outcome = "Stress action plan (20+)", n = nrow(er_plan),
        or_table(m_er1)[or_table(m_er1)$term == "haz_n", ]),
  cbind(outcome = "Any Q304 measure (all sizes)", n = nrow(er_any),
        or_table(m_er2)[or_table(m_er2)$term == "haz_n", ]))
print(er_tab, digits = 3)
utils::write.csv(er_tab, file.path(out_dir, "table6_exposure_response.csv"), row.names = FALSE)

## 8. Matched gaps, all establishment sizes (Q201 hazard against Q304 measure)
all_terms <- "size + sector + interview + resp_role + wra + resp_doc + inspected + rep_type"
all_cc    <- c("size", "sector", "interview", "resp_role", "wra", "resp_doc",
               "inspected", "rep_type", "country")
gap_out <- list()
for (y in c("gap_tp", "gap_lh", "gap_pc")) {
  dd <- d[!is.na(d[[y]]) & stats::complete.cases(d[, all_cc]), ]
  dd <- droplevels(dd)
  mm <- fit_glmer(stats::as.formula(paste(y, "~", all_terms, "+ (1 | country)")), dd)
  tt <- or_table(mm); tt$outcome <- y; tt$n <- nrow(dd)
  gap_out[[y]] <- tt
}
gap_all <- dplyr::bind_rows(gap_out)
utils::write.csv(gap_all, file.path(out_dir, "table7_matched_gap_models.csv"), row.names = FALSE)
print(gap_all[grepl("^(size|wra|resp_doc|inspected|rep_type)", gap_all$term),
              c("outcome", "term", "OR", "lo", "hi", "n")], digits = 3)

## 9. Sensitivity analyses (focal terms of the primary model)
focal <- c("top_mgmtOccasionally", "top_mgmtPractically never", "line_mgrNo",
           "rep_typeElected", "rep_typeEmployer-selected", "wraNo")
pick <- function(tab, label) {
  out <- tab[tab$term %in% focal, c("term", "OR", "lo", "hi")]
  out$est  <- sprintf("%.2f (%.2f-%.2f)", out$OR, out$lo, out$hi)
  out$spec <- label
  out[, c("term", "spec", "est")]
}

## S1 survey-weighted, country fixed effects
des_cc <- des[d$id %in% cc1$id, ]
m_svy  <- survey::svyglm(stats::as.formula(paste("gap_plan ~", org_terms, "+ country")),
                         design = des_cc, family = quasibinomial())
## S2 EU-27 only
cc_eu <- droplevels(cc1[cc1$eu27, ])
m_eu  <- fit_glmer(stats::as.formula(paste("gap_plan ~", org_terms, "+ (1 | country)")), cc_eu)
## S3 telephone interviews only (drop the interview term)
cc_cati <- droplevels(cc1[cc1$interview == "CATI", ])
m_cati  <- fit_glmer(stats::as.formula(paste("gap_plan ~",
                      sub("interview \\+ ", "", org_terms), "+ (1 | country)")), cc_cati)
## S4 add psychologist use (close to the outcome, so not in the primary model)
cc_psy <- droplevels(cc1[!is.na(cc1$psych), ])
m_psy  <- fit_glmer(stats::as.formula(paste("gap_plan ~", org_terms, "+ psych + (1 | country)")), cc_psy)
## S5 establishments with 50+ employees
cc_50 <- droplevels(cc1[cc1$size != "10-49", ])
m_50  <- fit_glmer(stats::as.formula(paste("gap_plan ~", org_terms, "+ (1 | country)")), cc_50)
## S6 survey-weighted, excluding Germany and France (largest weights)
cc_x  <- droplevels(cc1[!tolower(as.character(cc1$country)) %in% c("de", "fr"), ])
des_x <- survey::svydesign(ids = ~1, strata = ~country, weights = ~w, data = cc_x)
m_svy_x <- survey::svyglm(stats::as.formula(paste("gap_plan ~", org_terms, "+ country")),
                          design = des_x, family = quasibinomial())

sens <- dplyr::bind_rows(
  pick(or_m1, "Primary: multilevel"),
  pick(or_fe, "S0: country fixed effects, HC1"),
  pick(or_table(m_svy), "S1: survey-weighted"),
  pick(or_table(m_eu), "S2: EU-27 only"),
  pick(or_table(m_cati), "S3: CATI only"),
  pick(or_table(m_psy), "S4: + psychologist"),
  pick(or_table(m_50), "S5: 50+ employees"),
  pick(or_table(m_svy_x), "S6: survey-weighted, excl. DE and FR"))
sens_wide <- tidyr::pivot_wider(sens, id_cols = "term", names_from = "spec", values_from = "est")
utils::write.csv(sens_wide, file.path(out_dir, "table8_sensitivity.csv"), row.names = FALSE)
print(as.data.frame(sens_wide))

## 9b. Country heterogeneity: random slopes and two-stage meta-analysis
key_bin <- c("top_not_reg", "line_not_all", "wra_no")
bin_lab <- c(top_not_reg  = "Top management discusses OSH occasionally or never",
             line_not_all = "Line managers not (all) trained",
             wra_no       = "No regular risk assessment")
rs_terms <- paste("size + sector + interview + resp_role + top_not_reg + line_not_all",
                  "+ wra_no + doc_no + insp_yes + rep_type")

m_ri <- fit_glmer(stats::as.formula(paste("gap_plan ~", rs_terms, "+ (1 | country)")), cc1)

rs_warn <- character(0)
m_rs <- withCallingHandlers(
  tryCatch(
    fit_glmer(stats::as.formula(paste("gap_plan ~", rs_terms,
                "+ (1 | country) + (0 + top_not_reg | country)",
                "+ (0 + line_not_all | country) + (0 + wra_no | country)")), cc1),
    error = function(e) { message("Random-slope model failed: ", conditionMessage(e)); NULL }),
  warning = function(w) { rs_warn <<- c(rs_warn, conditionMessage(w)); invokeRestart("muffleWarning") })

if (!is.null(m_rs)) {
  vc_rs    <- as.data.frame(lme4::VarCorr(m_rs))
  ## separate random-effect terms are labelled "country", "country.1", ...
  slope_sd <- vc_rs[grepl("^country", vc_rs$grp) & is.na(vc_rs$var2), c("var1", "sdcor")]
  names(slope_sd) <- c("random_effect", "sd_logodds")
  b        <- lme4::fixef(m_rs)[slope_sd$random_effect]
  is_slope <- slope_sd$random_effect != "(Intercept)"
  slope_sd$fixed_OR      <- ifelse(is_slope, exp(b), NA)
  slope_sd$country_OR_lo <- ifelse(is_slope, exp(b - 1.96 * slope_sd$sd_logodds), NA)
  slope_sd$country_OR_hi <- ifelse(is_slope, exp(b + 1.96 * slope_sd$sd_logodds), NA)
  lrt <- stats::anova(m_ri, m_rs)
  slope_sd$LRT_p_all_slopes <- c(lrt$`Pr(>Chisq)`[2], rep(NA, nrow(slope_sd) - 1))
  utils::write.csv(slope_sd, file.path(out_dir, "table9a_random_slopes.csv"), row.names = FALSE)
  print(slope_sd, digits = 3)
  message("Random-slope model: singular fit = ", lme4::isSingular(m_rs),
          "; warnings captured = ", length(rs_warn))
}

## DerSimonian-Laird random-effects pooling of country-specific log-ORs
dl_meta <- function(y, se) {
  w <- 1 / se^2; k <- length(y)
  y_fe <- sum(w * y) / sum(w)
  Q    <- sum(w * (y - y_fe)^2)
  tau2 <- max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w)))
  wr   <- 1 / (se^2 + tau2)
  mu   <- sum(wr * y) / sum(wr); se_mu <- sqrt(1 / sum(wr))
  I2   <- if (Q > 0) max(0, (Q - (k - 1)) / Q) * 100 else 0
  pse  <- sqrt(tau2 + se_mu^2); tq <- stats::qt(0.975, k - 2)
  c(OR = exp(mu), lo = exp(mu - 1.96 * se_mu), hi = exp(mu + 1.96 * se_mu),
    tau2 = tau2, I2 = I2, PI_lo = exp(mu - tq * pse), PI_hi = exp(mu + tq * pse), k = k)
}

n_by_ctry <- table(cc1$country)
ctry_keep <- names(n_by_ctry)[n_by_ctry >= 250]
stage1 <- lapply(ctry_keep, function(cn) {
  g   <- droplevels(cc1[cc1$country == cn, ])
  rhs <- paste(c(key_bin, if (nlevels(g$size) > 1) "size"), collapse = " + ")
  fit <- tryCatch(suppressWarnings(
           stats::glm(stats::as.formula(paste("gap_plan ~", rhs)), data = g, family = binomial)),
           error = function(e) NULL)
  if (is.null(fit) || !isTRUE(fit$converged)) return(NULL)
  cf <- summary(fit)$coefficients
  if (!all(key_bin %in% rownames(cf))) return(NULL)
  data.frame(country = toupper(cn), n = nrow(g), term = key_bin,
             logOR = cf[key_bin, "Estimate"], se = cf[key_bin, "Std. Error"],
             row.names = NULL)
})
stage1_df <- dplyr::bind_rows(stage1)
stage1_df <- stage1_df[is.finite(stage1_df$se) & stage1_df$se < 5, ]
message("Two-stage analysis: ", length(unique(stage1_df$country)), " countries with n >= 250")

meta_tab <- dplyr::bind_rows(lapply(key_bin, function(tm) {
  s <- stage1_df[stage1_df$term == tm, ]
  data.frame(term = tm, t(dl_meta(s$logOR, s$se)), row.names = NULL)
}))
print(meta_tab, digits = 3)
stage1_out <- dplyr::mutate(stage1_df, OR = exp(logOR),
                            lo = exp(logOR - 1.96 * se), hi = exp(logOR + 1.96 * se))
utils::write.csv(stage1_out, file.path(out_dir, "table9b_country_specific_OR.csv"), row.names = FALSE)
utils::write.csv(meta_tab,   file.path(out_dir, "table9c_random_effects_pooled.csv"), row.names = FALSE)

## Pooled estimates by method (is the weighted attenuation driven by DE and FR?)
f_bin_fe <- paste("gap_plan ~", rs_terms, "+ country")
des_c  <- survey::svydesign(ids = ~1, strata = ~country, weights = ~w, data = cc1)
des_cx <- survey::svydesign(ids = ~1, strata = ~country, weights = ~w, data = cc_x)
m_w    <- survey::svyglm(stats::as.formula(f_bin_fe), design = des_c,  family = quasibinomial())
m_wx   <- survey::svyglm(stats::as.formula(f_bin_fe), design = des_cx, family = quasibinomial())
m_unx  <- fit_glmer(stats::as.formula(paste("gap_plan ~", rs_terms, "+ (1 | country)")), cc_x)

pick_bin <- function(tab, label) {
  out <- tab[tab$term %in% key_bin, c("term", "OR", "lo", "hi")]
  out$est    <- sprintf("%.2f (%.2f-%.2f)", out$OR, out$lo, out$hi)
  out$method <- label
  out[, c("term", "method", "est")]
}
cmp <- dplyr::bind_rows(
  pick_bin(or_table(m_ri),  "Multilevel, random intercept"),
  if (!is.null(m_rs)) pick_bin(or_table(m_rs), "Multilevel, random slopes"),
  pick_bin(or_table(m_unx), "Multilevel, excl. DE and FR"),
  pick_bin(or_table(m_w),   "Survey-weighted, country FE"),
  pick_bin(or_table(m_wx),  "Survey-weighted, excl. DE and FR"),
  pick_bin(meta_tab[, c("term", "OR", "lo", "hi")], "Two-stage random-effects meta-analysis"))
cmp_wide <- tidyr::pivot_wider(cmp, id_cols = "term", names_from = "method", values_from = "est")
utils::write.csv(cmp_wide, file.path(out_dir, "table9d_pooled_by_method.csv"), row.names = FALSE)
print(as.data.frame(cmp_wide))

## 9c. Effect modification by establishment size and respondent type
bin5   <- c("top_not_reg", "line_not_all", "wra_no", "doc_no", "insp_yes")
base_f <- paste("gap_plan ~", paste(bin5, collapse = " + "),
                "+ sector + interview + size + resp_grp + country")
m_base <- stats::glm(stats::as.formula(base_f), data = cc1, family = binomial)
lrt_rows <- list()
for (mod in c("size", "resp_grp")) {
  for (f in bin5) {
    m_int <- stats::glm(stats::as.formula(paste(base_f, "+", f, ":", mod)),
                        data = cc1, family = binomial)
    a <- stats::anova(m_base, m_int, test = "Chisq")
    lrt_rows[[length(lrt_rows) + 1]] <- data.frame(
      factor = f, modifier = mod, chisq = a$Deviance[2], df = a$Df[2],
      p = a$`Pr(>Chi)`[2])
  }
}
lrt_tab <- dplyr::bind_rows(lrt_rows)
## ten tests, so adjusted p-values are reported next to the raw ones
lrt_tab$p_bonferroni <- pmin(1, lrt_tab$p * nrow(lrt_tab))
lrt_tab$p_holm       <- stats::p.adjust(lrt_tab$p, method = "holm")
utils::write.csv(lrt_tab, file.path(out_dir, "table9e_interaction_tests.csv"), row.names = FALSE)
print(lrt_tab, digits = 3)

strat <- function(var) {
  dplyr::bind_rows(lapply(levels(cc1[[var]]), function(l) {
    g   <- droplevels(cc1[cc1[[var]] == l, ])
    rhs <- paste(c(bin5, "sector", "interview", "country",
                   if (var != "size") "size"), collapse = " + ")
    fit <- suppressWarnings(stats::glm(stats::as.formula(paste("gap_plan ~", rhs)),
                                       data = g, family = binomial))
    tt  <- or_table(fit, sandwich::vcovHC(fit, type = "HC1"))
    tt  <- tt[tt$term %in% bin5, ]
    ## primary sample is 20+ employees, so the "10-49" band is 20-49
    tt$stratum <- paste(var, if (var == "size" && l == "10-49") "20-49" else l, sep = ": ")
    tt$n <- nrow(g)
    tt
  }))
}
strat_tab <- dplyr::bind_rows(strat("size"), strat("resp_grp"))
utils::write.csv(strat_tab, file.path(out_dir, "table9f_stratified_OR.csv"), row.names = FALSE)
print(strat_tab, digits = 3)

## 10. Figures
theme_set(theme_minimal(base_size = 10) +
            theme(axis.text         = element_text(size = 10, colour = "black"),
                  legend.text       = element_text(size = 10),
                  strip.text        = element_text(size = 10),
                  plot.background   = element_rect(fill = "white", colour = NA),
                  panel.background  = element_rect(fill = "white", colour = NA),
                  legend.background = element_rect(fill = "white", colour = NA)))
size_lv <- c("5-9", "10-49", "50-249", "250+")
## Each figure is saved as a 300 dpi PNG, a PDF and a 600 dpi TIFF (LZW), all on a
## white background. The manuscript figures are drawn at their printed width
## (6.3 in, 160 mm), so the text sizes are as drawn: 10 pt in the plots.
## Titles and captions are not drawn in the images; the caption wording goes to
## figure_legends.txt at the end.
save_fig <- function(p, name, w, h) {
  ggsave(file.path(out_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(out_dir, paste0(name, ".pdf")), p, width = w, height = h, bg = "white")
  tryCatch(ggsave(file.path(out_dir, paste0(name, ".tiff")), p, width = w, height = h,
                  dpi = 600, device = "tiff", compression = "lzw", bg = "white"),
           error = function(e) message("TIFF export skipped for ", name, ": ", conditionMessage(e)))
  if (interactive()) print(p)
}

## fig1_gap_by_size: gap prevalence by size (Fig. 2 in the manuscript)
gap_lab <- c(gap_tp = "Time pressure, no work reorganisation (all sizes)",
             gap_lh = "Long/irregular hours, no action on hours (all sizes)",
             gap_pc = "Poor communication, no conflict training or counselling (all sizes)",
             gap_plan = "Any of 4 hazards, no formal stress action plan (20+)",
             gap_dc = "Difficult customers, no violence procedure (20+)")
f1 <- tab2[tab2$measure %in% names(gap_lab) & tab2$group != "All", ]
f1$measure <- factor(gap_lab[f1$measure], levels = unname(gap_lab))
f1$group   <- factor(f1$group, levels = size_lv)
p1 <- ggplot(f1, aes(group, est, colour = measure, group = measure)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.5)) +
  scale_colour_discrete(labels = function(x)
    vapply(x, function(s) paste(strwrap(s, 55), collapse = "\n"), character(1), USE.NAMES = FALSE)) +
  labs(x = "Establishment size (employees)",
       y = "Share without matching measure (%), weighted", colour = NULL) +
  theme(legend.position = "bottom") + guides(colour = guide_legend(ncol = 1))
save_fig(p1, "fig1_gap_by_size", 6.3, 6.0)

## fig2_forest_primary: organisational terms of the primary model
keep_terms <- grepl("^(size|top_mgmt|line_mgr|resp_doc|inspected|wra|rep_type)", or_m1$term)
term_lab <- c(
  "size50-249"                = "Size 50-249 (ref 20-49)",
  "size250+"                  = "Size 250+ (ref 20-49)",
  "top_mgmtOccasionally"      = "Top management discusses OSH occasionally (ref regularly)",
  "top_mgmtPractically never" = "Top management discusses OSH practically never",
  "line_mgrSome"              = "Only some line managers trained (ref all)",
  "line_mgrNo"                = "Line managers not trained",
  "resp_docNo"                = "No document allocating OSH responsibilities",
  "inspectedYes"              = "Labour inspection in last 3 years",
  "wraNo"                     = "No regular risk assessment",
  "rep_typeElected"           = "Safety rep elected (ref no safety rep)",
  "rep_typeEmployer-selected" = "Safety rep selected by employer",
  "rep_typePartly elected"    = "Safety rep partly elected")
f2 <- or_m1[keep_terms, ]
f2$label <- unname(term_lab[f2$term])
f2$label[is.na(f2$label)] <- f2$term[is.na(f2$label)]
f2$label <- factor(f2$label, levels = rev(f2$label))
p2 <- ggplot(f2, aes(OR, label)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = lo, xmax = hi)) +
  scale_x_log10() +
  labs(x = "Adjusted odds ratio of no formal stress action plan (95% CI, log scale)", y = NULL)
save_fig(p2, "fig2_forest_primary", 10, 5)

## fig3_country_effects: country random intercepts from the null model
re <- lme4::ranef(m0, condVar = TRUE)$country
f3 <- data.frame(country = toupper(rownames(re)), est = re[, 1],
                 se = sqrt(attr(re, "postVar")[1, 1, ]))
f3$country <- factor(f3$country, levels = f3$country[order(f3$est)])
p3 <- ggplot(f3, aes(est, country)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se)) +
  labs(x = "Country random intercept (log-odds of no stress action plan)", y = NULL)
save_fig(p3, "fig3_country_effects", 7, 8)

## fig4_plan_by_hazard_count: action plan by number of hazards (weighted, 20+)
f4 <- tab2b[tab2b$group != "All", ]
p4 <- ggplot(f4, aes(group, est)) +
  geom_pointrange(aes(ymin = lo, ymax = hi)) +
  labs(x = "Number of hazards reported (of 4)",
       y = "Establishments with stress action plan (%), weighted")
save_fig(p4, "fig4_plan_by_hazard_count", 6, 4.5)

## fig5_tiered_gap_by_size: tiered gap by size (weighted, 20+ hazard-exposed)
tier_lab <- c(gap_plan = "No formal stress action plan",
              gap_t2   = "No action plan and no Q304 measure",
              gap_t3   = "No action plan, bullying procedure or Q304 measure")
f5 <- tab2[tab2$measure %in% names(tier_lab) & tab2$group != "All", ]
f5$measure <- factor(tier_lab[f5$measure], levels = unname(tier_lab))
f5$group   <- factor(f5$group, levels = size_lv)
p6 <- ggplot(f5, aes(group, est, fill = measure)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.8), width = 0.2) +
  labs(x = "Establishment size (employees)",
       y = "Hazard-exposed establishments (%), weighted", fill = NULL) +
  theme(legend.position = "bottom") + guides(fill = guide_legend(ncol = 1))
save_fig(p6, "fig5_tiered_gap_by_size", 8, 5.5)

## fig6_country_forest: country-specific ORs (two-stage) with the random-effects pooled estimate (Fig. 3 in the manuscript)
f7 <- stage1_df
f7$OR <- exp(f7$logOR); f7$lo <- exp(f7$logOR - 1.96 * f7$se); f7$hi <- exp(f7$logOR + 1.96 * f7$se)
f7$pooled <- FALSE
pool <- data.frame(country = "Pooled (random effects)", n = NA_integer_, term = meta_tab$term,
                   logOR = log(meta_tab$OR), se = NA_real_, OR = meta_tab$OR,
                   lo = meta_tab$lo, hi = meta_tab$hi, pooled = TRUE)
f7 <- rbind(f7, pool)
ord <- stats::aggregate(OR ~ country, data = f7[!f7$pooled & f7$term == "line_not_all", ], FUN = mean)
f7$country  <- factor(f7$country, levels = c("Pooled (random effects)", ord$country[order(ord$OR)]))
f7$term_lab <- factor(unname(bin_lab[f7$term]), levels = unname(bin_lab))
p7 <- ggplot(f7, aes(OR, country, colour = pooled, shape = pooled)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = lo, xmax = hi)) +
  scale_x_log10(breaks = c(0.1, 1, 10)) +
  scale_y_discrete(labels = function(x)
    sub("Pooled (random effects)", "Pooled\n(random effects)", x, fixed = TRUE)) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
  scale_colour_manual(values = c(`FALSE` = "black", `TRUE` = "firebrick"), guide = "none") +
  facet_wrap(~ term_lab, nrow = 1, labeller = label_wrap_gen(width = 20)) +
  labs(x = "Odds ratio of no formal stress action plan (95% CI, log scale)", y = NULL)
save_fig(p7, "fig6_country_forest", 6.3, 7.8)

## 11. Flow diagram and analytic samples (STROBE item 13)
fmt <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
n_all   <- nrow(d)
n_ctry  <- nlevels(droplevels(d$country))
n_20    <- sum(d$s20)
n_haz   <- sum(d$s20 & d$haz_any %in% 1)
n_nohaz <- sum(d$s20 & d$haz_any %in% 0)
n_hunk  <- sum(d$s20 & is.na(d$haz_any))
n_valid <- sum(!is.na(d$gap_plan))
n_cc    <- nrow(cc1)
n_tp    <- gap_out$gap_tp$n[1]
n_lh    <- gap_out$gap_lh$n[1]
n_pc    <- gap_out$gap_pc$n[1]

box_df <- data.frame(
  x = c(2.9, 2.9, 2.9, 2.9, 2.9, 7.95, 7.95, 7.95, 7.95),
  y = c(10, 7.6, 5.2, 2.8, 0.4, 8.8, 6.4, 4.0, 1.6),
  w = c(rep(5.6, 5), rep(3.9, 4)),
  h = 1.5,
  type = c(rep("main", 5), rep("excl", 4)),
  lab = c(
    paste0("ESENER 2024 establishments (5+ employees)\nN = ", fmt(n_all), " in ", n_ctry, " countries"),
    paste0("20+ employees: formal management\nitems asked\nn = ", fmt(n_20)),
    paste0("Reported at least 1 of 4 hazards\n(time pressure, poor communication,\nfear of job loss, long or irregular hours)\nn = ", fmt(n_haz)),
    paste0("Valid answer on stress action plan (Q300)\nn = ", fmt(n_valid)),
    paste0("Complete cases, primary multilevel model\nn = ", fmt(n_cc)),
    paste0("Not routed to the 20+\nemployee module\nn = ", fmt(n_all - n_20), "\n(kept for all-size analyses)"),
    paste0("No hazard reported:\nn = ", fmt(n_nohaz), "\nHazard status incomplete:\nn = ", fmt(n_hunk)),
    paste0("Action plan item missing or\n'no answer': n = ", fmt(n_haz - n_valid)),
    paste0("Missing on 1+ covariates\nn = ", fmt(n_valid - n_cc))))

arrow_df <- data.frame(
  x    = rep(2.9, 8),
  xend = c(rep(2.9, 4), rep(6.0, 4)),
  y    = c(9.25, 6.85, 4.45, 2.05, 8.8, 6.4, 4.0, 1.6),
  yend = c(8.35, 5.95, 3.55, 1.15, 8.8, 6.4, 4.0, 1.6))

## Text for the Fig. 1 caption, not drawn in the image
flow_note <- paste0(
  "Analyses of the Q304 prevention measures use establishments of all sizes: ",
  "exposure-response model n = ", fmt(nrow(er_any)), "; matched-gap models n = ",
  fmt(n_tp), " (time pressure), ", fmt(n_lh), " (long or irregular hours), ",
  fmt(n_pc), " (poor communication).")

## fig0_flow_diagram (Fig. 1 in the manuscript)
p5 <- ggplot() +
  geom_segment(data = arrow_df, aes(x = x, xend = xend, y = y, yend = yend),
               arrow = grid::arrow(length = grid::unit(0.18, "cm")), linewidth = 0.4) +
  geom_rect(data = box_df,
            aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2, fill = type),
            colour = "grey30", linewidth = 0.4) +
  geom_text(data = box_df, aes(x = x, y = y, label = lab), size = 3.5, lineheight = 0.95) +
  scale_fill_manual(values = c(main = "#E8EEF6", excl = "#F6F1E8"), guide = "none") +
  coord_cartesian(xlim = c(0, 10), ylim = c(-0.5, 10.9), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))
save_fig(p5, "fig0_flow_diagram", 6.3, 6.0)

samples <- data.frame(
  analysis = c("All establishments",
               "20+ employees (formal items asked)",
               "20+ with at least 1 of 4 hazards",
               "  ... and valid Q300 (gap_plan)",
               "Primary multilevel model (complete cases)",
               "Safety representative contrast (20+ with a representative)",
               "Exposure-response: stress action plan (20+)",
               "Exposure-response: any Q304 measure (all sizes)",
               "Matched gap: time pressure (all sizes)",
               "Matched gap: long or irregular hours (all sizes)",
               "Matched gap: poor communication (all sizes)",
               "Tier 2 gap: no plan and no Q304 measure (20+, hazard-exposed)",
               "Tier 3 gap: no plan, bullying procedure or Q304 measure"),
  n = c(n_all, n_20, n_haz, n_valid, n_cc, nrow(cc_rep), nrow(er_plan),
        nrow(er_any), n_tp, n_lh, n_pc, sum(!is.na(d$gap_t2)), sum(!is.na(d$gap_t3))))
utils::write.csv(samples, file.path(out_dir, "table0_analytic_samples.csv"), row.names = FALSE)
print(samples)

## 11b. Figure captions for the manuscript text
ci_txt <- "Points or bars are estimates; error bars are 95% confidence intervals."
legends <- c(
  fig0_flow_diagram = paste0(
    "Flow of establishments into the analytic samples, ESENER 2024. The stress action plan ",
    "question (Q300) is asked only of establishments with 20 or more employees. ", flow_note),
  fig1_gap_by_size = paste0(
    "Weighted share of establishments lacking the matching preventive measure, among those ",
    "reporting the corresponding hazard, by establishment size. Items marked (20+) are asked ",
    "only of establishments with 20 or more employees, so for those items the 10-49 band ",
    "covers 20-49 employees. ", ci_txt, " Weights: ", wvar, "."),
  fig2_forest_primary = paste0(
    "Adjusted odds ratios (95% confidence intervals, log scale) for the absence of a formal ",
    "stress action plan among hazard-exposed establishments with 20 or more employees (n = ",
    fmt(n_cc), "). Multilevel logistic regression with a random intercept for country, ",
    "mutually adjusted for all variables in the model; sector, interview mode and respondent ",
    "role are in the model but not shown. The size reference band is 20-49 employees."),
  fig3_country_effects = paste0(
    "Country random intercepts (log-odds of no formal stress action plan) from the null ",
    "multilevel model, among hazard-exposed establishments with 20 or more employees. ",
    "Intervals are 95% intervals based on the conditional standard deviation. Positive values ",
    "mean that, relative to the average country, more establishments lack a plan."),
  fig4_plan_by_hazard_count = paste0(
    "Weighted percentage of establishments with a formal stress action plan, by number of ",
    "reported hazards (of four), among establishments with 20 or more employees. ", ci_txt,
    " Weights: ", wvar, "."),
  fig5_tiered_gap_by_size = paste0(
    "Weighted share of hazard-exposed establishments with 20 or more employees that lack (i) a ",
    "formal stress action plan, (ii) a plan and any Q304 prevention measure, and (iii) a plan, ",
    "a bullying procedure and any Q304 measure, by establishment size. The 10-49 band covers ",
    "20-49 employees. ", ci_txt, " Weights: ", wvar, "."),
  fig6_country_forest = paste0(
    "Country-specific odds ratios (95% confidence intervals, log scale) for the absence of a ",
    "formal stress action plan, by organisational factor, in countries with at least 250 ",
    "establishments in the primary sample. Each country model is a logistic regression ",
    "containing the three factors shown and establishment size. Dark red diamonds are the ",
    "pooled random-effects estimates from the two-stage meta-analysis."))
writeLines(paste0(names(legends), ":\n", legends, "\n"),
           file.path(out_dir, "figure_legends.txt"))

## 12. Session information
writeLines(utils::capture.output(utils::sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
message("Done. Outputs written to: ", normalizePath(out_dir))
