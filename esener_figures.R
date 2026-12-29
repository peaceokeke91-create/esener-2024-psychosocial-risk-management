## ESENER 2024 (GESIS ZA9058): manuscript figures
## Draws Figures 1 to 4. The script is self-contained: open it in RStudio and
## click Source. The data are read from the Downloads folder and the figures are
## saved in Downloads/ESENER_figures, as 1000 dpi TIFF files (LZW) and as PDF
## files with embedded fonts. Each figure is 190 mm wide (full page) and all
## lettering is Arial, 8 pt or larger.
## The data preparation is copied unchanged from esener_main_analysis.R.

## 0. Setup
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
out_dir <- file.path(downloads, "ESENER_figures")
wvar    <- "estprop"
fam     <- "Arial"

pkgs <- c("haven", "dplyr", "ggplot2", "sandwich", "MASS")
need <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(need) > 0) install.packages(need)
## MASS is called with :: and not attached (it masks dplyr::select)
invisible(lapply(setdiff(pkgs, "MASS"), library, character.only = TRUE))
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

## 1. Load and recode
raw <- haven::read_dta(data_path)
dat <- haven::as_factor(raw)          # value labels become factor levels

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

## Psychosocial coverage of regular risk assessment (as in the additional script)
stopifnot(nrow(d) == nrow(dat))
d$a <- yn(dat$Q252_5); d$b <- yn(dat$Q252_6)
d$cover <- factor(dplyr::case_when(d$wra == "No" ~ "No regular assessment",
  d$wra == "Yes" & d$a + d$b == 2 ~ "Both aspects", d$wra == "Yes" & d$a + d$b == 1 ~ "One aspect",
  d$wra == "Yes" & d$a + d$b == 0 ~ "Neither aspect"),
  levels = c("Both aspects", "One aspect", "Neither aspect", "No regular assessment"))

## 2. Analytic samples
need_cc <- c("size", "sector", "interview", "resp_role", "top_mgmt", "line_mgr",
             "resp_doc", "inspected", "wra", "rep_type", "country")
cc1 <- droplevels(d[d$haz_any %in% 1 & !is.na(d$gap_plan) & stats::complete.cases(d[, need_cc]), ])
cov_vars <- c("gap_plan", "cover", "size", "sector", "interview", "resp_role", "top_mgmt",
              "line_mgr", "resp_doc", "inspected", "rep_type", "country")
cov_dat <- droplevels(d[d$haz_any %in% 1 & stats::complete.cases(d[, cov_vars]), ])

n <- list(all     = nrow(d),
          ctry    = nlevels(droplevels(d$country)),
          s20     = sum(d$s20),
          hazard  = sum(d$s20 & d$haz_any %in% 1),
          nohaz   = sum(d$s20 & d$haz_any %in% 0),
          hazunk  = sum(d$s20 & is.na(d$haz_any)),
          valid   = sum(!is.na(d$gap_plan)),
          cc      = nrow(cc1),
          cover   = nrow(cov_dat))
print(unlist(n))
fmt <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)

## 3. Save helper: TIFF (1000 dpi, LZW) and PDF, 190 mm wide
save_fig <- function(name, height_mm, draw) {
  w <- 190 / 25.4; h <- height_mm / 25.4
  grDevices::tiff(file.path(out_dir, paste0(name, ".tif")), width = w, height = h, units = "in",
                  res = 1000, compression = "lzw", type = "cairo", bg = "white")
  draw(); grDevices::dev.off()
  grDevices::cairo_pdf(file.path(out_dir, paste0(name, ".pdf")), width = w, height = h, family = fam)
  draw(); grDevices::dev.off()
  message(name, " saved")
}

## Boxes and arrows for the two diagrams; all positions are in millimetres
mm <- function(x) grid::unit(x, "native")
page <- function(height_mm) {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(xscale = c(0, 190), yscale = c(0, height_mm)))
}
box <- function(x, y, w, h, label, fill = "white", size = 9, face = "plain") {
  grid::grid.roundrect(mm(x + w / 2), mm(y + h / 2), mm(w), mm(h), r = grid::unit(1.5, "mm"),
                       gp = grid::gpar(fill = fill, col = "black", lwd = 0.9))
  grid::grid.text(label, mm(x + w / 2), mm(y + h / 2),
                  gp = grid::gpar(fontfamily = fam, fontsize = size, fontface = face, lineheight = 1.05))
}
arrow_to <- function(x0, y0, x1, y1) {
  grid::grid.segments(mm(x0), mm(y0), mm(x1), mm(y1), gp = grid::gpar(lwd = 0.9, fill = "black"),
                      arrow = grid::arrow(length = grid::unit(2, "mm"), type = "closed", angle = 22))
}
heading <- function(label, x, y) {
  grid::grid.text(label, mm(x), mm(y), gp = grid::gpar(fontfamily = fam, fontsize = 9, fontface = "bold"))
}

## 4. Figure 1: safety management arrangements and psychosocial risk control
fig1 <- function() {
  page(106)
  heading("External oversight", 17, 101)
  heading("Arrangements within the establishment", 89, 101)
  heading("Psychosocial risk control", 167, 101)
  grid::grid.rect(mm(89), mm(55.5), mm(100), mm(83), gp = grid::gpar(fill = NA, col = "grey35", lty = 2, lwd = 0.9))
  box(2, 45, 30, 20, "Labour\ninspection visit", fill = "grey93")
  labs <- c("Leadership: top management discusses\nhealth and safety",
            "Roles: document setting out responsibilities",
            "Competence: line managers trained",
            "Participation: safety representative\nand method of choice",
            "Hazard identification: regular risk assessment\nand its coverage of psychosocial aspects")
  for (i in seq_along(labs)) box(43, 82 - (i - 1) * 16, 92, 13, labs[i])
  box(147, 30, 40, 50, "Stress action plan\n\nHazard-matched\nmeasures and\nprocedures\n\nAny preventive\nmeasure",
      fill = "grey93")
  arrow_to(32.5, 55, 38.8, 55)
  arrow_to(139.2, 55, 146.5, 55)
  box(39, 1, 148, 8, "Context: establishment size, sector and country", fill = "grey93")
  arrow_to(167, 9.2, 167, 29.5)
  grid::popViewport()
}
save_fig("Figure_1", 106, fig1)

## 5. Figure 2: derivation of the analytic samples
fig2 <- function() {
  page(177)
  main <- c(
    paste0("Establishments in ESENER 2024 (5 or more employees)\nn = ", fmt(n$all), ", ", n$ctry, " countries"),
    paste0("Establishments with 20 or more employees\nn = ", fmt(n$s20)),
    paste0("Reported at least one of four hazards\nn = ", fmt(n$hazard)),
    paste0("Valid answer on stress action plan (primary sample)\nn = ", fmt(n$valid)),
    paste0("Complete cases, primary and score models\nn = ", fmt(n$cc)),
    paste0("Valid answers on assessment coverage\nn = ", fmt(n$cover)))
  excl <- c(
    paste0("Fewer than 20 employees\nn = ", fmt(n$all - n$s20)),
    paste0("No hazard reported, n = ", fmt(n$nohaz), "\nHazard status incomplete, n = ", fmt(n$hazunk)),
    paste0("No valid answer on action plan\nn = ", fmt(n$hazard - n$valid)),
    paste0("Missing on one or more covariates\nn = ", fmt(n$valid - n$cc)),
    paste0("Coverage items unanswered\nn = ", fmt(n$cc - n$cover)))
  y <- 161 - (0:5) * 32
  for (i in 1:6) box(4, y[i], 104, 15, main[i])
  for (i in 1:5) {
    mid <- (y[i] + y[i + 1] + 15) / 2
    arrow_to(56, y[i], 56, y[i + 1] + 15.3)
    arrow_to(56, mid, 119.7, mid)
    box(120, mid - 7.5, 66, 15, excl[i], fill = "grey93")
  }
  grid::popViewport()
}
save_fig("Figure_2", 177, fig2)

## 6. Figure 3: standardised predicted probability of no plan, by coverage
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
  data.frame(level = lv, pred = 100 * colMeans(P),
             lo = 100 * apply(P, 2, stats::quantile, 0.025),
             hi = 100 * apply(P, 2, stats::quantile, 0.975), row.names = NULL)
}
g3 <- stats::glm(gap_plan ~ cover + size + sector + interview + resp_role + top_mgmt + line_mgr +
                   resp_doc + inspected + rep_type + country, data = cov_dat, family = binomial)
set.seed(20241119)
pr <- std_pred(g3, "cover", sandwich::vcovHC(g3, type = "HC1"))
print(pr, digits = 3)
pr$level <- factor(pr$level, levels = pr$level,
                   labels = c("Both aspects\ncovered", "One aspect\ncovered",
                              "Neither aspect\ncovered", "No regular\nassessment"))
base_theme <- theme_classic(base_size = 9, base_family = fam) +
  theme(text = element_text(colour = "black"), axis.text = element_text(colour = "black", size = 9))
p3 <- ggplot(pr, aes(level, pred)) +
  geom_col(width = 0.62, fill = "#9ecae1", colour = "black", linewidth = 0.3) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.14, linewidth = 0.4) +
  geom_text(aes(y = hi, label = sprintf("%.1f%%", pred)), vjust = -0.7, size = 9 / .pt, family = fam) +
  scale_y_continuous(limits = c(0, 80), breaks = seq(0, 80, 20), expand = c(0, 0)) +
  labs(x = NULL, y = "Predicted probability of no stress action plan (%)") +
  base_theme
save_fig("Figure_3", 105, function() print(p3))

## 7. Figure 4: country-specific and pooled odds ratios
dl_meta <- function(y, se) {
  w <- 1 / se^2; k <- length(y)
  y_fe <- sum(w * y) / sum(w)
  Q    <- sum(w * (y - y_fe)^2)
  tau2 <- max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w)))
  wr   <- 1 / (se^2 + tau2)
  mu   <- sum(wr * y) / sum(wr); se_mu <- sqrt(1 / sum(wr))
  c(OR = exp(mu), lo = exp(mu - 1.96 * se_mu), hi = exp(mu + 1.96 * se_mu))
}
key_bin <- c("top_not_reg", "line_not_all", "wra_no")
size_n  <- table(cc1$country)
stage1 <- do.call(rbind, lapply(names(size_n)[size_n >= 250], function(cn) {
  g   <- droplevels(cc1[cc1$country == cn, ])
  rhs <- paste(c(key_bin, if (nlevels(g$size) > 1) "size"), collapse = " + ")
  fit <- tryCatch(suppressWarnings(
           stats::glm(stats::as.formula(paste("gap_plan ~", rhs)), data = g, family = binomial)),
           error = function(e) NULL)
  if (is.null(fit) || !isTRUE(fit$converged)) return(NULL)
  cf <- summary(fit)$coefficients
  if (!all(key_bin %in% rownames(cf))) return(NULL)
  data.frame(country = toupper(cn), term = key_bin, logOR = cf[key_bin, "Estimate"],
             se = cf[key_bin, "Std. Error"], row.names = NULL)
}))
stage1 <- stage1[is.finite(stage1$se) & stage1$se < 5, ]
countries <- data.frame(country = stage1$country, term = stage1$term, OR = exp(stage1$logOR),
                        lo = exp(stage1$logOR - 1.96 * stage1$se),
                        hi = exp(stage1$logOR + 1.96 * stage1$se), type = "Country")
pooled <- do.call(rbind, lapply(key_bin, function(k) {
  s <- stage1[stage1$term == k, ]; m <- dl_meta(s$logOR, s$se)
  data.frame(country = "Pooled", term = k, OR = m[["OR"]], lo = m[["lo"]], hi = m[["hi"]], type = "Pooled")
}))
message("Countries in Figure 4: ", length(unique(stage1$country)))
print(pooled[, c("term", "OR", "lo", "hi")], digits = 3, row.names = FALSE)

f4 <- rbind(countries, pooled)
line <- countries[countries$term == "line_not_all", ]
f4$country <- factor(f4$country, levels = c("Pooled", line$country[order(line$OR)]))
f4$panel <- factor(f4$term, levels = key_bin,
                   labels = c("Top management does not\nregularly discuss\nhealth and safety",
                              "Line managers\nnot all trained",
                              "No regular\nrisk assessment"))
p4 <- ggplot(f4, aes(x = OR, y = country, colour = type, shape = type)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey45", linewidth = 0.4) +
  geom_segment(aes(x = lo, xend = hi, yend = country), linewidth = 0.45) +
  geom_point(aes(size = type)) +
  scale_x_log10(breaks = c(0.1, 1, 10), labels = c("0.1", "1", "10")) +
  scale_colour_manual(values = c(Country = "black", Pooled = "#D55E00"), guide = "none") +
  scale_shape_manual(values = c(Country = 16, Pooled = 18), guide = "none") +
  scale_size_manual(values = c(Country = 1.4, Pooled = 3), guide = "none") +
  facet_wrap(~ panel, nrow = 1) +
  labs(x = "Odds ratio of no stress action plan (95% CI, log scale)", y = NULL) +
  base_theme +
  theme(strip.background = element_blank(), strip.text = element_text(size = 9, colour = "black"),
        panel.spacing = grid::unit(6, "mm"), axis.line.y = element_blank(), axis.ticks.y = element_blank())
save_fig("Figure_4", 190, function() print(p4))

message("\nDone. The figures are in: ", normalizePath(out_dir))
