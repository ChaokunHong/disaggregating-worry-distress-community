################################################################################
# 15c_ordinal_invariance_WLSMV.R
# ROBUSTNESS check for the primary MLR measurement-invariance analysis
# (15_measurement_invariance.R). Re-tests configural / (threshold+loading) /
# (+intercept) invariance of the DASS-21 three-factor and the worry five-factor
# models across Indonesia / Nepal / Vietnam using an ORDERED-CATEGORICAL
# estimator (WLSMV, theta parameterization, Wu & Estabrook 2016 identification
# via semTools::measEq.syntax), which is the appropriate treatment for the
# 4-level ordinal items rather than the continuous MLR used in the main text.
#
# SPARSE-CATEGORY HANDLING (disclosed): on the listwise-complete subsample used
# by WLSMV, several items have an EMPTY top response category (3) in Vietnam,
# which makes the corresponding threshold non-estimable in a multi-group ordinal
# model. For those items only, the top two categories are collapsed (3 -> 2) in
# ALL groups so every item has a category structure observed in every country.
#   DASS-21 collapsed: q47_1, q47_2, q47_4, q47_7, q47_11, q47_12, q47_15, q47_20
#   Worry   collapsed: q51_4_severe
# Output: TableS_Ordinal_Invariance_WLSMV.csv (robustness companion to S13).
################################################################################

suppressPackageStartupMessages({
  library(lavaan); library(semTools); library(dplyr); library(readr)
})

base_dir <- "/Users/hongchaokun/Documents/PhD/COVID_19"
proj_dir <- file.path(base_dir, "v3_stress_process")
tab_dir  <- file.path(proj_dir, "Analysis", "tables")
out_dir  <- file.path(proj_dir, "Analysis", "output")

d <- readRDS(file.path(out_dir, "spear_analysis_augmented.rds")) %>%
  filter(complete_dass)
cat("N:", nrow(d), " | by country:\n"); print(table(d$country))

# ── sparse-category collapse (level 3 -> 2 for the affected items) ───────────
dass_collapse  <- c("q47_1","q47_2","q47_4","q47_7","q47_11","q47_12","q47_15","q47_20")
worry_collapse <- c("q51_4_severe")
for (it in c(dass_collapse, worry_collapse))
  d[[it]] <- ifelse(d[[it]] == 3L, 2L, d[[it]])

dass_items  <- paste0("q47_", 1:21)
worry_items <- c("q51_1_lonely","q51_2_quarantine","q51_3_infected","q51_4_severe",
                 "q51_5_death","q51_6_health_system","q51_7_education","q51_8_teaching",
                 "q51_9_children_home","q51_10_income","q51_11_food","q51_12_water",
                 "q51_13_medicine","q51_14_rent","q51_15_debt","q51_16_agri",
                 "q51_17_harvest","q51_18_produce","q51_19_stigma","q51_20_abuse",
                 "q51_21_recession")

dass_mod <- '
  DEP =~ q47_3 + q47_5 + q47_10 + q47_13 + q47_16 + q47_17 + q47_21
  ANX =~ q47_2 + q47_4 + q47_7 + q47_9 + q47_15 + q47_19 + q47_20
  STR =~ q47_1 + q47_6 + q47_8 + q47_11 + q47_12 + q47_14 + q47_18
'
worry_mod <- '
  HFEAR =~ q51_2_quarantine + q51_3_infected + q51_4_severe + q51_5_death + q51_6_health_system
  ECON  =~ q51_10_income + q51_14_rent + q51_15_debt + q51_16_agri + q51_17_harvest + q51_18_produce + q51_21_recession
  BNEED =~ q51_11_food + q51_12_water + q51_13_medicine
  SOC   =~ q51_1_lonely + q51_7_education + q51_8_teaching + q51_9_children_home
  STIG  =~ q51_19_stigma + q51_20_abuse
'

fit_ordinal <- function(model, items, geq) {
  syn <- measEq.syntax(configural.model = model, data = d, ordered = items,
                       parameterization = "theta", ID.fac = "std.lv",
                       ID.cat = "Wu.Estabrook.2016", group = "country",
                       group.equal = geq)
  cfa(as.character(syn), data = d, group = "country", ordered = items,
      parameterization = "theta", estimator = "WLSMV")
}

run_chain <- function(model, items, label) {
  levels <- list(
    Configural = "configural",
    `Threshold + loading` = c("thresholds","loadings"),
    `+ Intercept`         = c("thresholds","loadings","intercepts")
  )
  fits <- lapply(levels, function(g)
    tryCatch(fit_ordinal(model, items, g), error = function(e) {
      cat("  [", label, "] level failed:", conditionMessage(e), "\n"); NULL }))
  ext <- function(m, lbl) {
    if (is.null(m)) return(data.frame(level = lbl, cfi = NA, tli = NA,
                                      rmsea = NA, srmr = NA, chisq = NA, df = NA))
    fm <- fitMeasures(m, c("cfi.scaled","tli.scaled","rmsea.scaled","srmr","chisq.scaled","df.scaled"))
    data.frame(level = lbl, cfi = round(fm[[1]],3), tli = round(fm[[2]],3),
               rmsea = round(fm[[3]],3), srmr = round(fm[[4]],3),
               chisq = round(fm[[5]],1), df = round(fm[[6]]))
  }
  res <- bind_rows(Map(ext, fits, names(fits))) %>% mutate(model = label, .before = 1)
  res$delta_cfi   <- c(NA, diff(res$cfi))
  res$delta_rmsea <- c(NA, diff(res$rmsea))
  res
}

cat("\n── DASS-21 ordinal (WLSMV) invariance ──\n")
dass_res <- run_chain(dass_mod, dass_items, "DASS-21 (3-factor, WLSMV)")
print(dass_res)

cat("\n── Worry 5-factor ordinal (WLSMV) invariance ──\n")
worry_res <- run_chain(worry_mod, worry_items, "Worry (5-factor, WLSMV)")
print(worry_res)

out <- bind_rows(dass_res, worry_res)
write_csv(out, file.path(tab_dir, "TableS_Ordinal_Invariance_WLSMV.csv"))
cat("\nWrote: TableS_Ordinal_Invariance_WLSMV.csv\n")
cat("Rule (Chen 2007): ΔCFI ≤ .010 (with ΔRMSEA ≤ .015) supports the added constraint.\n")
cat("\n=== 15c_ordinal_invariance_WLSMV.R COMPLETE ===\n")
