################################################################################
# 26_format_tables_for_journal.R
# ------------------------------------------------------------------------------
# Produce journal-ready Tables 1-3 (main) and S1-S20 (supplementary) in two formats:
#   (a) Publication_Tables_journal.xlsx — one sheet per manuscript table
#   (b) Publication_Tables_journal.docx — native Word tables, Times New Roman,
#       booktabs three-line style (top 1.25pt, header divider 0.5pt, bottom 1.25pt),
#       first column left-aligned, numeric columns right-aligned.
#
# Display-item trim 2026-04-19: main text reduced from 13 to 9 display items.
# Old main Tables 2/3/5 and old main Figure 3 moved into supplementary under
# narrative-order cascade (S2 psychometrics, S8 correlations, S12 mediation CC,
# Figure S3 country violins). See memory/project_spear_display_item_trim.md.
#
# Source of truth: Analysis/tables/*.csv (canonical pipeline outputs).
# Labels for categorical variables come verbatim from the SPEAR community
# questionnaire (Data/Codebook/Codebook SPEAR community.docx).
#
# Run after any analysis change:
#   Rscript Analysis/R/26_format_tables_for_journal.R
################################################################################

suppressPackageStartupMessages({
  library(openxlsx); library(dplyr); library(readr)
  library(officer);  library(flextable)
})

base     <- "/Users/hongchaokun/Documents/PhD/COVID_19/v3_stress_process"
sub_dir  <- "/Users/hongchaokun/Documents/PhD/COVID_19/v3_stress_process/Submission/Tables"
xlsx_out <- file.path(sub_dir, "Publication_Tables_journal.xlsx")
docx_out <- file.path(sub_dir, "Publication_Tables_journal.docx")

csv_path <- function(f) file.path(base, "Analysis/tables", f)

# ── Fill in missing p-values from analytic data (Kruskal–Wallis) ─────────
# Table 1 CSV has NA p-values for comorbidity, gen_health, and worry_safety_stigma
# (Fisher exact did not compute for these large-cell variables). These are all
# ordinal, so Kruskal–Wallis on the analytic sample is appropriate.
missing_pvalues <- local({
  rds_path <- file.path(base, "Analysis/output/spear_analysis_augmented.rds")
  if (!file.exists(rds_path)) return(list())
  d <- readRDS(rds_path)
  # Analytic sample filter: complete DASS (matches Table 1 n = 1,462)
  if ("complete_dass" %in% names(d)) d <- d[d$complete_dass, ]
  list(
    comorbidity         = suppressWarnings(kruskal.test(
      as.numeric(d$comorbidity) ~ d$country))$p.value,
    gen_health          = suppressWarnings(kruskal.test(
      as.numeric(d$gen_health) ~ d$country))$p.value,
    worry_safety_stigma = suppressWarnings(kruskal.test(
      as.numeric(d$worry_safety_stigma) ~ d$country))$p.value
  )
})
cat("Computed Kruskal-Wallis p-values for Table 1 gaps:\n")
for (k in names(missing_pvalues)) cat(sprintf("  %-22s p = %.3g\n", k, missing_pvalues[[k]]))
cat("\n")

# ── Helpers ────────────────────────────────────────────────────────────────
fmt_p <- function(p) {
  p <- suppressWarnings(as.numeric(p))
  if (is.na(p)) return("—")
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}
fmt_num <- function(x, digits = 3) {
  x <- suppressWarnings(as.numeric(x))
  if (is.na(x)) return("—")
  sprintf(paste0("%.", digits, "f"), x)
}
fmt_beta_ci <- function(beta, lo, hi, digits = 3) {
  b <- suppressWarnings(as.numeric(beta))
  l <- suppressWarnings(as.numeric(lo))
  h <- suppressWarnings(as.numeric(hi))
  if (any(is.na(c(b, l, h)))) return("—")
  sprintf(paste0("%.", digits, "f (", "%.", digits, "f", ", ",
                 "%.", digits, "f)"), b, l, h)
}

# ── Label dictionaries (verified against codebook; see FOOTNOTES) ──────────
var_label_long <- c(
  age                   = "Age, years",
  female                = "Female",
  ethnicity_minority    = "Ethnic minority",
  education             = "Education",
  employment            = "Employment status",
  `employmentPart-time/casual` = "Employment: Part-time/casual",
  employmentStudent     = "Employment: Student",
  `employmentNot working` = "Employment: Not working",
  comorbidity           = "Comorbidity count",
  gen_health            = "Self-rated general health (pre-pandemic)",
  perceived_risk        = "Perceived health threat",
  risk_self             = "Concern about personal COVID-19 risk",
  health_trust          = "Health-system trust",
  livelihood_disruption = "Livelihood disruption",
  worry_health_fear     = "Worry: health fears",
  worry_economic        = "Worry: economic concerns",
  worry_basic_needs     = "Worry: basic needs",
  worry_social          = "Worry: social/family disruption",
  worry_safety_stigma   = "Worry: safety/stigma",
  depression            = "DASS-21 depression",
  anxiety               = "DASS-21 anxiety",
  stress                = "DASS-21 stress",
  z_depression          = "DASS-21 depression (z)",
  z_anxiety             = "DASS-21 anxiety (z)",
  z_stress              = "DASS-21 stress (z)",
  country               = "Country (fixed effects)",
  countryNepal          = "Country: Nepal (vs Indonesia)",
  countryVietnam        = "Country: Vietnam (vs Indonesia)",
  `(Intercept)`         = "Intercept",
  female1               = "Female (vs male)",
  ethnicity_minority1   = "Ethnic minority (vs majority)",
  worry_total           = "Worry: total (21 items)"
)

edu_lvl        <- c(`0` = "No formal education",
                    `1` = "Primary, incomplete",
                    `2` = "Primary, completed",
                    `3` = "Secondary / high school, completed",
                    `4` = "Intermediate / Diploma",
                    `5` = "Bachelor's",
                    `6` = "Postgraduate (Master's / PhD)")
gen_health_lvl <- c(`1` = "Very poor", `2` = "Poor",   `3` = "Fair",
                    `4` = "Good",      `5` = "Very good")
risk_self_lvl  <- c(`0` = "Not at all concerned",
                    `1` = "Moderately concerned",
                    `2` = "Very concerned")

get_label <- function(k) {
  if (!is.null(var_label_long[[k]])) return(var_label_long[[k]])
  k
}

# ── Table 1 (Sample characteristics) ──────────────────────────────────────
clean_table1 <- function() {
  raw <- read_csv(csv_path("Table1_Sample_Characteristics.csv"),
                  show_col_types = FALSE)
  rows <- list()
  add <- function(v, o = "", i = "", n = "", vn = "", p = "") {
    rows[[length(rows) + 1L]] <<- data.frame(
      Variable = v, Overall = o, Indonesia = i, Nepal = n,
      Vietnam = vn, p_value = p, stringsAsFactors = FALSE)
  }
  plan <- list(
    list(k = "age",                   type = "cont",
         lab = "Age, years — mean (SD)"),
    list(k = "female",                type = "dich",
         lab = "Female — n (%)"),
    list(k = "ethnicity_minority",    type = "dich",
         lab = "Ethnic minority — n (%)†"),
    list(k = "education",             type = "cat", lvl = edu_lvl,
         lab = "Education — n (%)"),
    list(k = "employment",            type = "cat", lvl = NULL,
         lab = "Employment status — n (%)†"),
    list(k = "comorbidity",           type = "cat", lvl = NULL,
         lab = "Comorbidity count — n (%)"),
    list(k = "gen_health",            type = "cat", lvl = gen_health_lvl,
         lab = "Self-rated general health (pre-pandemic) — n (%)"),
    list(k = "perceived_risk",        type = "cont",
         lab = "Perceived health threat (0–30) — mean (SD)"),
    list(k = "risk_self",             type = "cat", lvl = risk_self_lvl,
         lab = "Concern about personal COVID-19 risk — n (%)"),
    list(k = "health_trust",          type = "cat", lvl = NULL,
         lab = "Health-system trust (0–8) — n (%)"),
    list(k = "livelihood_disruption", type = "cont",
         lab = "Livelihood disruption (0–12) — mean (SD)"),
    list(k = "worry_health_fear",     type = "cont",
         lab = "Worry: health fears (0–15) — mean (SD)"),
    list(k = "worry_economic",        type = "cont",
         lab = "Worry: economic concerns (0–21) — mean (SD)"),
    list(k = "worry_basic_needs",     type = "cont",
         lab = "Worry: basic needs (0–9) — mean (SD)"),
    list(k = "worry_social",          type = "cont",
         lab = "Worry: social/family disruption (0–12) — mean (SD)"),
    list(k = "worry_safety_stigma",   type = "cat", lvl = NULL,
         lab = "Worry: safety/stigma (0–6) — n (%)"),
    list(k = "depression",            type = "cont",
         lab = "DASS-21 depression (0–42) — mean (SD)"),
    list(k = "anxiety",               type = "cont",
         lab = "DASS-21 anxiety (0–42) — mean (SD)"),
    list(k = "stress",                type = "cont",
         lab = "DASS-21 stress (0–42) — mean (SD)")
  )
  for (item in plan) {
    sub <- raw %>% filter(variable == item$k)
    pv_row <- sub %>% filter(row_type == "label")
    # Fall back to Kruskal-Wallis if original p.value is NA (comorbidity,
    # gen_health, worry_safety_stigma)
    raw_p <- if (nrow(pv_row)) pv_row$p.value[1] else NA
    if (is.na(raw_p) && !is.null(missing_pvalues[[item$k]])) {
      raw_p <- missing_pvalues[[item$k]]
    }
    pv <- fmt_p(raw_p)
    if (item$type %in% c("cont", "dich")) {
      r <- sub %>% filter(row_type == "label") %>% slice(1)
      add(item$lab, r$stat_0, r$stat_1, r$stat_2, r$stat_3, pv)
    } else {
      add(item$lab, "", "", "", "", pv)
      lr <- sub %>% filter(row_type == "level")
      for (i in seq_len(nrow(lr))) {
        raw_lvl  <- lr$label[i]
        nice     <- if (!is.null(item$lvl) && !is.na(item$lvl[raw_lvl]))
                      item$lvl[[raw_lvl]] else raw_lvl
        add(paste0("    ", nice),
            lr$stat_0[i], lr$stat_1[i], lr$stat_2[i], lr$stat_3[i], "")
      }
    }
  }
  list(
    number = "Table 1",
    title  = "Table 1. Sample characteristics by country (N = 1,462).",
    header = c("Variable", "Overall\n(N = 1,462)", "Indonesia\n(N = 607)",
               "Nepal\n(N = 460)", "Vietnam\n(N = 395)", "p-value¹"),
    data   = bind_rows(rows),
    footnotes = c(
      "¹ Between-country test: χ² without continuity correction for dichotomous and non-ordinal categorical variables (female, ethnic minority, education, employment); Kruskal–Wallis on the ordinal score for continuous variables and for ordinal variables (age, perceived health threat, livelihood disruption, all five worry sub-domains, DASS-21 subscales, comorbidity count, pre-pandemic general health, COVID-19 risk concern, health-system trust, and safety/stigma worry score).",
      "† Percentages within each column are calculated on non-missing respondents for that variable (ethnicity N_complete = 1,215; employment N_complete = 1,365).",
      "DASS-21 scale range 0–42 reflects the DASS-42–equivalent after ×2 prorating (Methods §2.2).",
      "Variable labels for education, general health, and COVID-19 risk concern are taken verbatim from the SPEAR community questionnaire."
    )
  )
}

# ── Table 2 (Psychometric properties) ──────────────────────────────────────
clean_table2 <- function() {
  raw <- read_csv(csv_path("Table2_psychometric_properties.csv"),
                  show_col_types = FALSE)
  out <- raw %>%
    transmute(
      Construct = construct,
      `Items (n)` = as.character(n_items),
      `Complete respondents (n)` = format(n_complete, big.mark = ","),
      `Cronbach's α` = sprintf("%.3f", alpha),
      `McDonald's ω_total` = sprintf("%.3f", omega_total)
    )
  list(
    number = "Table S1",
    title  = "Table S1. Psychometric properties of composite measures. Cronbach's α and McDonald's ω total for the three DASS-21 subscales, the five worry sub-domains, the original 21-item worry composite, behavioural compliance, preventive behaviours, and lifestyle disruption (n complete per scale indicated).",
    header = names(out),
    data   = out,
    footnotes = c(
      "α = Cronbach's alpha; ω_total = McDonald's omega total. Complete respondents refers to participants with non-missing data on all items in the composite; full-inventory analyses used multiple imputation (see Methods).",
      "\"Worry: Total (original)\" is the 21-item sum used in aggregate-worry sensitivity analysis (§3.7); \"Worry: Safety/stigma\" is a 2-item composite and its Spearman–Brown corrected reliability is 0.864."
    )
  )
}

# ── Table 3 (Correlation matrix) ───────────────────────────────────────────
clean_table3 <- function() {
  raw <- read_csv(csv_path("Table3_correlation_matrix.csv"),
                  show_col_types = FALSE)
  # First column is row labels (unnamed -> ...1)
  names(raw)[1] <- "row"
  # Relabel rows and columns with human names
  new_labels <- c(
    age                   = "1. Age",
    education             = "2. Education",
    comorbidity           = "3. Comorbidity count",
    worry_health_fear     = "4. Worry: health fears",
    worry_economic        = "5. Worry: economic",
    worry_basic_needs     = "6. Worry: basic needs",
    worry_social          = "7. Worry: social",
    worry_safety_stigma   = "8. Worry: safety/stigma",
    livelihood_disruption = "9. Livelihood disruption",
    perceived_risk        = "10. Perceived health threat",
    risk_self             = "11. COVID-19 risk concern",
    health_trust          = "12. Health-system trust",
    z_depression          = "13. DASS depression (z)",
    z_anxiety             = "14. DASS anxiety (z)",
    z_stress              = "15. DASS stress (z)"
  )
  raw <- raw %>% mutate(row = new_labels[row])
  # Numeric formatting: 2 decimals; diagonal = 1.00; upper triangle masked
  n <- nrow(raw); labels <- raw$row
  out <- data.frame(Variable = labels, stringsAsFactors = FALSE)
  for (j in seq_len(n)) {
    col_new <- character(n)
    for (i in seq_len(n)) {
      val <- suppressWarnings(as.numeric(raw[[i + 1]][j]))
      if (i > j)      col_new[i] <- ""                     # upper triangle blank
      else if (i == j) col_new[i] <- "1.00"
      else             col_new[i] <- sprintf("%.2f", val)
    }
    # Short column header: just number
    col_short <- sub("\\..*", "", labels[j])
    out[[col_short]] <- col_new
  }
  list(
    number = "Table S19",
    title  = "Table S19. Correlation matrix (Spearman) among key analytic variables. Pairwise correlations between the five worry sub-domains, age, education, comorbidity count, livelihood disruption, perceived health threat, self-assessed infection risk, health-system trust, and the three z-standardised DASS-21 outcomes (n = 1,462 after MI pooling).",
    header = names(out),
    data   = out,
    footnotes = c(
      "Values are Spearman rank correlations. Column numbers correspond to row numbers in the left-hand column. Upper triangle is left blank because the matrix is symmetric.",
      "DASS subscales are z-standardised as used in regression analyses; worry sub-domains and most covariates are on their raw scales (see Methods §2.2 and Table S2 for scoring)."
    )
  )
}

# ── Table 4 (Primary regression) ───────────────────────────────────────────
clean_table4 <- function() {
  raw <- read_csv(csv_path("Table4_Primary_Results_MI.csv"),
                  show_col_types = FALSE)
  raw <- raw %>% filter(term != "(Intercept)")
  out <- raw %>%
    transmute(
      Outcome      = outcome,
      Predictor    = sapply(term, get_label),
      `β (95% CI)` = mapply(fmt_beta_ci, estimate, conf.low, conf.high,
                                USE.NAMES = FALSE),
      `FMI`        = ifelse(is.na(fmi), "—", sprintf("%.3f", fmi)),
      `p (raw)`    = sapply(p.value, fmt_p),
      `p_adj (BH, 15-test family)` = ifelse(is.na(p_adj_family15), "—",
                                            sapply(p_adj_family15, fmt_p))
    )
  list(
    number = "Table 2",
    title  = "Table 2. Primary multilevel linear regression — MI Rubin-pooled coefficients for five worry sub-domains and covariates predicting DASS-21 depression, anxiety, and stress (N = 1,462; m = 30 imputations; random intercept for site).",
    header = names(out),
    data   = out,
    footnotes = c(
      "Estimates are multilevel linear-regression coefficients from the primary M3 specification (Block 1 demographics + Block 2 crisis context + 5 worry sub-domains + country fixed effects + site random intercept), fitted on each of 30 MICE imputations and Rubin-pooled.",
      "Outcomes are z-standardised DASS-21 subscales; worry predictors are on their raw summed scales (see Table S2 for ranges).",
      "β = fixed-effect coefficient; 95% CI = Rubin-pooled confidence interval; FMI = fraction of missing information; p (raw) = Rubin-pooled p-value; p_adj = Benjamini–Hochberg-adjusted p-value across the 15 pre-specified worry × outcome tests (see Methods §2.3).",
      "Covariate p-values are uncorrected as covariates are outside the 15-test pre-specified family."
    )
  )
}

# ── Table 5 (Mediation CC bootstrap comparator) ────────────────────────────
clean_table5 <- function() {
  raw <- read_csv(csv_path("Table5_Mediation_Results.csv"),
                  show_col_types = FALSE)
  out <- raw %>%
    transmute(
      `Mediation pathway` = label,
      `Indirect β (95% CI)` = mapply(fmt_beta_ci, ACME, ACME_lo, ACME_hi,
                                          USE.NAMES = FALSE),
      `Indirect p` = sapply(ACME_p, fmt_p),
      `Direct β (95% CI)` = mapply(fmt_beta_ci, ade, ade_ci_low, ade_ci_high,
                                        USE.NAMES = FALSE),
      `Direct p`   = sapply(ade_p, fmt_p),
      `Total β` = sapply(total, function(x) fmt_num(x, 3)),
      `Proportion mediated` = sprintf("%.1f%%", prop_med * 100),
      `n` = format(n, big.mark = ",")
    )
  list(
    number = "Table S20",
    title  = "Table S20. Mediation: indirect effects (complete-case bootstrap comparator). Bias-corrected percentile bootstrap estimates of the five pre-specified indirect pathways (500 bootstraps on complete cases, n = 1,340–1,411 per pathway). Reported as comparator only; see Table S10 for the Rubin-pooled primary mediation analysis.",
    header = names(out),
    data   = out,
    footnotes = c(
      "Non-parametric bootstrap (500 resamples) on complete cases (n = 1,340–1,411 per pathway).",
      "Cross-sectional mediation is a decomposition of observed covariation under a hypothesised direction; it is not a causal estimate (see Methods §2.3 and Maxwell & Cole 2007).",
      "The Rubin-pooled bootstrap-after-imputation results (primary) are in Table S10."
    )
  )
}

# ── Table 6 (Country-stratified) ───────────────────────────────────────────
clean_table6 <- function() {
  raw <- read_csv(csv_path("Table6_Country_Stratified_Multilevel.csv"),
                  show_col_types = FALSE)
  # Keep only worry sub-domains (the focal block) to keep the table short
  focal_terms <- c("worry_health_fear", "worry_economic", "worry_basic_needs",
                   "worry_social", "worry_safety_stigma")
  raw <- raw %>% filter(term %in% focal_terms)
  out <- raw %>%
    transmute(
      Country    = country,
      Outcome    = outcome,
      Predictor  = sapply(term, get_label),
      `β (95% CI)` = mapply(fmt_beta_ci, estimate, conf.low, conf.high,
                                 USE.NAMES = FALSE),
      `p (raw)`  = sapply(p.value, fmt_p)
    ) %>%
    arrange(factor(Country, levels = c("Indonesia", "Nepal", "Vietnam")),
            factor(Outcome, levels = c("Depression", "Anxiety", "Stress")))
  list(
    number = "Table 3",
    title  = "Table 3. Country-stratified multilevel regression — five worry sub-domains only (complete-case; within-country k = 3 Indonesia / 6 Nepal / 4 Vietnam).",
    header = names(out),
    data   = out,
    footnotes = c(
      "Country-stratified estimates are presented descriptively; within-country cluster counts fall below Maas–Hox thresholds for variance-component estimation, and non-support for full scalar measurement invariance precludes inferential level comparisons (see Methods §2.3 and §3.6).",
      "p-values are raw (uncorrected); no multiple-comparison correction is applied across the 45 country × worry × outcome cells. Covariates and country fixed effects are retained in each model but not shown here (full tables in Supplementary Tables S12)."
    )
  )
}

# ── Generic cleaner for Supp tables: strip column names nicely, keep data ──
clean_supp_simple <- function(file, table_number, title, footnotes = NULL,
                              column_rename = NULL, row_rename_col = NULL,
                              row_rename_map = NULL, drop_cols = NULL,
                              numeric_digits = 3) {
  raw <- read_csv(csv_path(file), show_col_types = FALSE)
  if (!is.null(drop_cols)) {
    raw <- raw %>% select(-any_of(drop_cols))
  }
  if (!is.null(row_rename_col) && !is.null(row_rename_map)) {
    col <- row_rename_col
    raw[[col]] <- ifelse(raw[[col]] %in% names(row_rename_map),
                         row_rename_map[raw[[col]]], raw[[col]])
  }
  # Format numeric columns
  for (j in seq_along(raw)) {
    if (is.numeric(raw[[j]])) {
      raw[[j]] <- ifelse(is.na(raw[[j]]), "—",
                         sprintf(paste0("%.", numeric_digits, "f"), raw[[j]]))
    }
  }
  if (!is.null(column_rename)) {
    for (old in names(column_rename)) {
      idx <- which(names(raw) == old)
      if (length(idx)) names(raw)[idx] <- column_rename[[old]]
    }
  }
  list(number = table_number, title = title,
       header = names(raw), data = raw, footnotes = footnotes)
}

# ── Build all 23 tables (3 main + 20 supp, post 2026-04-19 trim) ──────────
# Reassembly reflects the 13->9 display-item trim: main Tables 2/3/5 and
# main Figure 3 were moved into supplementary per narrative-order cascade
# (see memory file project_spear_display_item_trim.md for mapping).

tables <- list()

# ── Main text (3 tables) ─────────────────────────────────────────────────
tables[[length(tables) + 1L]] <- clean_table1()    # Table 1: Sample characteristics
tables[[length(tables) + 1L]] <- clean_table4()    # Table 2: Primary MI (function still named clean_table4; number/title now "Table 2.")
tables[[length(tables) + 1L]] <- clean_table6()    # Table 3: Country-stratified (function named clean_table6; number/title now "Table 3.")

# ── Supp data-prep: invariance (for S4 + S5), mediation (for S11), SEM (for S13) ──
inv         <- read_csv(csv_path("TableS13_Measurement_Invariance.csv"),  show_col_types = FALSE)
inv_partial <- read_csv(csv_path("TableS13b_Partial_Invariance.csv"),     show_col_types = FALSE)

fmt_df_for_docx <- function(df, digits = 3) {
  df <- as.data.frame(df)
  for (j in seq_along(df)) {
    if (is.numeric(df[[j]])) {
      df[[j]] <- ifelse(is.na(df[[j]]), "—",
                        sprintf(paste0("%.", digits, "f"), df[[j]]))
    }
  }
  df
}

dass_inv   <- inv %>% filter(model == "DASS-21 (3-factor)")
dass_inv_p <- inv_partial %>% filter(model == "DASS-21 (3-factor)")
dass_combined <- bind_rows(
  dass_inv %>% transmute(
    Step    = level,
    `χ²` = sprintf("%.1f", chisq),
    df      = as.character(df),
    CFI     = sprintf("%.3f", cfi),
    TLI     = sprintf("%.3f", tli),
    RMSEA   = sprintf("%.3f", rmsea),
    SRMR    = sprintf("%.3f", srmr),
    `ΔCFI` = ifelse(is.na(delta_cfi), "—", sprintf("%.3f", delta_cfi)),
    Support = ifelse(is.na(delta_cfi), "— (reference)",
                     ifelse(abs(delta_cfi) <= 0.01, "Supported", "Not supported"))
  ),
  dass_inv_p %>% filter(n_freed == 4) %>% transmute(
    Step    = "Partial scalar (4/21 intercepts freed)",
    `χ²` = "—", df = "—",
    CFI     = sprintf("%.3f", cfi_scaled),
    TLI     = "—",
    RMSEA   = sprintf("%.3f", rmsea_scaled),
    SRMR    = "—",
    `ΔCFI` = sprintf("%.3f", delta_cfi_from_metric),
    Support = "Supported"
  )
)

wr_inv   <- inv %>% filter(model == "Worry (5-factor)")
wr_inv_p <- inv_partial %>% filter(model == "Worry (5-factor)")
wr_combined <- bind_rows(
  wr_inv %>% transmute(
    Step    = level,
    `χ²` = sprintf("%.1f", chisq),
    df      = as.character(df),
    CFI     = sprintf("%.3f", cfi),
    TLI     = sprintf("%.3f", tli),
    RMSEA   = sprintf("%.3f", rmsea),
    SRMR    = sprintf("%.3f", srmr),
    `ΔCFI` = ifelse(is.na(delta_cfi), "—", sprintf("%.3f", delta_cfi)),
    Support = ifelse(is.na(delta_cfi), "— (reference)",
                     ifelse(abs(delta_cfi) <= 0.01, "Supported", "Not supported"))
  ),
  wr_inv_p %>% filter(n_freed == 4) %>% transmute(
    Step    = "Partial scalar (4/21 intercepts freed)",
    `χ²` = "—", df = "—",
    CFI     = sprintf("%.3f", cfi_scaled),
    TLI     = "—",
    RMSEA   = sprintf("%.3f", rmsea_scaled),
    SRMR    = "—",
    `ΔCFI` = sprintf("%.3f", delta_cfi_from_metric),
    Support = "Supported"
  )
)

mediation <- read_csv(csv_path("TableS17_Mediation_Rubin_Pooled.csv"), show_col_types = FALSE)
mediation_rubin <- mediation %>%
  transmute(
    `Mediation pathway` = label,
    `m` = as.character(m_imputations),
    `Bootstraps per imputation` = format(n_bootstraps, big.mark = ","),
    `Indirect β (95% CI)` = mapply(fmt_beta_ci, acme, acme_ci_low, acme_ci_high, USE.NAMES = FALSE),
    `Indirect p`   = sapply(acme_p, fmt_p),
    `FMI (indirect)` = sapply(acme_fmi, fmt_p),
    `Direct β (95% CI)` = mapply(fmt_beta_ci, ade, ade_ci_low, ade_ci_high, USE.NAMES = FALSE),
    `Direct p`     = sapply(ade_p, fmt_p),
    `Proportion mediated` = sprintf("%.1f%%", prop_mediated * 100)
  )

sem_fit <- read_csv(csv_path("TableS2b_SEM_fit_indices.csv"), show_col_types = FALSE)
sem_fit_fmt <- sem_fit %>%
  transmute(
    `SEM specification` = model,
    `Post-estimation admissibility check passed` =
      ifelse(as.logical(post_check), "Yes", "No \u2014 negative residual variance"),
    CFI   = sprintf("%.3f", CFI),
    TLI   = sprintf("%.3f", TLI),
    RMSEA = sprintf("%.3f", RMSEA),
    SRMR  = sprintf("%.3f", SRMR)
  )

# ── Supplementary (S1\u2013S20) in strict reading-order (pass 3 2026-04-19) ───

# S1 \u2014 Psychometrics (Methods \u00A72.2 first citation; was main Table 2)
tables[[length(tables) + 1L]] <- clean_table2()

# S2 \u2014 Variable construction (Methods \u00A72.2 worry + covariates paragraphs)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS8_Variable_Construction.csv", "Table S2",
  "Table S2. Variable construction \u2014 items, scoring rules, ranges, and handling rules for every variable used in the analysis.",
  footnotes = "NA = not applicable (e.g., single-item variables have no \u03B1).")

# S3 \u2014 EFA/CFA worry inventory (Methods \u00A72.3 first \u00A72.3 citation)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS1_EFA_worry_loadings.csv", "Table S3",
  "Table S3. Split-sample worry inventory validation \u2014 EFA loadings (n = 660 development half) and hold-out CFA fit (n = 660; WLSMV).",
  footnotes = c(
    "Maximum-likelihood extraction, oblimin rotation on polychoric correlations; Horn's parallel analysis selected a 5-factor solution.",
    "Hold-out CFA (n = 660, WLSMV): CFI = 0.990, TLI = 0.988, RMSEA = 0.068, SRMR = 0.076."
  ),
  numeric_digits = 3)

# S4 \u2014 DASS-21 invariance (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- list(
  number = "Table S4",
  title  = "Table S4. Measurement invariance \u2014 DASS-21 three-factor model across Indonesia, Nepal, and Vietnam (MLR estimator).",
  header = names(dass_combined), data = dass_combined,
  footnotes = c(
    "Configural model fits the same three-factor structure in each country without parameter constraints.",
    "Metric invariance constrains loadings equal; scalar invariance additionally constrains thresholds equal; partial scalar invariance frees four intercepts (q47_15, q47_1, q47_8, q47_14) that exhibited cross-country non-invariance.",
    "Criterion for invariance support: |\u0394CFI| \u2264 0.01 vs the next-less-constrained model (Chen 2007)."
  )
)

# S5 \u2014 Worry 5-factor invariance (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- list(
  number = "Table S5",
  title  = "Table S5. Measurement invariance \u2014 worry five-factor model across Indonesia, Nepal, and Vietnam (MLR estimator).",
  header = names(wr_combined), data = wr_combined,
  footnotes = c(
    "Freed intercepts for partial scalar: q51_8 (teaching), q51_2 (quarantine), q51_3 (infected), q51_9 (children-home) \u2014 items likely to carry country-specific semantic load related to school closures and household composition.",
    "Criterion for invariance support: |\u0394CFI| \u2264 0.01 vs the next-less-constrained model."
  )
)

# S6 \u2014 Missing data (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS4_Missingness_Comparison.csv", "Table S6",
  "Table S6. Missing-data pattern and per-coefficient fraction of missing information.",
  footnotes = "FMI values are Rubin-pooled across m = 30 imputations.")

# S7 \u2014 MI congeniality (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS14_MI_Congeniality_Sensitivity.csv", "Table S7",
  "Table S7. MI congeniality sensitivity \u2014 primary coefficients with site fixed effects retained in the imputation model vs the primary MICE specification.",
  footnotes = "Directional and magnitude consistency between the two specifications supports congeniality of the primary MICE specification.")

# S8 \u2014 Cohen's f\u00B2 (Methods \u00A72.3; first mentioned BEFORE VIF in text)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS20_fsq_worry.csv", "Table S8",
  "Table S8. Cohen's f\u00B2 for the worry block (M3 over M2) \u2014 local effect size of the five worry sub-domains after adjustment for both covariate blocks.",
  footnotes = "Cohen's f\u00B2 benchmarks: 0.02 small, 0.15 medium, 0.35 large.")

# S9 \u2014 VIF + ICC (Methods \u00A72.3; merged from TableS18_VIF.csv + TableS7_Worry_ICC.csv)
vif_raw <- read_csv(csv_path("TableS18_VIF.csv"), show_col_types = FALSE)
icc_raw <- read_csv(csv_path("TableS7_Worry_ICC.csv"), show_col_types = FALSE)

# VIF is identical across outcome models (same predictor set); collapse to one VIF col.
# ICC is only defined for the 5 worry sub-domains (property of the exposure's
# between-site clustering). Non-worry predictors get "\u2014" for ICC.
icc_lookup <- setNames(icc_raw$icc,        icc_raw$worry_domain)
pct_lookup <- setNames(icc_raw$between_pct, icc_raw$worry_domain)

s9_data <- vif_raw %>%
  transmute(
    Predictor = ifelse(term %in% names(var_label_long),
                       var_label_long[term], term),
    VIF = sprintf("%.2f", z_depression),   # identical across 3 outcome models
    ICC = ifelse(term %in% names(icc_lookup),
                 sprintf("%.3f", icc_lookup[term]), "\u2014"),
    `Between-site variance (%)` = ifelse(term %in% names(pct_lookup),
                                          sprintf("%.1f", pct_lookup[term]), "\u2014")
  )

tables[[length(tables) + 1L]] <- list(
  number = "Table S9",
  title  = "Table S9. Variance inflation factors (VIF) and intraclass correlations (ICC) for the M3 primary model fixed-effects block.",
  header = names(s9_data), data = s9_data,
  footnotes = c(
    "VIF values are identical across the three outcome models because each M3 specification uses the same predictor set; conventional concern thresholds are VIF \u2265 5 (moderate) or \u2265 10 (serious).",
    "ICC quantifies the proportion of total variance in each worry sub-domain attributable to between-site differences (null random-intercept mixed model); only reported for the five worry sub-domains because they are the primary exposures under site-level variance interpretation. ICC values above 0.1 indicate non-trivial between-site clustering; values above 0.3 indicate strong clustering."
  )
)

# S10 \u2014 Mediation Rubin-pooled primary (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- list(
  number = "Table S10",
  title  = "Table S10. Mediation \u2014 Rubin-pooled bootstrap-after-imputation (Schomaker\u2013Heumann 2018) across m = 30 imputations (primary mediation result).",
  header = names(mediation_rubin), data = mediation_rubin,
  footnotes = c(
    "Indirect and direct effects are pooled using Rubin's rules across imputations; within each imputation, 500 non-parametric bootstraps generate the sampling distribution.",
    "Cross-sectional mediation is a decomposition of observed covariation under a hypothesised direction; it is not a causal estimate."
  )
)

# S11 \u2014 SEM fit indices (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- list(
  number = "Table S11",
  title  = "Table S11. Structural equation models \u2014 fit indices for two specifications (WLSMV).",
  header = names(sem_fit_fmt), data = sem_fit_fmt,
  footnotes = c(
    "Both specifications produced global fit indices at or above conventional thresholds but yielded negative residual variance for at least one indicator, indicating an improper solution; the fit indices therefore cannot be interpreted in the usual way.",
    "The multilevel regression is the primary analytic framework; SEMs are reported as a directional convergence check only (Supplementary Note S2)."
  )
)

# S12 \u2014 Exploratory moderation (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS25_Individual_Moderators.csv", "Table S12",
  "Table S12. Exploratory moderation \u2014 individual-level moderators (gender \u00D7 worry, age \u00D7 worry). Panels A\u2013D of Table S12 (community support \u00D7 worry, stigma contextual, stigma \u00D7 HCW, worry \u00D7 location) are reported in Analysis/tables/TableS5/TableS6/TableS9/TableS10 for brevity.",
  footnotes = c(
    "Exploratory tests; no interactions survived family-wise adjustment.",
    "Full five-panel moderation set is available in the analytic CSVs and was summarised descriptively in \u00A73.7."
  )
)

# S13 \u2014 Binary DASS caseness (Methods \u00A72.3)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS26_Binary_DASS_Multilevel.csv", "Table S13",
  "Table S13. Binary DASS-21 caseness \u2014 multilevel logistic regression (glmer with site random intercept).",
  row_rename_col = "term", row_rename_map = var_label_long,
  footnotes = "Directionally consistent with the continuous-outcome primary model; reported as a sensitivity check (\u00A73.7).")

# S14 \u2014 Attenuation-corrected (Methods \u00A72.3 post-hoc range)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS21_Attenuation_Corrected.csv", "Table S14",
  "Table S14. Attenuation-corrected worry coefficients (\u03B2_observed / \u221Areliability) for the 15 pre-specified worry \u00D7 outcome associations.",
  footnotes = "Correction uses Cronbach's \u03B1 from Table S1 as the reliability estimate; results are reported for descriptive comparison only.")

# S15 \u2014 Leave-one-site (Methods \u00A72.3 post-hoc range)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS24_LeaveOneSite_Summary.csv", "Table S15",
  "Table S15. Site-level leave-one-out sensitivity \u2014 maximum |\u0394\u03B2| across the 13-site loop.",
  footnotes = "Worst-case shift in each worry \u00D7 outcome coefficient when each of the 13 sites is successively excluded and the primary multilevel model re-fit.")

# S16 \u2014 Harman's single-factor (Methods \u00A72.3 post-hoc range)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS22_Harman.csv", "Table S16",
  "Table S16. Harman's single-factor common-method variance diagnostic.",
  footnotes = "First-factor variance < 50% is conventionally interpreted as evidence against dominant common-method bias; this is a weak diagnostic and is reported as one of several sensitivity checks.")

# S17 \u2014 Age non-linearity (Methods \u00A72.3 post-hoc range)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS19_Age_Spline.csv", "Table S17",
  "Table S17. Age non-linearity \u2014 natural cubic spline (df = 4) vs linear specification, likelihood-ratio test.",
  footnotes = "p-values support the linear specification for all three DASS-21 outcomes; age is retained as a linear predictor in the primary model.")

# S18 \u2014 14-site protocol-fidelity (Methods \u00A72.3 post-hoc range)
tables[[length(tables) + 1L]] <- clean_supp_simple(
  "TableS16_13sites_vs_14sites.csv", "Table S18",
  "Table S18. Protocol-fidelity sensitivity \u2014 coefficient stability when 38 off-protocol Vietnamese respondents are re-included (14-site sample).",
  footnotes = "Max |\u0394\u03B2| = 0.008 across the 15 worry \u00D7 outcome coefficients; all 15 direction-preserved. Supports the 13-site protocol-specified sample as the primary analytic choice.")

# S19 \u2014 Correlations (Results \u00A73.3 first new Results-introduced table; was main Table 3)
tables[[length(tables) + 1L]] <- clean_table3()

# S20 \u2014 Mediation CC bootstrap comparator (Results \u00A73.5; was main Table 5)
tables[[length(tables) + 1L]] <- clean_table5()

# ── Write xlsx (one sheet per table) ───────────────────────────────────────
wb <- createWorkbook()
for (tbl in tables) {
  sh <- tbl$number
  addWorksheet(wb, sh)
  writeData(wb, sh, tbl$title, startRow = 1, startCol = 1)
  writeData(wb, sh, as.data.frame(matrix(tbl$header, nrow = 1)),
            startRow = 2, startCol = 1, colNames = FALSE)
  writeData(wb, sh, tbl$data, startRow = 3, startCol = 1, colNames = FALSE)
  fn_row <- 3 + nrow(tbl$data) + 1
  for (i in seq_along(tbl$footnotes)) {
    writeData(wb, sh, tbl$footnotes[i],
              startRow = fn_row + i - 1, startCol = 1)
  }
  addStyle(wb, sh, createStyle(textDecoration = "bold"),
           rows = 1:2, cols = 1:length(tbl$header), gridExpand = TRUE)
  setColWidths(wb, sh, cols = 1:length(tbl$header),
               widths = c(45, rep(16, length(tbl$header) - 1)))
}
saveWorkbook(wb, xlsx_out, overwrite = TRUE)
cat("Wrote:", xlsx_out, "\n")

# ── Write docx (all tables in Times New Roman) ─────────────────────────────
doc <- read_docx()
set_flextable_defaults(font.family = "Times New Roman",
                       font.size = 10, padding = 3,
                       theme_fun = theme_booktabs)
for (i in seq_along(tables)) {
  tbl <- tables[[i]]
  df <- tbl$data
  names(df) <- tbl$header

  # Journal-submission three-line (booktabs) style:
  #   - Heavy top rule (1.25pt) above header
  #   - Thin mid rule (0.5pt) between header and body
  #   - Heavy bottom rule (1.25pt) under last body row
  #   - No verticals, no internal horizontals
  #   - First column left-aligned (row labels); remaining columns right-aligned (numeric)
  #   - Header centered on data columns; left on first column
  n_cols       <- ncol(df)
  numeric_cols <- if (n_cols > 1L) 2L:n_cols else integer(0)

  ft <- flextable(df) |>
        border_remove() |>
        font(fontname = "Times New Roman", part = "all") |>
        fontsize(size = 10, part = "all") |>
        bold(part = "header") |>
        line_spacing(space = 1.15, part = "all") |>
        padding(padding.top = 4, padding.bottom = 4,
                padding.left = 5, padding.right = 5, part = "all") |>
        align(j = 1, align = "left",  part = "all")

  if (length(numeric_cols) > 0L) {
    ft <- ft |>
          align(j = numeric_cols, align = "right",  part = "body") |>
          align(j = numeric_cols, align = "center", part = "header")
  }

  ft <- ft |>
        valign(valign = "center", part = "all") |>
        autofit() |>
        width(j = 1, width = 2.4) |>
        # Explicit three-line rules (applied last so autofit does not drop them)
        hline_top(   border = fp_border(width = 1.25, color = "black"), part = "header") |>
        hline_bottom(border = fp_border(width = 0.5,  color = "black"), part = "header") |>
        hline_bottom(border = fp_border(width = 1.25, color = "black"), part = "body")

  # Title
  doc <- body_add_fpar(doc,
           fpar(ftext(tbl$title,
                      prop = fp_text(font.family = "Times New Roman",
                                     font.size = 11, bold = TRUE))))
  doc <- body_add_par(doc, " ", style = "Normal")
  # Table
  doc <- body_add_flextable(doc, ft)
  doc <- body_add_par(doc, " ", style = "Normal")
  # Footnotes
  for (fn in tbl$footnotes) {
    doc <- body_add_fpar(doc,
            fpar(ftext(fn,
                       prop = fp_text(font.family = "Times New Roman",
                                      font.size = 9, italic = TRUE))))
  }
  if (i < length(tables)) doc <- body_add_break(doc)
}
print(doc, target = docx_out)
cat("Wrote:", docx_out, "\n")

cat("\n\u2713 ", length(tables), " tables formatted for both xlsx and docx.\n", sep = "")
