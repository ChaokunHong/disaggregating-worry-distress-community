# =============================================================================
# 29_specificity_contrasts_final.R
# -----------------------------------------------------------------------------
# FINAL formal cross-outcome contrast analysis for the worry x outcome
# "differential association" claim. Supersedes the diagnostic scripts 27/28
# (kept as historical). POST HOC analysis: these contrasts were added after
# seeing the pre-specified outcome-specific models; they are NOT pre-specified.
#
# Model structure (finalised 2026-07-24):
#   * Stacks the three z-standardised DASS outcomes long; one row per
#     person x outcome. Fixed effects = the primary M3 right-hand side fully
#     interacted with `outcome`, so the three per-outcome M3 models are fit
#     jointly. The worry:outcome interaction terms ARE the cross-outcome
#     contrasts.
#   * Random effects: (1|pid) for the within-person correlation across the
#     three outcomes (residual r ~ 0.71-0.77), PLUS three OUTCOME-SPECIFIC,
#     mutually-INDEPENDENT site variances built from manual dummy indicators
#     (re_dep/re_anx/re_str). NB: `(0 + outcome || site)` does NOT decorrelate
#     a factor in lme4 1.1-37 (verified: it still estimates site-level
#     correlations ~0.17/0.77/0.58) -- the manual-dummy form is required to get
#     three genuinely independent site variances. This matches the primary
#     per-outcome models, whose site SDs differ sharply (dep 0.24, anx 0.07,
#     stress 0.27).
#
# Inferential hierarchy (NB: the whole analysis is POST HOC -- added after
# seeing the pre-specified outcome-specific models -- so no part of it is
# "confirmatory". "Primary" below means primary WITHIN this post hoc analysis):
#   PRIMARY (formal post hoc) : 10-df omnibus worry x outcome interaction, D1
#                          primary / D2 sensitivity (ML fits), RE-RUN under this
#                          model's random structure (not carried over from 27/28).
#                          A non-singular sensitivity (anx site RE dropped from
#                          all 30) is also reported because the ML reduced model
#                          is 30/30 singular under the 3-variance structure.
#   SECONDARY (post hoc) : 15 pairwise cross-outcome effect differences,
#                          BH-corrected, to interpret the omnibus.
#   SENSITIVITY          : (a) shared-site model (1|pid)+(1|site) [= script 27];
#                          (b) drop the anxiety site RE for ALL 30 imputations.
#   NOT USED             : fully unstructured site covariance (singular in most
#                          imputations, over-parameterised at k=13).
#
# Reproducibility rules:
#   * Reads the existing mi_object_13sites.rds (m=30). NO re-imputation.
#   * ALL 30 imputations are always pooled (Rubin). A boundary/singular random
#     -effects fit is a diagnostic, NEVER a reason to drop an imputation.
# =============================================================================

suppressMessages({
  library(mice); library(lme4); library(mitml); library(dplyr); library(tidyr)
})

base_dir <- "/Users/hongchaokun/Documents/PhD/COVID_19"
proj_dir <- file.path(base_dir, "v3_stress_process")
out_dir  <- file.path(proj_dir, "Analysis", "output")
tab_dir  <- file.path(proj_dir, "Analysis", "tables")

log_path <- file.path(out_dir, "specificity_contrasts_final.log")
con <- file(log_path, open = "wt"); sink(con, split = TRUE)
on.exit({ sink(); close(con) }, add = TRUE)

cat("=============================================================\n")
cat(" FINAL specificity contrasts  |  lme4", as.character(packageVersion("lme4")),
    " mitml", as.character(packageVersion("mitml")), "\n")
cat("=============================================================\n\n")

mi <- readRDS(file.path(out_dir, "mi_object_13sites.rds"))
M  <- mi$m
covs  <- c("country","age","female","ethnicity_minority","education","employment",
           "comorbidity","gen_health","perceived_risk","risk_self","health_trust",
           "livelihood_disruption")
worry <- c("worry_health_fear","worry_economic","worry_basic_needs",
           "worry_social","worry_safety_stigma")
outcomes <- c("depression","anxiety","stress")   # depression = reference

make_long <- function(d) {
  d$pid <- factor(seq_len(nrow(d)))
  L <- d %>%
    select(pid, site, all_of(covs), all_of(worry),
           z_depression, z_anxiety, z_stress) %>%
    pivot_longer(c(z_depression, z_anxiety, z_stress),
                 names_to = "outcome", values_to = "y") %>%
    mutate(outcome = factor(sub("^z_", "", outcome), levels = outcomes),
           site = factor(site),
           re_dep = as.numeric(outcome == "depression"),
           re_anx = as.numeric(outcome == "anxiety"),
           re_str = as.numeric(outcome == "stress"))
  L
}

rhs_int <- paste0("outcome * (", paste(c(covs, worry), collapse = " + "), ")")
re_indep  <- "(1|pid) + (0+re_dep|site) + (0+re_anx|site) + (0+re_str|site)"
re_shared <- "(1|pid) + (1|site)"
re_noanx  <- "(1|pid) + (0+re_dep|site) + (0+re_str|site)"   # anxiety site RE dropped

f_full  <- as.formula(paste("y ~", rhs_int, "+", re_indep))
# reduced = worry NOT interacted with outcome (worry effects held equal across outcomes)
rhs_red <- paste0("outcome * (", paste(covs, collapse = " + "), ") + ",
                  paste(worry, collapse = " + "))
f_reduc <- as.formula(paste("y ~", rhs_red, "+", re_indep))

ctrl <- lmerControl(optimizer = "bobyqa", calc.derivs = FALSE,
                    check.conv.singular = .makeCC("ignore", tol = 1e-4))

# ---- fit helper -------------------------------------------------------------
fit_all <- function(form, reml, label) {
  cat("\n--- Fitting", label, "(REML =", reml, ") over", M, "imputations ---\n")
  fits <- vector("list", M)
  diag <- data.frame(imp = seq_len(M), singular = NA, conv = NA,
                     sd_dep = NA, sd_anx = NA, sd_str = NA)
  for (i in seq_len(M)) {
    d <- complete(mi, i)
    m <- lmer(form, data = make_long(d), REML = reml, control = ctrl)
    fits[[i]] <- m
    diag$singular[i] <- isSingular(m, tol = 1e-4)
    msg <- m@optinfo$conv$lme4$messages
    diag$conv[i] <- if (is.null(msg)) "ok" else paste(msg, collapse = "; ")
    vc <- as.data.frame(VarCorr(m))
    # match on var1 (re_dep/re_anx/re_str); lme4 labels the three site blocks
    # site / site.1 / site.2, so do NOT filter on grp == "site"
    gg <- function(nm) { v <- vc$sdcor[!is.na(vc$var1) & vc$var1 == nm]; if (length(v)) v[1] else NA }
    diag$sd_dep[i] <- gg("re_dep"); diag$sd_anx[i] <- gg("re_anx"); diag$sd_str[i] <- gg("re_str")
  }
  cat("  singular fits:", sum(diag$singular), "/", M, "\n")
  print(round(colMeans(diag[, c("sd_dep","sd_anx","sd_str")], na.rm = TRUE), 4))
  list(fits = fits, diag = diag)
}

# ---- (1) PRIMARY model, REML, for contrasts ---------------------------------
prim <- fit_all(f_full, reml = TRUE, "PRIMARY independent-site model")
cat("\nPer-imputation site SD (independent-variance model):\n")
print(round(prim$diag[, c("imp","singular","sd_dep","sd_anx","sd_str")], 3), row.names = FALSE)

# ---- (2) OMNIBUS worry x outcome interaction (ML: full vs reduced) -----------
cat("\n\n===================  OMNIBUS worry x outcome (10 df)  ===================\n")
full_ml <- fit_all(f_full,  reml = FALSE, "omnibus FULL (ML)")
red_ml  <- fit_all(f_reduc, reml = FALSE, "omnibus REDUCED (ML)")
om_D1 <- testModels(full_ml$fits, red_ml$fits, method = "D1")
om_D2 <- testModels(full_ml$fits, red_ml$fits, method = "D2")
cat("\n--- D1 (primary) ---\n"); print(om_D1)
cat("\n--- D2 (sensitivity) ---\n"); print(om_D2)
cat("\nOMNIBUS singular fits (ML):  FULL", sum(full_ml$diag$singular), "/", M,
    "   REDUCED", sum(red_ml$diag$singular), "/", M, "\n")

# Non-singular omnibus SENSITIVITY. The ML reduced model is 30/30 singular
# under the 3-variance structure because the small anxiety site variance
# (~0.05) collapses to 0 under ML. Refit BOTH full and reduced with the
# anxiety site RE dropped from ALL 30 imputations, so neither model is
# singular, and re-test. If D1/D2 are unchanged, the interaction is not an
# artefact of that boundary.
f_full_ns  <- as.formula(paste("y ~", rhs_int, "+", re_noanx))
f_reduc_ns <- as.formula(paste("y ~", rhs_red, "+", re_noanx))
full_ns <- fit_all(f_full_ns,  reml = FALSE, "omnibus FULL non-singular (ML, no anx site RE)")
red_ns  <- fit_all(f_reduc_ns, reml = FALSE, "omnibus REDUCED non-singular (ML, no anx site RE)")
om_D1_ns <- testModels(full_ns$fits, red_ns$fits, method = "D1")
om_D2_ns <- testModels(full_ns$fits, red_ns$fits, method = "D2")
cat("\n--- Non-singular omnibus sensitivity (anx site RE dropped, all 30) ---\n")
cat("FULL singular", sum(full_ns$diag$singular), "/", M,
    "  REDUCED singular", sum(red_ns$diag$singular), "/", M, "\n")
cat("D1:\n"); print(om_D1_ns); cat("D2:\n"); print(om_D2_ns)

# ---- (3) 15 pairwise contrasts via Rubin pooling of L%*%beta ----------------
# Build contrast matrix from the coefficient names of the primary fits.
cn <- names(fixef(prim$fits[[1]]))
zero <- setNames(numeric(length(cn)), cn)
mk <- function(pos, neg = NULL) { v <- zero; v[pos] <- 1; if (!is.null(neg)) v[neg] <- v[neg] - 1; v }

contrasts_def <- list()
for (w in worry) {
  a <- paste0("outcomeanxiety:", w); s <- paste0("outcomestress:", w)
  contrasts_def[[paste0(w, "|anx-dep")]] <- mk(a)          # anxiety - depression
  contrasts_def[[paste0(w, "|str-dep")]] <- mk(s)          # stress  - depression
  contrasts_def[[paste0(w, "|anx-str")]] <- mk(a, s)       # anxiety - stress
}
Lmat <- do.call(rbind, contrasts_def)          # 15 x p

rubin_contrasts <- function(fits) {
  est <- matrix(NA, nrow(Lmat), M); vr <- matrix(NA, nrow(Lmat), M)
  for (i in seq_len(M)) {
    b <- fixef(fits[[i]]); V <- as.matrix(vcov(fits[[i]]))
    b <- b[colnames(Lmat)]; V <- V[colnames(Lmat), colnames(Lmat)]
    est[, i] <- Lmat %*% b
    vr[, i]  <- diag(Lmat %*% V %*% t(Lmat))
  }
  Qbar <- rowMeans(est); Ubar <- rowMeans(vr); B <- apply(est, 1, var)
  Tot <- Ubar + (1 + 1/M) * B
  df  <- (M - 1) * (1 + Ubar / ((1 + 1/M) * B))^2
  tval <- Qbar / sqrt(Tot); p <- 2 * pt(-abs(tval), df)
  data.frame(contrast = rownames(Lmat), est = Qbar, se = sqrt(Tot),
             ci_low = Qbar - qt(.975, df) * sqrt(Tot),
             ci_high = Qbar + qt(.975, df) * sqrt(Tot),
             df = df, p_raw = p, row.names = NULL)
}

main <- rubin_contrasts(prim$fits)
main$p_bh <- p.adjust(main$p_raw, method = "BH")

# ---- (4) SENSITIVITY: shared-site model + drop-anxiety-site model ------------
sens_shared <- fit_all(as.formula(paste("y ~", rhs_int, "+", re_shared)),
                       reml = TRUE, "SENSITIVITY shared-site (script-27 structure)")
# shared model has same fixed-effect coefficient names -> reuse contrast matrix
s_share <- rubin_contrasts(sens_shared$fits); s_share$p_bh <- p.adjust(s_share$p_raw, "BH")

sens_noanx <- fit_all(as.formula(paste("y ~", rhs_int, "+", re_noanx)),
                      reml = TRUE, "SENSITIVITY drop anxiety site RE (all 30)")
s_noanx <- rubin_contrasts(sens_noanx$fits); s_noanx$p_bh <- p.adjust(s_noanx$p_raw, "BH")

# ---- (5) assemble final table with FULL consistency flags -------------------
# `robust` (the decision column) = BH-significant in ALL THREE models AND the
# effect difference has the SAME SIGN in all three. Direction is checked
# explicitly, not just significance.
sigf <- function(p) p < .05
same_sign <- sign(main$est) == sign(s_share$est) & sign(main$est) == sign(s_noanx$est)
sig_all   <- sigf(main$p_bh) & sigf(s_share$p_bh) & sigf(s_noanx$p_bh)
final <- main %>%
  transmute(worry_domain = sub("\\|.*", "", contrast),
            contrast = sub(".*\\|", "", contrast),
            est_diff = round(est, 4), ci_low = round(ci_low, 4), ci_high = round(ci_high, 4),
            p_raw = signif(p_raw, 3), p_bh = signif(p_bh, 3),
            est_diff_shared = round(s_share$est, 4), p_bh_shared_sens = signif(s_share$p_bh, 3),
            est_diff_noanx  = round(s_noanx$est, 4), p_bh_noanx_sens  = signif(s_noanx$p_bh, 3),
            sig_consistent = ifelse(sigf(main$p_bh) == sigf(s_share$p_bh) &
                                    sigf(main$p_bh) == sigf(s_noanx$p_bh), "YES", "NO"),
            direction_consistent = ifelse(same_sign, "YES", "NO"),
            robust = ifelse(sig_all & same_sign, "YES", "NO"))

cat("\n\n=====================  FINAL 15 CONTRASTS  =====================\n")
print(final, row.names = FALSE)

out_csv <- file.path(tab_dir, "TableS_Specificity_Contrasts_FINAL.csv")
write.csv(final, out_csv, row.names = FALSE)
cat("\nWrote:", out_csv, "\n")

# ---- robust-result summary + interpretation (for the manuscript) ------------
cat("\n\n---- ROBUST contrasts (BH-sig in all 3 models AND same sign) ----\n")
rob <- final[final$robust == "YES", c("worry_domain","contrast","est_diff")]
print(rob, row.names = FALSE)
cat("\n---- INTERPRETATION (post hoc, descriptive; wording for manuscript) ----\n")
cat("Health fears and safety/stigma showed two clear outcome-differentiated\n",
    "profiles. Basic-needs worry was more strongly associated with depression\n",
    "than anxiety, and social disruption more strongly with stress than anxiety.\n",
    "Formal contrasts provided no robust evidence that economic-worry slopes\n",
    "differed across outcomes (absence of evidence for a difference -- NOT\n",
    "evidence that its slopes are equal or that the domain is 'broad').\n", sep = "")

# ---- diagnostics summary ----------------------------------------------------
cat("\n---- Boundary/singular diagnostics (NO imputation dropped) ----\n")
cat("PRIMARY independent-site (REML): singular", sum(prim$diag$singular), "/", M, "\n")
cat("  mean site SD  dep/anx/str:",
    paste(round(colMeans(prim$diag[, c("sd_dep","sd_anx","sd_str")], na.rm = TRUE), 3), collapse = " / "), "\n")
cat("omnibus FULL (ML)      : singular", sum(full_ml$diag$singular), "/", M, "\n")
cat("omnibus REDUCED (ML)   : singular", sum(red_ml$diag$singular), "/", M,
    "  <- anxiety site variance collapses under ML; see non-singular sensitivity\n")
cat("omnibus non-singular   : FULL", sum(full_ns$diag$singular), "/", M,
    " REDUCED", sum(red_ns$diag$singular), "/", M, "\n")
cat("shared-site sensitivity  : singular", sum(sens_shared$diag$singular), "/", M, "\n")
cat("drop-anx-site sensitivity: singular", sum(sens_noanx$diag$singular), "/", M, "\n")

saveRDS(list(main = main, shared = s_share, noanx = s_noanx, final = final,
             omnibus_D1 = om_D1, omnibus_D2 = om_D2,
             omnibus_D1_nonsingular = om_D1_ns, omnibus_D2_nonsingular = om_D2_ns,
             omnibus_singular = c(full = sum(full_ml$diag$singular),
                                  reduced = sum(red_ml$diag$singular),
                                  full_ns = sum(full_ns$diag$singular),
                                  reduced_ns = sum(red_ns$diag$singular)),
             diag_primary = prim$diag),
        file.path(out_dir, "specificity_contrasts_final.rds"))
cat("\nDone.\n")
