# Disaggregating crisis-related worry — analysis code

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.21544227.svg)](https://doi.org/10.5281/zenodo.21544227)

Analysis code and aggregate outputs for:

> **Disaggregating crisis-related worry reveals differential associations with
> depression, anxiety, and stress across Indonesia, Nepal, and Vietnam.**
> (Submitted to *npj Mental Health Research*.)

Secondary analysis of the SPEAR household survey (n = 1,462 across 13 community
sites in Indonesia, Nepal, and Vietnam; data collected February–June 2021).

## What is in this repository

```
Analysis/
├── R/                 # Numbered R pipeline (00_master.R is the entry point)
└── tables/            # Aggregate result tables (CSV) — no individual-level data
SESSION_INFO.txt       # R version and key package versions
LICENSE-code.txt       # MIT (code)
LICENSE-content.txt    # CC-BY-4.0 (text/figures)
```

Key analysis scripts include the primary 13-site multilevel models
(`17_primary_13sites.R`), measurement-invariance testing
(`15_measurement_invariance.R`, `15b_partial_invariance.R`) with an
ordinal-categorical robustness check (`15c_ordinal_invariance_WLSMV.R`), the
formal cross-outcome contrast analysis (`29_specificity_contrasts_final.R`),
mediation (`04b_…`), sensitivity/diagnostics (`21_…`), and table formatting
(`26_…`). Tables span Table 1–3 and Supplementary Tables S1–S23.

## Data availability

Individual-level SPEAR survey data are **not** included in this repository (see
`.gitignore`) and are available from the parent study under its data-governance
arrangements. Only aggregate result tables are shared here. Scripts expect the
raw data locally; adjust the `base_dir` path at the top of each script to your
own setup.

## Reproducibility

Place the raw data, then run `Analysis/R/00_master.R`. R 4.4.3 was used; key
packages (lavaan, lme4/lmerTest, mice/mitml, dplyr, officer/flextable) and their
versions are listed in `SESSION_INFO.txt`.

## Citation

If you use this code, please cite the paper (full details on publication):

> Hong C, … Lewycka S. Disaggregating crisis-related worry reveals differential
> associations with depression, anxiety, and stress across Indonesia, Nepal, and
> Vietnam. *npj Mental Health Research* (submitted).

## Contact

Chaokun Hong — chaokun.hong@ndm.ox.ac.uk
