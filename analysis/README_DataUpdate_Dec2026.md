# Data update, December 2026

Prepared by Adena Schachner.

In December 2026, `expt1_red_raw.csv`, `expt1_blue_raw.csv` and `expt2_raw.csv` on this OSF page were replaced with versions that remove identifying information. The previously posted versions identified participants by their research-participation (SONA) pool IDs. We found this while re-checking the data posted on this OSF page, using an AI-assisted reproducibility check (Claude Opus 5.5) followed by our own review. The previously posted versions were deleted.

## What changed

- The `subjID` column now holds anonymous IDs: `E1-001` to `E1-228` for Experiment 1 (both payoff files together) and `E2-001` to `E2-291` for Experiment 2. Each participant keeps one ID throughout, and the IDs were assigned in random order. No record linking the old and new IDs was kept.
- Nothing else changed. All other columns and values, the rows and their order, and the file names are identical to the previously posted files.

Every result in the paper, and every value in `DesigningLies_corrections_check.Rmd`, is computed the same way from the updated files. Because mixed-effects models order participants by ID, a few model values can differ in the fourth decimal place. For example, the corrected z for the blue-payoff slope is 10.5037 instead of 10.5040; no reported value changes.
