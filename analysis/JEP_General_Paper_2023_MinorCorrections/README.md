# Corrections check: Oey, Schachner & Vul (2023), *Designing and detecting lies by reasoning about other agents*

Oey, L. A., Schachner, A., & Vul, E. (2023). Designing and detecting lies by reasoning about other agents. *Journal of Experimental Psychology: General, 152*(2), 346–362. https://doi.org/10.1037/xge0001277

## What is here

| File | Contents |
|---|---|
| `DesigningLies_corrections.pdf` | The corrections document |
| `DesigningLies_corrections_check.Rmd` | R Markdown that recomputes every value listed in the corrections document from the shared data (one section per numbered item and one for the minor erratum, then a summary table) |
| `DesigningLies_corrections_check.html` | Rendered output of the R Markdown |
| `data/` | Not included: the check reads the three data files already on this OSF project (osf.io/x6rhs), `expt1_red_raw.csv`, `expt1_blue_raw.csv` and `expt2_raw.csv`. See “How to run”. |

The values were found with an AI-assisted reproducibility check (Claude Opus 5.5), followed by an independent re-check and Adena Schachner’s own review. The check prints only summary statistics, never participant-level values.

## How to run

Rendered with R 4.6.2 and the packages `rmarkdown`, `knitr` and `lme4` (1.1-35.1); `stats4` comes with R. Exact versions are listed at the end of the HTML. Pandoc is needed to produce the HTML (it comes with RStudio). Other recent versions should give the same values, except that values from the mixed-effects models may differ slightly in the last decimal place (for example, the published z = 9.36 for the blue-payoff slope is 9.40 with lme4 2.x, and the corrected z, given as 10.5 in the corrections document, is 10.50 with lme4 1.1-35 and 10.57 with lme4 2.x). The check's summary table marks such differences as “close (lme4 version)” rather than as mismatches. The receivers’ quadratic fits use random starting values (seed 100, as in the authors’ code), so corrected z values are given to one decimal place.

First, download `DesigningLies_corrections_check.Rmd` into a folder. Then make a subfolder called `data/` and put the three data files from this OSF project in it (`expt1_red_raw.csv`, `expt1_blue_raw.csv`, `expt2_raw.csv`).

Then, from that folder (all paths are relative):

```r
install.packages(c("rmarkdown", "knitr", "lme4"))  # if needed
rmarkdown::render("DesigningLies_corrections_check.Rmd")
```

Rendering takes about a minute and writes `DesigningLies_corrections_check.html`.

## Data files

In December 2026, the participant IDs in the three data files were replaced with anonymous IDs (see `README_DataUpdate_Dec2026.md`). Nothing else in the files changed. The check gives the same values with either version of the files; only the fourth decimal place of two z values in the minor erratum's table differs.
