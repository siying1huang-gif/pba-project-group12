# Group 12 | Milestone 5

Run from `PBA_Milestone5_Group12_refinement/` on branch `milestone5-refinement`. Keep the original analysis branch intact until review.

## Reproduce

Install R packages once: `install.packages(c("dplyr","ggplot2","lmtest","sandwich","car","readr","knitr","rmarkdown"))`. Quarto and TeX are needed for PDF rendering. The compact input is `data/processed/colleges.csv`. To rebuild it from the original archived CSV: `Rscript prepare_data.R "path/to/original.csv"`. The source checksum is in `verification/source_sha256.txt`. Do not substitute a newer release.

In RStudio, from this folder:

```r
Sys.setenv(BOOT_B="5000")
source("final_analysis.R")
Sys.setenv(SENS_B="5000")
source("sensitivity_analysis.R")
```

The main analysis uses seed 2026; sensitivity uses seed 2027. Both completed locally with 5,000 draws. The reports read saved CSVs; no rerun is necessary if these outputs are intact. Render with `quarto render milestone5_report.qmd --to pdf` and `quarto render final_results.qmd --to pdf`. The former is the main paper, the latter supporting results. `output/sessionInfo.txt` records the main R environment. Independent Python checks cover point estimates, not the R bootstrap intervals.

## Submission

Review both PDFs, add confirmed author details, verify remaining bibliography and archived source metadata, and commit the QMDs, scripts, README, outputs, figures and PDFs on the refinement branch. Do not commit temporary ZIPs or caches. Confirm the required submission branch before merging.
