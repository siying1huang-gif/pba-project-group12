# Rethinking College Earnings Rankings

How sensitive are college earnings rankings to socioeconomic composition and adjustment choices?

**Programming for Business Analytics (ISS4066)**  
National Tsing Hua University | Fall 2026 | Group 12

## Team Members

| Name | Student ID |
|---|---|
| Si-Ying Huang | 112096013 |
| Najma Previa Jati | 111006226 |
| Nina Griačová | X1150080 |
| Beytullah Burak Yilmaz | X1150056 |

## Project Overview

University earnings rankings do not necessarily reflect educational
quality. Earnings also depend on what students study, their backgrounds,
and institutional characteristics.

Using U.S. College Scorecard data from 1,660 colleges, this project
examines how earnings rankings change after accounting for college
sector and degree composition, and whether these changes differ
across socioeconomic groups.

## Key Findings (TL;DR)

- **40.18%** of colleges move by at least 10 percentile points after adjustment.
- The low-high Pell ranking gap barely narrows, from **46.11 to 43.70 points**.
- Middle-Pell colleges typically move **3.04 points farther** than low-Pell colleges.
- Including SAT scores changes the ranking gap from **37.59 to -4.61 points** among the same 988 colleges.
- Unequal SAT reporting across Pell groups limits the generalizability of SAT-adjusted results.
- Expanding from six to eight degree fields increases explained earnings variation from **12.36% to 28.07%**.

**Takeaway:** College earnings rankings are sensitive to the factors
included in the ranking method. Higher rankings do not necessarily
indicate better education.

## Final Deliverables

- [Final Research Report (PDF)](PBA_Milestone5_Group12/PBA_Final-Report_Group12.pdf)
- [Research Poster (PDF)](PBA_Milestone5_Group12/PBA_Final%20Poster_Group12.pdf)
- [Report Source (Quarto)](PBA_Milestone5_Group12/PBA_Final%20Report_Group12.qmd)
- [Complete Analysis and Supporting Files](PBA_Milestone5_Group12/)

## Data and Methods

- **Data:** [U.S. College Scorecard](https://collegescorecard.ed.gov/data/), June 2026.
- **Sample:** 1,660 colleges, including 988 with SAT data.
- **Methods:** OLS regression, residual-based rankings, subgroup comparisons,
  bootstrap confidence intervals (5,000 resamples), and sensitivity analyses.
- **Tools:** R, RStudio, Quarto, and LaTeX.

## Repository Structure

All final project materials are available in `PBA_Milestone5_Group12/`.

| File or Directory | Purpose |
|---|---|
| `data/` | Analysis datasets |
| `figures/` | Visualizations |
| `output/` | Statistical outputs |
| `verification/` | Supporting verification |
| `prepare_data.R` | Data preparation |
| `final_analysis.R` | Main analysis |
| `sensitivity_analysis.R` | Robustness checks |

The repository includes the scripts, data, outputs, and report source
needed to reproduce the analysis.

## Interpretation

This study is descriptive, not causal. Adjusted rankings provide
additional context for students, universities, ranking publishers,
and policymakers, rather than definitive measures of educational quality.
