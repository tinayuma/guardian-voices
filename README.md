# Women as quoted sources in *The Guardian*

[Read the study](https://tinayuma.github.io/guardian-voices/) · [Open the PDF report](https://tinayuma.github.io/guardian-voices/Guardian_Report.pdf) · [Download the R project](https://tinayuma.github.io/guardian-voices/Guardian_R.zip)

How often did Politics and Science articles directly quote at least one woman or girl? We analysed 100 reports published between 1 June and 30 November 2026. We could classify 61 articles with confidence.

| Section | Yes | No | Indeterminate | Yes among classified articles | 95% Wilson interval |
| --- | ---: | ---: | ---: | ---: | ---: |
| Politics | 22 | 9 | 19 | 22/31 (71.0%) | 53.4% to 83.9% |
| Science | 17 | 13 | 20 | 17/30 (56.7%) | 39.2% to 72.6% |

The observed gap was **+14.3 percentage points** for Politics minus Science. Its 95% Newcombe interval ranged from −9.4 to +36.0 points. Pearson’s χ²(1, N = 61) = 1.352, p = .245, with Cramér’s V = .149. The data do not establish a difference between the sections.

## Reproduce the results

Extract the ZIP, open `Guardian.Rproj` in RStudio and run `analysis.R` with **Source**. Run `check.R` the same way to verify the results. Alternatively, run these commands from the folder containing the scripts and `guardian.csv`.

```sh
Rscript --vanilla analysis.R
Rscript --vanilla check.R
```

The scripts use standard R packages and run offline. We tested them with R 4.6.2. The ZIP includes the generated tables and figures. Running the analysis replaces these outputs. The checks use a temporary copy, verify the published statistics and test how the script handles invalid rows.

| File | Contents |
| --- | --- |
| [guardian.csv](guardian.csv) | One row per article, with publication date, article link, section, four source counts, total, outcome and pseudonymous coder label |
| [analysis.R](analysis.R) and [check.R](check.R) | Analysis, plotting and independent checks against expected values |
| `results/summary.txt` and `results/sessionInfo.txt` | Written results and R environment |
| `results/article_rates.csv`, `contingency.csv`, `tests.csv` | Section estimates, observed and expected counts, test statistics and intervals |
| `results/sensitivity.csv` and `sources.csv` | Scenarios for indeterminate outcomes and separate source counts |
| `results/articles.csv`, `audit.csv`, `coders.csv`, `coder_sections.csv` | Validated rows, consistency checks and coder coverage |
| `figures/` | Section rates and full-sample outcomes as vector PDFs and 300 dpi PNGs |

## Sample and coding

The input comes from the group’s 26 December 2026 export. The sampling workbook lists 662 eligible Politics reports and 157 Science reports. A two-stage draw retained 200 and 150 articles respectively before selecting 50 per section. The scripts start from these 100 coded articles. The dates follow the workbook’s six-month window in London time, extending the preliminary October–November plan.

We counted each person once per article. The same person could appear in several articles. The script checks `total_sources` and derives `female_quote` from the four counts.

- **1** means at least one confirmed woman or girl was directly quoted, even if another speaker’s gender was unclear.
- **0** means no confirmed female source and no unknown source. This includes one article with no directly quoted individual.
- **NA** means there was no confirmed female source and insufficient evidence to classify at least one speaker. The script preserves this literal code.

## Interpretation

The main comparison uses the 61 articles coded 1 or 0. We used Pearson’s test without continuity correction. The smallest expected count was 10.82. A two-sided Fisher exact test gave p = .293. The 95% interval for the gap uses Newcombe’s method 10. Proportions in the CSV files run from 0 to 1. Fields ending in `_pp` use percentage points.

If the 39 indeterminate cases differed systematically between sections, the gap across all 100 articles could range from −30 to +48 points. These bounds describe hypothetical assignments. Coder coverage also differed by section, and the dataset has only one final code per article. We cannot measure inter-coder agreement from these records. The intervals assume independent articles and do not adjust for recurring stories or coder effects. Equal allocation across sections limits any inference about the newspaper as a whole.

**AI assistance.** The group used AI assistance to check records assigned to coder B and to prepare analysis code, figures and text.

## Sources and methods

- Project group. *Adapted GMMP 2025 Codebook*, version 1.0, sections 3–6, and the June–November 2026 sampling workbook, Guide and Data worksheets.
- Wilson, E. B. (1927). [Probable inference, the law of succession, and statistical inference](https://doi.org/10.1080/01621459.1927.10502953). *Journal of the American Statistical Association*, 22, 209–212.
- Newcombe, R. G. (1998). [Interval estimation for the difference between independent proportions](https://pubmed.ncbi.nlm.nih.gov/9595617/). *Statistics in Medicine*, 17, 873–890.
