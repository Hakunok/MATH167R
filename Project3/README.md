# Project 3 — Customer segmentation and retention

This project uses the full 2017 Complete Journey transaction history to build a
household dataset, identify customer segments with PCA and k-means, compare logistic
retention models, and propose a $1 million marketing allocation.

The analysis covers 2,446 households active from January through September. About
94.2% made a purchase in October through December. The frequent high-spend group
accounts for 95.0% of recorded observation-period sales. The report proposes an
80:20 allocation between loyalty and reactivation, with a randomized pilot before
rollout.

## Repository layout

| Path | Purpose |
|---|---|
| [project_3_customer_segmentation_retention.qmd](project_3_customer_segmentation_retention.qmd) | Original assignment brief |
| [analysis.R](analysis.R) | Data checks, household features, PCA, clustering, and model evaluation |
| [project3_report.qmd](project3_report.qmd) | Quarto report source, interpretation, and marketing plan |
| [project3_report.html](project3_report.html) | Self-contained report. Download and open in a browser. |
| `data/raw/transactions.rds` | Locally cached full transaction data |
| `data/derived/households.csv` | Generated household-level feature and label table |
| `results/analysis.rds` | Generated tables and plot data used by the report |

`Project3/` sits alongside the other projects inside the `MATH167R` Git repository.
The source files and HTML are suitable for version control. Raw data, intermediate
outputs, and local R packages are ignored and rebuilt by the workflow.

## Reproduce

Use R and the Quarto CLI. Install the R dependencies once:

```r
install.packages(c("completejourney", "data.table", "cluster", "knitr", "rmarkdown"))
```

From the `MATH167R` repository root, run:

```sh
Rscript Project3/analysis.R
quarto render Project3/project3_report.qmd --to html
```

The first run downloads the full [Complete Journey transaction dataset](https://bradleyboehmke.github.io/completejourney/reference/get_transactions.html)
using `completejourney::get_transactions()`. Later runs reuse the cache. The
analysis uses fixed seeds. It counts distinct baskets and constructs features from
January through September only. A separate, stratified household split holds back
20% of eligible households for final model evaluation. To refresh the report after
changing the analysis, rerun the R script before rendering the Quarto file.

If R is installed on Windows but unavailable on your terminal's PATH, invoke
`Rscript.exe` by its full path. If Quarto cannot locate R, set `QUARTO_R` to the
directory containing `Rscript.exe`.
