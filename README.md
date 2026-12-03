# Project 3: Customer segmentation, retention modeling, and a $1,000,000 marketing decision

This is my MATH 167R Project 3. It uses the dunnhumby Complete Journey data to cut
households into segments, predict who will stop shopping, and decide where to put a
$1,000,000 marketing budget.

<p align="center">
  <a href="https://michaelhamaty.github.io/MATH-167R-Proj3-Submission/report.html">
    <img alt="Open the rendered report" src="https://img.shields.io/badge/%E2%96%B6%20Open%20the%20rendered%20report-click%20here-C4502A?style=for-the-badge">
  </a>
</p>

**Click the button above to read the report in your browser**
(https://michaelhamaty.github.io/MATH-167R-Proj3-Submission/report.html). It is one
self-contained page, and the R code behind every number and chart folds open under it.
The same file is in this repo as `report.html`, but GitHub only shows its source, so use
the button or download the file and open it locally.

## What I found

Almost everyone comes back. Of the 2,443 households, 94% shopped again in October to
December, so the whole problem is finding the few who did not. PCA found that the first
component is engagement, and k-means with k = 4 gave four groups. One of those groups
split into households that are still steady and households that are drifting away, so I
ended up with five segments. A logistic regression on just recency, frequency, and
monetary value was as good as anything I tried, including a random forest and gradient
boosting.

For the money, I hold back $100,000 to test whether any of this works. The other $900,000
goes to the segments in proportion to the margin I expect each one to lose, which comes
out close to equal per customer except for the fading at-risk segment, which gets about
three times as much. I do not claim the plan pays for itself. The data has no record of
anyone responding to marketing, so the test group is how I would find out.

I like projects where I get room to be creative, so I also kept a Curiosity section for
the questions I wanted answered. It tests whether k-means finds groups in data that has
none, whether a fancier model wins, whether targeting is proof that campaigns work, how
much of a naive plan is wasted, and what an optimizer does with the budget.

## How to reproduce it

Run these from this folder. The first command downloads the full Complete Journey
transaction file (about 27 MB) the first time, rebuilds every result into `output/`, and
takes a couple of minutes. The second builds the report.

```bash
Rscript R/run_all.R
```

```bash
quarto render report.qmd
```

The report only reads the saved results, so run the first command before the second.
Install the packages once with:

```r
install.packages(c("completejourney", "dplyr", "tidyr", "lubridate", "ggplot2", "scales",
                   "ragg", "systemfonts", "cluster", "mclust", "knitr", "rsample",
                   "yardstick", "car", "ranger", "xgboost"))
```

R 4.6.1 was used. If `quarto` is not on your path, RStudio has its own copy at
`/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto`.

## The scripts

Each script reads what the one before it saved, and `R/run_all.R` runs them in order.

| Script | What it does |
|---|---|
| `R/01_load.R` | Loads the raw Complete Journey tables and saves a clean copy of each |
| `R/02_features.R` | Builds one row per household with 12 behavior features and the return outcome |
| `R/03_pca.R` | Transforms and standardizes the features, runs PCA, and keeps 5 components |
| `R/04_kmeans.R` | Scores k = 2 to 7 against five gates and saves the chosen clusters |
| `R/05_logistic.R` | Fits five logistic regressions, picks one, and sets the cutoff by cost |
| `R/06_segments.R` | Turns the clusters and the lapse risk into five named segments |
| `R/07_budget.R` | Splits the $1,000,000, builds the action mix, and runs the sensitivity table |
| `R/08_curiosity.R` | Runs the five Curiosity questions |
| `R/settings.R` | The money assumptions, in one place |
| `R/theme.R` | The chart theme and colors every chart starts from |

## How the git repo is organized

This repo has one branch, `main`, and holds only what the project asks for. My day-to-day
work, including my planning notes and the step-by-step commit history, lived in a separate
development repo, and this one is a clean copy of the finished deliverables.

- `README.md` is this file.
- `report.html` is the rendered report, and `report.qmd` is its source with `report.css`
  for the style.
- `R/` has the analysis scripts above. They save their results in `output/` and
  `data/`, which are rebuilt by `Rscript R/run_all.R` and so are not stored here.

## One assumption to know about

The 2,443 households are a panel, and I treat them as 1% of the full customer base. That
is why the budget table talks about 244,300 customers and not 2,443. It only changes the
dollars per customer, and the split between segments does not depend on it. The setting
is `scale_factor` in `R/settings.R`.
