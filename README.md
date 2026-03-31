# Currency Risk Management for a USD-Exposed Equity Portfolio

This repository contains a cleaned portfolio version of a university group project on currency risk in a USD-exposed equity portfolio. The analysis compares unhedged and hedged portfolio constructions, studies risk transmission, and estimates tail risk using Value at Risk (VaR) and Expected Shortfall (ES).

## Repository structure

- `data/raw/`: CSV price data used in the analysis
- `scripts/`: R scripts for portfolio construction, hedge testing, and risk analysis
- `report/`: submitted project report

## Main files

- `scripts/unhedged_portfolio_analysis.Rmd`: end-to-end exploratory analysis and portfolio construction
- `scripts/build_hedged_portfolio.R`: hedged portfolio return construction
- `scripts/analyze_portfolio_var_es.R`: portfolio value, loss process, and EVT-based risk estimates
- `scripts/test_candidate_hedge_correlations.R`: correlation checks for candidate hedge assets
- `scripts/compare_hedged_unhedged_losses.R`: empirical and GPD-based hedged vs unhedged loss comparison
- `scripts/explore_us_equity_returns.R`: exploratory return analysis for selected USD equities
- `scripts/explore_healthcare_equities.R`: exploratory plots for a healthcare subset of the portfolio
- `scripts/supplementary_var_es_snippets.R`: supporting VaR/ES calculations from the original workflow

## How to run

From the repository root:

```bash
Rscript scripts/build_hedged_portfolio.R
Rscript scripts/analyze_portfolio_var_es.R
Rscript scripts/test_candidate_hedge_correlations.R
Rscript scripts/compare_hedged_unhedged_losses.R
```

To render the notebook-style analysis:

```r
rmarkdown::render("scripts/unhedged_portfolio_analysis.Rmd")
```

## Packages used

The analysis uses R packages including `tidyverse`, `xts`, `QRM`, `qrmtools`, `ismev`, `evir`, `copula`, `corrplot`, and `factoextra`.

## Attribution

This project originated as a group university assignment with Hannah Ernst, Yagmur Ozturk, and Pablo Calvo. This repository is a cleaned portfolio adaptation prepared for public presentation, with the original submitted report included in `report/`.
