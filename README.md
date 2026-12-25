# Post-Distribution Monitoring Analysis Toolkit, Synthetic Demo

This repository contains R scripts for three routine tasks in cash programme post-distribution monitoring (PDM): drawing the sample, analysing a round, and comparing two rounds. All beneficiaries, sites and responses are fictional.

## Scripts

`01-sampling.R` builds a fictional beneficiary frame and shows two ways of setting the sample. One is the classical sample size for a proportion, with a finite population correction, a design effect and an allowance for non-response. The other is a fixed coverage share, such as 95% of paid households. The sample is allocated to zones in proportion to their size, rounded so that the zone totals add up exactly, and households are drawn at random within each zone. The script writes an allocation table and a selection log with a draw order, so that replacements are taken in a set sequence.

`02-round-analysis.R` derives the indicators for one round (full amount received, fees paid, cash use, food consumption, coping, safety, feedback, respect, satisfaction and needs met). It reports each one with an exact 95% confidence interval, overall, by site and by respondent sex. Adjusted prevalence ratios come from a modified Poisson model with a robust variance, written in base R. A short data quality table lists duplicates and out-of-range values.

`03-compare-rounds.R` compares two rounds indicator by indicator, giving the change in percentage points with a 95% confidence interval and a two-proportion test, and draws a comparison chart.

`run-all.R` runs the three steps in order. Shared functions sit in `R/`.

## How to run

Base R only (R 4.1 or later). From this folder:

```
Rscript run-all.R
```

Synthetic inputs are written to `data/` and results to `outputs/`. A fixed random seed makes every run identical.

## Notes for real use

The two rounds in this demo are independent samples, which is why a two-proportion test fits. A panel design that revisits the same households needs a paired method instead. Survey weights are not applied, because the demo sample is self-weighting within strata.

## Licence and citation

Released under the MIT License. Citation details are in `CITATION.cff`.
