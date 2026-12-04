# AI Exposure, Wages & Employment in US Healthcare

**Do US healthcare jobs that are more exposed to AI pay more, or employ fewer people?**

An econometrics study of 66 US healthcare occupations covering 12.2 million jobs (about 69% of US healthcare employment), built by merging three public datasets and testing 11 regression models in R.

![AI exposure vs. average wage](figures/fig1_scatter_aioe_wage.png)

## Key findings

- **The AI wage premium is an illusion caused by education.** On its own, each point of AI exposure is linked to **+$50,400** in average annual wage. Once the typical education level of the job is added, the effect disappears (−$910, p = 0.94).
- **Education is what drives pay:** each extra year of required schooling adds about **$19,900** a year (adjusted R² = 0.585).
- **No link with employment:** AI exposure and the size of an occupation are not significantly related (r = −0.18, p = 0.149).
- **The result holds up:** residual diagnostics, a weighted least squares (WLS) model, log-wage models and a refit without influential points all lead to the same conclusion. Variance inflation factors stay around 1.5–1.6, and a power analysis shows the model could have detected an effect of about $35,000 per point, so "not significant" here means "no large effect".
- **Better predictions:** in leave-one-out cross-validation, the final model cuts the average wage prediction error by 39% (from $61.7K to $37.4K).

## Data

| Source | What it provides |
|---|---|
| BLS Occupational Employment and Wage Statistics (OEWS), May 2025 | Employment and mean annual wage for each occupation |
| Felten, Raj & Seamans, AI Occupational Exposure (AIOE) index | How exposed each occupation is to AI |
| BLS Employment Projections, Table 1.2 (2025) | Typical entry-level education |

Occupations are healthcare practitioners (SOC 29) and healthcare support workers (SOC 31). Eleven occupation codes were remapped by hand between the SOC 2010 and SOC 2018 systems; occupations that could not be matched are listed in `data/exclusions.csv` with the reason.

## Methods

Descriptive statistics by group and education level, correlation tests, simple and multiple OLS regression (with an interaction term), partial F-tests, residual diagnostics, WLS, log models, variance inflation factors, statistical power, and leave-one-out cross-validation.

## Repository structure

```
code/       cleaning.ipynb (Python: merging and cleaning) · analysis_with_power_vif.R (R: all analysis)
raw_data/   original downloads from BLS and the AIOE appendix
data/       final dataset (healthcare_ai.csv), data dictionary, excluded occupations
output/     results log and summary tables
figures/    all charts used in the report
report/     full written report (Word)
```

## How to run

1. Run `code/cleaning.ipynb` from the `code/` folder (Python with pandas and openpyxl) to rebuild `data/healthcare_ai.csv` from the raw files.
2. Run `code/analysis_with_power_vif.R` from the repository root (R with the `lmtest` package).

## Tools

R (lm, lmtest) · Python (pandas) · Excel

---
*Naya Al Shakar · BSc Mathematics, Data Science track, Saint Joseph University of Beirut (USJ) · Nov 2026*
