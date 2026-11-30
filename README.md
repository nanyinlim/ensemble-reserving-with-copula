# Multi-Line Ensemble Reserving with Copulas

This thesis brings **ensemble reserving and copula modelling** together to forecast claim payments one year ahead. The R script combines marginal predictive distributions from SLP and ADLP into a joint predictive distribution for Property, Credit, and Liability. This makes it possible to evaluate forecasts across all three lines of business and measure risk for the portfolio as a whole.

Aryananta Nanyin Liem · Undergraduate thesis in Actuarial Science · Institut Teknologi Sepuluh Nopember (ITS), 2026

## The analysis

- **Marginal forecasts.** Compare BMV, EW, SLP, and ADLP using three Lognormal component models and rolling-origin validation from CY2020 to CY2024.
- **Joint forecasts.** Fit Gaussian and Student-t copulas to the historical data, then compare them with independence on ten aligned CY2025 positions.
- **Portfolio risk.** Simulate incremental claim payments and estimate VaR, TVaR, and diversification benefits for the same ten positions.

## Data

The study uses cumulative paid loss triangles from Munich Re’s [*Paid and Reported Loss Triangles 2025*](https://www.munichre.com/en/company/investors/reports-and-presentations/results-reports.html).

## Run the script

Open the repository folder in R or RStudio and set `data` in Section 0 to point to your local input. Install the packages once, then run the [analysis script](ensemble_copula_reserving.R).

```r
install.packages(c("readxl", "ggplot2", "ADLP", "copula"))
source("ensemble_copula_reserving.R", echo = TRUE)
```

Sections 0–18 contain the main analysis. Sections 19–20 provide the numerical examples and tables used in the thesis and its appendices.

## Summary

ADLP had the lowest average negative logarithmic score across all three lines during retrospective validation. In CY2025, the best marginal strategy varied by line of business. SLP led for Property, EW for Credit, and BMV for Liability.

| Joint forecast metric | Lowest-scoring combination | Mean score |
| --- | --- | ---: |
| Joint negative logarithmic score (JNLS) | SLP with independence | 14.2119 |
| Energy Score | SLP with a Student-t copula | 95.7165 |

The two scores favoured different dependence models for this portfolio. Under JNLS, the study’s primary joint forecast metric, independence performed best on the CY2025 test data.

## References

- Avanzi, Li, Wong, and Xian. [*Ensemble distributional forecasting for insurance loss reserving*](https://doi.org/10.1080/03461238.2024.2365392) · [Companion code](https://github.com/agi-lab/reserving-ensemble)
- Côté, Genest, and Abdallah. [*Rank-based methods for modeling dependence between loss triangles*](https://doi.org/10.1007/s13385-016-0134-y)
