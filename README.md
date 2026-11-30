# Multi-Line Ensemble Reserving with Copulas

R code for an actuarial thesis on forecasting one-year claim payments across multiple lines of business using SLP, ADLP, and elliptical copulas.

## Data

The analysis uses the *Property*, *Credit*, and *Liability* lines of business from Munich Re’s *Paid and Reported Loss Triangles 2025*. The R script reads a prepared workbook named `datafinal.xlsx` with three sheets named `pro`, `cre`, and `lia`. [Munich Re data source](https://www.munichre.com/en/company/investors/reports-and-presentations/results-reports.html)

## Running the script

1. Install the required R packages with `install.packages(c("readxl", "ggplot2", "ADLP", "copula", "scales"))`.
2. Open the `.R` file and update the three `read_excel()` calls in Section 0 so they point to your copy of `data.xlsx`.
3. In RStudio, click **Source** to run the script.
