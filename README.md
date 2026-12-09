# CRE Debt Facility Simulator

A portfolio demonstration of event-driven commercial real estate financing analytics. All assets, balances, dates and facility parameters are fictional.

## Run locally
Open RStudio, set the working directory to this folder, then run:

```r
install.packages(c("shiny", "DT", "readxl", "openxlsx"))
shiny::runApp()
```

## Demo walkthrough
1. Open Summary to inspect opening metrics and projected debt.
2. Use Next to navigate to a principal event.
3. Open Repayment Detail to inspect allocation rankings and before/after covenant metrics.
4. Change a payoff date or add a partial principal event, then compare results.
5. Open Reporting for month-end projections and export options.

The illustrative opening date is January 1, 2027. The opening balance is $372,550,000. The demonstration uses a 100% triggered sweep, a custom second-tier split sweep and a 40% pro-rata threshold.


