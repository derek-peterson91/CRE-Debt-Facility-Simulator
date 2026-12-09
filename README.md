# CRE Debt Facility Simulator

A portfolio demonstration of event-driven commercial real estate financing analytics. All bundled assets, balances, dates and facility parameters are fictional. No original workbook or branding is included.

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

The illustrative opening date is January 1, 2027. The opening balance is $372,550,000. The demonstration uses a 100% triggered sweep, an 80% ordinary sweep and a 40% pro-rata threshold.

## Limitations
This is a scenario model, not a legal interpretation or production risk system. The original general modeling architecture is retained; obtain any required employer permission before distributing source code. R is not installed in the build environment, so interactive runtime verification remains outstanding. Use synthetic inputs only for public demonstrations.

Theme: Cream, Terracotta, Teal, Forest and Sand; lighter and darker derived shades are used for contrast.
