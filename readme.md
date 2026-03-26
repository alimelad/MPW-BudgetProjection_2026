## Dashboard companion for Warshawsky, Mantus, and Pang (2025), [*A New Long-Run Economic Model Basis for Projecting the Finances of the US Government*](https://www.aei.org/research-products/working-paper/a-new-long-run-economic-model-basis-for-projecting-the-finances-of-the-us-government/), and the [2026 updated projections](https://www.aei.org/economics/updated-fiscal-projections/) by Warshawsky

## Please check [the interactive web app](https://alimelad.shinyapps.io/mpw-budgetprojection-2026/) hosted on shinyapps
## Dashboard developed by [Ali Melad](https://www.aei.org)

## Abstract
In the official models for projections and policy analysis (used by the Treasury, the Social Security and Medicare Trustees, and the Congressional Budget Office (CBO)), many key variables are assumed as a continuation of past trends. By contrast, in our model, these variables are simultaneously determined by supply and demand, based on logical functional forms and parameter estimates from the literature or empirical analysis. This approach better reflects real economic relationships—between health care spending, the federal budget, and investment in capital—and changing underlying conditions, especially demographics. We project that debt-to-GDP will reach unsustainable levels within the current decade and continue rising sharply over the 74-year projection horizon (2024–2097). Real interest rates rise in the long run, ratcheting interest payments, deficits, and debt. National health expenditures as a share of GDP rise substantially over the projection period, driven by labor shortage effects in an aging economy, because health care is produced in a low-productivity, labor-dependent sector. Health care expenditure further deteriorates the federal budget and lowers consumer welfare.

This repo contains the code underlying the companion dashboard. It is an updated version of the original WMP model calibrated to a 2024 base year using 2026 CBO demographic projections and 2024 CMS health care spending estimates.

## Note

The dashboard does not exactly replicate the results found in the working paper linked above. The working paper relies on a spreadsheet model in Excel while the dashboard is built in R using the [*shiny*](https://www.rstudio.com/products/shiny/) package. We believe these differences primarily result from differences in rounding, but there may be other small differences. While the results are qualitatively similar, point estimates of future outcomes may differ. In outcomes such as debt-to-GDP, the variable ultimately grows exponentially, meaning small rounding differences in early projection years lead to larger differences in later years. Ultimately, this dashboard serves as a tool for interested parties to see how various policy decisions and economic assumptions can change the major outcomes of interest in the WMP model.

## Files in this package

***readme.md*** — this file

### code (root)
- **server.R** — Shiny server: runs the baseline on startup, re-runs the model when users change assumptions, and renders the interactive 2×2 chart panel
- **ui.R** — Shiny user interface

### code (Do/)
- **Do/init_df_hc_el.R** — helper function that computes future health care price and income elasticity schedules (2024–2097)
- **Do/init_fct.R** — initializes the model for the base year (2024): reads data files, builds demographic and labor force projections, and computes all base-year economic and fiscal variables
- **Do/simulation_fct.R** — simulates the WMP model for projection years 2025–2097 using a year-by-year loop

### data
- **Data/CBO_2026_Projections_cleaned.xlsx** — CBO demographic projections (population by single year of age and sex) from 2024 through 2097
- **Data/hc_spending_estimates_2024.xlsx** — per capita health care spending matrix by source of funds, sex, and age group (2024 CMS estimates)
- **Data/lf_proj_cbo_2024.xlsx** — annual labor force participation rates by sex and age group, as projected by CBO (2024–2097)
- **Data/Old/** — archived prior-vintage data files from the 2023-base model
