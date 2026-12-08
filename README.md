# STS3409-Malaysia-Climate-ShinyApp

Interactive R Shiny dashboard for Maximum Likelihood Estimation (MLE) of Malaysia climate indicators (Kuala lumpur,1964–2014).

## Live Application
* **Shiny App:** [https://tangjingyi.shinyapps.io/STS3409_ShinyApp/](https://tangjingyi.shinyapps.io/STS3409_ShinyApp/)

## Data Source & Preprocessing
* **Dataset:** Daily Malaysian climate records (1964–2014) derived from NASA Earthdata GLDAS-2.0 (0.25°, Malaysia domain), including variables such as temperature (`temp_C`), rainfall (`rain_mm`), wind speed (`wind_ms`), humidity (`humidity`), and solar radiation (`solar_Wm2`).
* **Preprocessing Script (`CSV.R`):** Extracts daily `.nc4` URLs from a NASA Earthdata `download.sh` list, authenticates using the `EARTHDATA_TOKEN` environment variable, crops to the Malaysia bounding box, and aggregates daily spatial means into `malaysia_climate_1964_2014.csv`.

## Dashboard Features
1. **Data Explorer:** Time series trends, monthly climatology boxplots, and empirical distributions across temporal/monsoon subsets.
2. **MLE & Score Engine:** Parameter estimation and score diagnostics for candidate parametric distributions (e.g., Normal, Gamma, Weibull).
3. **Likelihood Surface:** 2D contour plots and interactive 3D log-likelihood surfaces.
4. **Fisher Info & Profile CIs:** Fisher information and profile likelihood confidence intervals.
5. **Goodness-of-Fit Diagnostics:** Visual and diagnostic goodness-of-fit comparisons.

## Repository Structure
* `STS3409_ShinyApp/`: Shiny app scripts (`ui.R`, `server.R`, `global.R`), `CSV.R`, and dataset files.
* `README.md`: Project overview and live app link.
