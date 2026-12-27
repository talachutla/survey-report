# stat-reports

Generates an HTML statistical report (descriptive stats, group summaries, correlations, linear regression, ANOVA, plots) from a CSV. Uses base R only.

## Run

    cd stat-reports
    Rscript main.R
    open output/report.html

## Layout

- `main.R` - entry point
- `R/config.R` - input file, response/predictor/group variables
- `R/load_data.R` - loading and validation
- `R/analysis.R` - statistical functions
- `R/plots.R` - PNG plots
- `R/report.R` - HTML report builder
- `data/sample.csv` - sample data (mtcars)
- `output/` - generated report and plots

To use your own data, edit `R/config.R`.

## Screen time and sleep report

    Rscript analyse_screentime.R
    open output/screentime/report.html

R does everything: cleaning (`R/screentime_data.R`), statistics and tables (`R/screentime_stats.R`),
every chart as a PNG via ggplot2 (`R/screentime_plots.R`), and the HTML page (`R/screentime_html.R`,
`R/showcase_template.html`). The page contains no data and draws nothing; a few lines of script only switch
between pre-rendered views. Needs `readxl`, `ggplot2`, `patchwork`. The script deletes and rebuilds `output/screentime/` on each run.

### Live filters (Shiny)

    Rscript -e 'shiny::runApp("app.R", port = 8766, launch.browser = TRUE)'

Same R functions as the static report, with multi-select filters (pick several values per box, click the x to remove, empty = everyone). Needs `shiny`.
Unlocks are capped at 500 and logged (`unlocks_log`) for every correlation, table and the regression.

### 3D research and Patterns

`output/screentime/report.html` and the Shiny app both include a 3D research view (three.js) and six d3 pattern charts with a shared brush. R computes every point, colour and sentence; `www/three_view.js` and `www/patterns.js` only draw them. `analyse_screentime.R` copies the scripts to `output/screentime/js/`, so the report works from a file or a static server (it needs WebGL). The report shows everyone; the app adds the filters and the slice menu.

The report's charts are the same shaded 3D scenes as the app (`R/screentime_charts3d.R`, drawn by `www/three_view.js`); `report.html` embeds the data for each scene and needs the `js/` folder beside it. Colour rules: dots are sleep class (orange under 7 h, teal 7 h or more), bars and boxes take their group's colour, red planes mark 7 h.
