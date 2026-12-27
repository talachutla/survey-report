# Entry point: run from the project root with `Rscript main.R`

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

dir.create(config$output_dir, showWarnings = FALSE, recursive = TRUE)

df <- load_data(config$input_file)
validate_columns(df, c(config$response, config$predictors, config$group_var))

# Analysis
desc  <- describe_numeric(df)
grp   <- group_summary(df, config$response, config$group_var)
corr  <- correlation_matrix(df)
fit   <- fit_model(df, config$response, config$predictors)
anova_out <- group_anova(df, config$response, config$group_var)

# Plots
out <- config$output_dir
hist_png <- plot_histogram(df, config$response, out)
box_png  <- plot_boxplot(df, config$response, config$group_var, out)
sc_png   <- plot_scatter(df, config$predictors[1], config$response, out)
res_png  <- plot_residuals(fit$model, out)

# Report
sections <- list(
  "Overview" = sprintf("<p>%d rows, %d columns. Response: <b>%s</b>.</p>",
                       nrow(df), ncol(df), config$response),
  "Descriptive statistics" = html_table(desc),
  "Group summary" = html_table(grp),
  "Correlation matrix" = html_table(data.frame(variable = rownames(corr), corr, row.names = NULL)),
  "Regression model" = c(
    sprintf("<p>R&sup2; = %.3f, adjusted R&sup2; = %.3f</p>", fit$r_squared, fit$adj_r_squared),
    html_table(fit$coefficients)),
  "ANOVA" = paste0("<pre>", paste(capture.output(print(anova_out)), collapse = "\n"), "</pre>"),
  "Plots" = c(html_image(hist_png), html_image(box_png), html_image(sc_png), html_image(res_png))
)

report_path <- file.path(out, "report.html")
build_report(config$report_title, sections, report_path)
message("Report written to ", report_path)
