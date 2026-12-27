# Plot functions; each saves a PNG and returns its path

save_plot <- function(path, expr, width = 700, height = 500) {
  png(path, width = width, height = height)
  on.exit(dev.off())
  force(expr)
  path
}

plot_histogram <- function(df, var, dir) {
  save_plot(file.path(dir, paste0("hist_", var, ".png")),
            hist(df[[var]], main = paste("Distribution of", var),
                 xlab = var, col = "steelblue", border = "white"))
}

plot_boxplot <- function(df, response, group_var, dir) {
  save_plot(file.path(dir, paste0("box_", response, "_by_", group_var, ".png")),
            boxplot(df[[response]] ~ df[[group_var]],
                    main = paste(response, "by", group_var),
                    xlab = group_var, ylab = response, col = "lightgray"))
}

plot_scatter <- function(df, x, y, dir) {
  save_plot(file.path(dir, paste0("scatter_", y, "_vs_", x, ".png")),
            {
              plot(df[[x]], df[[y]], xlab = x, ylab = y,
                   main = paste(y, "vs", x), pch = 19, col = "steelblue")
              abline(lm(df[[y]] ~ df[[x]]), col = "red", lwd = 2)
            })
}

plot_residuals <- function(model, dir) {
  save_plot(file.path(dir, "residuals.png"),
            {
              par(mfrow = c(2, 2))
              plot(model)
            }, width = 800, height = 800)
}
