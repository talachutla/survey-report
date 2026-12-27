# Every chart in the screen time report is drawn here with ggplot2 and saved as a PNG.
# The HTML only displays these files. Functions only; needs ggplot2 and patchwork.

teal <- "#007a63"; orange <- "#e38b00"; tint <- "#c9e6e0"
ramp_cols <- c("#59a14f", "#a0c25a", "#edc948", "#f28e2b", "#e15759")   # low -> high (worse)

st_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(colour = "#ececec"),
                   axis.title = ggplot2::element_text(size = 10))
}

save_png <- function(p, file, w = 8, h = 5) {
  ggplot2::ggsave(file, p, width = w, height = h, dpi = 130, bg = "white")
  invisible(file)
}

# One dot per respondent: jittered, coloured by short-sleep class, hover label from d$tip (needs ggiraph;
# without it the dots still draw, just without the label).
sleep_cols <- c("Under 7 h" = orange, "7 h or more" = teal)
dots <- function(data, mapping = ggplot2::aes(colour = short), width = .15, height = 0, size = 1.8) {
  pos <- ggplot2::position_jitter(width = width, height = height, seed = 1)
  if (requireNamespace("ggiraph", quietly = TRUE))
    ggiraph::geom_point_interactive(data = data, mapping = utils::modifyList(mapping, ggplot2::aes(tooltip = tip, data_id = id)),
                                    position = pos, size = size, alpha = .7)
  else ggplot2::geom_point(data = data, mapping = mapping, position = pos, size = size, alpha = .7)
}
sleep_scale <- function() ggplot2::scale_colour_manual(values = sleep_cols, name = "Sleep", drop = FALSE)

wrap_lab <- function(lv, n, width = 11) {
  paste0(vapply(strwrap(lv, width, simplify = FALSE), paste, "", collapse = "\n"), "\n(n=", n, ")")
}

# Four panels: how long, how healthy, how late, who. Axes are fixed so filtered versions compare.
plot_four_views <- function(d, caption = NULL) {
  library(ggplot2); library(patchwork)
  p1 <- ggplot(d, aes(sleep_hrs)) + geom_histogram(breaks = seq(.5, 10.5, 1), fill = teal, colour = "white") +
    scale_x_continuous(limits = c(0, 11)) + labs(title = "Sleep hours", x = NULL, y = NULL) + st_theme()

  big <- d[ave(d$symptom, d$screen_time_f, FUN = length) >= 5, ]   # boxes only where n >= 5
  p2 <- ggplot(d, aes(screen_time_f, symptom)) +
    { if (nrow(big)) geom_boxplot(data = big, fill = tint, colour = teal, linewidth = .7, outlier.shape = NA) } +
    dots(d) + sleep_scale() +
    scale_x_discrete(drop = FALSE, labels = c("Under 3 h", "3 to 5 h", "6 to 8 h", "Over 8 h")) +
    coord_cartesian(ylim = c(1, 5)) +
    labs(title = "Symptoms by screen class", x = NULL, y = "Symptom index (1-5)") + st_theme()

  p3 <- ggplot(d, aes(bed_code, sleep_hrs)) +
    dots(d, width = .12) + sleep_scale() +
    { if (nrow(d) >= 5 && length(unique(d$bed_code)) >= 2)
        geom_smooth(method = "lm", formula = y ~ x, colour = orange, fill = orange, alpha = .2, linewidth = 1.3) } +
    scale_x_continuous(breaks = 1:4, limits = c(.5, 4.5)) + coord_cartesian(ylim = c(0, 10.5)) +
    labs(title = "Bedtime vs sleep", x = "Bedtime code", y = "Sleep hours") + st_theme()

  gc <- as.data.frame(table(gender = d$gender)); gc$gender <- reorder(gc$gender, gc$Freq)
  p4 <- ggplot(gc, aes(Freq, gender)) + geom_col(fill = orange, width = .6) +
    geom_text(aes(label = Freq), hjust = -.3, size = 3.6) +
    scale_x_continuous(expand = expansion(mult = c(0, .12))) +
    labs(title = "Respondents by gender", x = NULL, y = NULL) + st_theme()

  (p1 + p2) / (p3 + p4) + plot_layout(guides = "collect") + plot_annotation(caption = caption)
}

# Sleep hours by each grouping: box = middle 50%, line = median, diamond = mean, dots = respondents.
plot_sleep_by_group <- function(d) {
  library(ggplot2); library(patchwork)
  one <- function(g, title) {
    lv <- levels(g); n <- as.vector(table(g))
    dd <- data.frame(g = factor(as.character(g), lv, labels = wrap_lab(lv, n)), sleep_hrs = d$sleep_hrs,
                     short = d$short, tip = d$tip, id = d$id)
    big <- dd[ave(dd$sleep_hrs, dd$g, FUN = length) >= 5, ]
    ggplot(dd, aes(g, sleep_hrs)) + geom_hline(yintercept = 7, linetype = 3, colour = "grey55") +
      { if (nrow(big)) geom_boxplot(data = big, fill = tint, colour = teal, linewidth = .6, outlier.shape = NA) } +
      dots(dd, size = 1.4) + sleep_scale() +
      stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white", colour = teal, stroke = 1) +
      scale_x_discrete(limits = levels(dd$g)) +   # keep factor order even when the box layer has fewer groups
      coord_cartesian(ylim = c(0, 11)) + labs(title = title, x = NULL, y = "Sleep hours") +
      st_theme() + theme(axis.text.x = element_text(size = 7.5))
  }
  (one(d$age, "Age group") + one(d$gender, "Gender") + one(d$screen_time_f, "Screen time")) /
    (one(d$late_f, "Late-night use") + one(d$meal_f, "Phone at meals") + one(d$routine_f, "Bedtime")) +
    plot_layout(guides = "collect") +
    plot_annotation(caption = "Diamond = mean, thick line = median, dotted line = 7 h. Dots: orange = under 7 h, teal = 7 h or more. Boxes drawn only where n >= 5.")
}

# Mean score of each complaint with 95% confidence interval.
plot_complaints <- function(d) {
  library(ggplot2)
  items <- c(eye_strain = "Eye strain", pain = "Neck/shoulder pain", headache = "Headaches",
             sleep_disrupt = "Sleep disruption", quality_time = "Less quality time")
  s <- do.call(rbind, lapply(names(items), function(v) {
    x <- d[[v]]; n <- length(x); h <- qt(.975, n - 1) * sd(x) / sqrt(n)
    data.frame(item = items[[v]], m = mean(x), lo = mean(x) - h, hi = mean(x) + h)
  }))
  s$item <- factor(s$item, rev(items))
  ggplot(s, aes(m, item)) + geom_col(fill = tint, colour = teal, width = .6) +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = .25, colour = teal, linewidth = .8, orientation = "y") +
    geom_text(aes(label = sprintf("%.1f", m)), hjust = 1.4, size = 3.8, colour = teal, fontface = "bold") +
    scale_x_continuous(limits = c(0, 5), expand = expansion(mult = c(0, .02))) +
    labs(title = "Health complaints", subtitle = "Average answer, 1 = never, 5 = daily; whiskers = 95% CI", x = NULL, y = NULL) +
    st_theme()
}

# Who answered: age group and bedtime counts.
plot_composition <- function(d) {
  library(ggplot2); library(patchwork)
  bars <- function(f, title, fill) {
    t <- as.data.frame(table(g = f)); t$g <- factor(t$g, levels(f))
    ggplot(t, aes(g, Freq)) + geom_col(fill = fill, width = .65) + geom_text(aes(label = Freq), vjust = -.4, size = 3.6) +
      scale_x_discrete(labels = function(x) vapply(strwrap(x, 12, simplify = FALSE), paste, "", collapse = "\n")) +
      scale_y_continuous(expand = expansion(mult = c(0, .12))) + labs(title = title, x = NULL, y = NULL) +
      st_theme() + theme(axis.text.x = element_text(size = 8))
  }
  bars(d$age, "Respondents by age group", teal) + bars(d$routine_f, "Usual bedtime", orange)
}

plot_corr <- function(corr) {
  library(ggplot2)
  labs_ <- c(screen_code = "Screen time", unlocks_log = "Unlocks (log)", late_code = "Late-night", sleep_hrs = "Sleep hrs",
             quality_time = "Quality time", eye_strain = "Eye strain", pain = "Pain", headache = "Headache",
             sleep_disrupt = "Sleep disrupt")
  g <- expand.grid(a = rownames(corr), b = colnames(corr), stringsAsFactors = FALSE)
  g$r <- corr[cbind(g$a, g$b)]
  g$a <- factor(labs_[g$a], rev(labs_)); g$b <- factor(labs_[g$b], labs_)
  ggplot(g, aes(b, a, fill = r)) + geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f", r)), size = 3.2) +
    scale_fill_gradient2(low = "#2b6cb0", mid = "white", high = "#d64541", limits = c(-1, 1), name = "rho") +
    labs(title = "Spearman correlations", x = NULL, y = NULL) +
    st_theme() + theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
}

# Histogram with mean and median, box plot underneath on the same scale.
plot_distribution <- function(d, v, label, domain = NULL) {
  library(ggplot2); library(patchwork)
  ok <- !is.na(d[[v]]); x <- d[[v]][ok]
  discrete <- all(x == round(x)) && length(unique(x)) <= 12
  xlim <- if (!is.null(domain)) domain else c(0, max(x))
  m <- mean(x); md <- median(x)
  h <- ggplot(data.frame(x), aes(x)) +
    (if (discrete) geom_histogram(binwidth = 1, boundary = .5, fill = teal, colour = "white")
     else geom_histogram(bins = 12, boundary = 0, fill = teal, colour = "white")) +
    geom_vline(xintercept = m, colour = orange, linewidth = 1.3) +
    geom_vline(xintercept = md, colour = "#1b5e20", linewidth = 1.3, linetype = 2) +
    annotate("text", x = m, y = Inf, vjust = 1.6, hjust = if (m <= md) 1.08 else -.08, colour = orange,
             fontface = "bold", size = 3.8, label = sprintf("mean %.2f", m)) +
    annotate("text", x = md, y = Inf, vjust = 3.4, hjust = if (m <= md) -.08 else 1.08, colour = "#1b5e20",
             fontface = "bold", size = 3.8, label = sprintf("median %.1f", md)) +
    coord_cartesian(xlim = xlim) + labs(title = label, x = NULL, y = "Respondents") + st_theme()
  bd <- data.frame(x, g = factor(1), short = d$short[ok], tip = d$tip[ok], id = d$id[ok])
  b <- ggplot(bd, aes(x, g)) +
    geom_boxplot(fill = tint, colour = teal, linewidth = .7, outlier.shape = NA, orientation = "y") +
    dots(bd, width = 0, height = .18, size = 1.6) + sleep_scale() +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 3.5, fill = "white", colour = teal, stroke = 1.1,
                 orientation = "y") +
    coord_cartesian(xlim = xlim) + labs(x = NULL, y = NULL) + st_theme() +
    theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
  h / b + plot_layout(heights = c(3, 1), guides = "collect")
}

# What skew looks like, where our unlocks sit on the scale, and what a cap + log does to them.
# Needs skew() from screentime_stats.R.
plot_skew_story <- function(d, cap = unlock_cap) {
  library(ggplot2); library(patchwork)
  mean_col <- "#c0560a"; med_col <- "#0b3d38"; left_col <- "#f0a830"; right_col <- "#cc6a10"

  # Reference curves drawn from real distributions so mean and median really differ
  curve <- function(x, y, mean_x, med_x, col, title, sub) {
    ggplot(data.frame(x, y), aes(x, y)) + geom_area(fill = col, alpha = .3) + geom_line(colour = col, linewidth = 1) +
      geom_vline(xintercept = mean_x, colour = mean_col, linewidth = 1.1) +
      geom_vline(xintercept = med_x, colour = med_col, linewidth = 1.1, linetype = 2) +
      labs(title = title, subtitle = sub) + theme_void() +
      theme(plot.title = element_text(face = "bold", hjust = .5, size = 12),
            plot.subtitle = element_text(hjust = .5, size = 8.5, colour = "grey30"))
  }
  gx <- seq(0, 9, length.out = 300); gm <- 2.2 * 1; gmed <- qgamma(.5, 2.2)
  nx <- seq(-3.5, 3.5, length.out = 300)
  p_right <- curve(gx, dgamma(gx, 2.2), gm, gmed, right_col, "Right-skewed", "skewness above +0.5")
  p_left  <- curve(-gx, dgamma(gx, 2.2), -gm, -gmed, left_col, "Left-skewed", "skewness below -0.5")
  p_sym   <- curve(nx, dnorm(nx), 0, 0, teal, "Symmetric", "skewness -0.5 to +0.5")
  curves <- p_left + p_sym + p_right + plot_layout(nrow = 1)

  # Skewness scale with our two numbers marked
  x <- d$unlocks[!is.na(d$unlocks)]
  raw_sk <- skew(x); log_sk <- skew(log(pmin(x, cap)))
  bands <- data.frame(xmin = c(-2, -1, -.5, .5, 1), xmax = c(-1, -.5, .5, 1, 7),
                      fill = c("#f5b95f", "#f9d08f", teal, "#efb08a", "#dc8b47"),
                      lab = c("high", "", "sym.", "", "highly right-skewed"))
  bar <- ggplot(bands) + geom_rect(aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = fill)) + scale_fill_identity() +
    geom_text(aes(x = (xmin + xmax) / 2, y = .5, label = lab), fontface = "bold", size = 3.6,
              colour = c("#0b3d38", NA, "white", NA, "white")) +
    annotate("point", x = log_sk, y = 1.35, shape = 25, size = 4, fill = teal, colour = teal) +
    annotate("text", x = log_sk, y = 1.9, label = sprintf("our log unlocks %.2f", log_sk), colour = teal, fontface = "bold", size = 4) +
    annotate("point", x = raw_sk, y = 1.35, shape = 25, size = 4, fill = "#8a3d00", colour = "#8a3d00") +
    annotate("text", x = raw_sk, y = 1.9, label = sprintf("raw %.2f", raw_sk), colour = "#8a3d00", fontface = "bold", size = 4) +
    scale_x_continuous(breaks = c(-1, -.5, .5, 1), limits = c(-2, 7), expand = c(0, 0)) +
    coord_cartesian(ylim = c(-.2, 2.3)) +
    labs(x = "Skewness: negative = left-skewed, positive = right-skewed. Pale bands = moderate (0.5 to 1 either side).", y = NULL) +
    theme_minimal(base_size = 10) + theme(axis.text.y = element_blank(), panel.grid = element_blank(),
                                           axis.title.x = element_text(size = 8, colour = "grey30"))

  # Our data, before and after
  show <- function(v, title, sub, fill, border, xlab_breaks = waiver(), bins = 30) {
    m <- mean(v); md <- median(v)
    ggplot(data.frame(v), aes(v)) + geom_histogram(bins = bins, fill = fill, colour = border, alpha = .9) +
      geom_vline(xintercept = m, colour = mean_col, linewidth = 1.1) +
      geom_vline(xintercept = md, colour = med_col, linewidth = 1.1, linetype = 2) +
      scale_x_continuous(breaks = xlab_breaks) +
      labs(title = title, subtitle = sprintf("skewness %.2f\nmean %.4g, median %.4g", skew(v), m, md), x = NULL, y = NULL) +
      theme_minimal(base_size = 10) + theme(plot.title = element_text(face = "bold", hjust = .5),
                                             plot.subtitle = element_text(hjust = .5), panel.grid = element_blank(),
                                             axis.text.y = element_blank(), axis.line.x = element_line(colour = "grey20"))
  }
  raw_p <- show(x, "Raw: heavy right tail", NULL, "#e8a870", mean_col, waiver(), bins = 25) +
    geom_vline(xintercept = cap, colour = "#8a6a00", linetype = 3, linewidth = .9) +
    annotate("text", x = cap, y = Inf, vjust = 2, hjust = 1.1, label = paste("cap", cap), colour = "#8a6a00", size = 3.6) +
    annotate("text", x = max(x), y = 1.5, hjust = 1, label = format(max(x), big.mark = ","), colour = mean_col, size = 3.6)
  log_p <- show(log(pmin(x, cap)), sprintf("Cap %d, then log: bell", cap), NULL, "#78b5a8", teal, bins = 12)
  hists <- raw_p + log_p + plot_layout(widths = c(1.15, 1))

  ((curves / bar) + plot_layout(heights = c(2.2, 1.1)) | hists) +
    plot_layout(widths = c(1, 1.1)) +
    plot_annotation(
      title = "A long right tail in unlocks, handled with a cap and a log",
      subtitle = sprintf("Solid orange = mean, dashed dark = median. Our data: n = %d unlock counts (%d respondents have none).",
                         length(x), nrow(d) - length(x)),
      caption = sprintf("Rule shown: cap unlocks at %d, analyse the log, keep flagged rows. Skewness is the adjusted Fisher-Pearson G1.", cap),
      theme = theme(plot.title = element_text(face = "bold", size = 15, colour = "#12302b")))
}

