# The report's standard charts (histograms, box plots, bars, scatter, correlations, skew) as shaded 3D scenes for www/three_view.js.
# R decides every position, colour and label; each builder returns list(scene, legend, note) for one chart. Functions only.
#
# Colour rules, the same in every chart:
#   dots     = sleep class: orange under 7 h, teal 7 h or more
#   bars/boxes = the group they describe: ordered groups run green (low) to red (high), age is a teal ramp, others are fixed
#   markers  = mean (dark orange) and median (green); reference planes = red

c3_none <- function(n) list(scene = list(mode = "none", msg = sprintf("Only %d respondents match these filters (minimum 8).", n)), legend = "", note = "")

nice_max <- function(m) { p <- pretty(c(0, m), n = 5); list(ymax = max(p), ystep = p[2] - p[1]) }
box_stats <- function(y) {   # whiskers reach the most extreme value within 1.5 x IQR
  q <- quantile(y, c(.25, .5, .75), names = FALSE); iq <- q[3] - q[1]
  as.list(c(min(y[y >= q[1] - 1.5 * iq]), q, max(y[y <= q[3] + 1.5 * iq])))
}
sleep_dot_legend <- function() legend_html(c(orange, teal), c("Dot: sleeps under 7 h", "Dot: sleeps 7 h or more"))
dot_cols <- function(d) ifelse(d$sleep_hrs < 7, orange, teal)
box_note <- "Box = middle 50% of respondents, white slab = median, white diamond = mean, rods = typical range (1.5 x the box height)."

c3_scene <- function(xlab, ymax, ystep, ytitle, xtitle = "", zlab = "", ztitle = "", zs = 1, zoom = .92, ...)
  c(list(mode = "bars", xlab = as.list(xlab), zlab = as.list(zlab), xtitle = xtitle, ztitle = ztitle, ytitle = ytitle, ymax = ymax, ystep = ystep, zs = zs, zoom = zoom), list(...))

# Respondent dots in front of a box: x/z are the box position, y the values.
dot_pts <- function(x, z, y, col, tips) lapply(seq_along(y), function(i) list(x = x + runif(1, -.2, .2), y = y[i], z = z + .5 + runif(1, -.1, .1),
  col = col[i], a = .95, s = .06, sh = "sphere", tip = tips[i]))

box_item <- function(x, y, col, name, z = 1) list(x = x, z = z, q = box_stats(y), mean = mean(y), col = col, w = .6,
  tip = sprintf("<b>%s</b><br>%d respondents<br>median %.1f, mean %.1f<br>middle 50%%: %.1f to %.1f", name, length(y), median(y), mean(y), quantile(y, .25), quantile(y, .75)))

# ---- Overview ----
c3_sleep_hist <- function(d) {
  hrs <- 1:10; n <- tabulate(pmin(pmax(round(d$sleep_hrs), 1), 10), 10)
  cells <- lapply(hrs, function(h) list(x = h, z = 1, h = n[h], n = n[h], w = .8, d = .8, col = if (h < 7) orange else teal, lab = if (n[h]) as.character(n[h]) else "",
    tip = sprintf("<b>%d h of sleep</b><br>%d respondents (%.0f%%)", h, n[h], 100 * n[h] / nrow(d))))
  ax <- nice_max(max(n) * 1.15); m <- mean(d$sleep_hrs); md <- median(d$sleep_hrs)
  list(scene = c3_scene(as.character(hrs), ax$ymax, ax$ystep, "Respondents", "Hours of sleep per night", cells = cells, zoom = .78,
         markers = list(list(x = m, col = "#c0560a", lab = sprintf("mean %.1f h", m)), list(x = md, col = "#1b5e20", lab = sprintf("median %.1f h", md), dy = .55))),
       legend = paste0(legend_html(c(orange, teal, "#c0560a", "#1b5e20"), c("Bar: under 7 h", "Bar: 7 h or more", "Plane: mean", "Plane: median"))),
       note = "Each bar counts the respondents who report that many hours (rounded).")
}

c3_symptom_box <- function(d) {
  set.seed(1); lv <- levels(d$screen_time_f); labs <- c("Under 3 h", "3 to 5 h", "6 to 8 h", "Over 8 h"); cols <- level_cols("screen_time_f", 4)
  boxes <- list(); pts <- list(); ns <- integer(4)
  for (i in 1:4) { rows <- d$screen_time_f == lv[i]; y <- d$symptom[rows]; ns[i] <- length(y); if (!length(y)) next
    if (length(y) >= 5) boxes[[length(boxes) + 1]] <- box_item(i, y, cols[i], labs[i])
    pts <- c(pts, dot_pts(i, 1, y, dot_cols(d[rows, ]), d$tip[rows])) }
  list(scene = c3_scene(sprintf("%s\n(n=%d)", labs, ns), 5, 1, "Symptom index (1-5)", "Daily screen time", boxes = boxes, pts = pts),
       legend = paste0(legend_html(cols, labs), sleep_dot_legend()), note = paste(box_note, "Groups under 5 respondents show dots only."))
}

c3_bed_scatter <- function(d) {
  set.seed(1); lab <- c("Before 10pm", "10pm to 12am", "12 to 3am", "After 3am")
  pts <- lapply(seq_len(nrow(d)), function(i) list(x = d$bed_code[i] + runif(1, -.15, .15), y = d$sleep_hrs[i], z = 1 + runif(1, -.2, .2), col = dot_cols(d[i, ]), a = .95, s = .07, sh = "sphere", tip = d$tip[i]))
  sc <- c3_scene(lab, 10, 2, "Sleep (h)", "Usual bedtime", pts = pts)
  if (nrow(d) >= 5 && length(unique(d$bed_code)) >= 2) {
    g <- data.frame(bed_code = seq(1, 4, length.out = 24)); pr <- predict(lm(sleep_hrs ~ bed_code, d), g, se.fit = TRUE); h <- qt(.975, pr$df) * pr$se.fit
    sc$lines <- list(list(pts = lapply(seq_along(g$bed_code), function(i) c(g$bed_code[i], min(pr$fit[i], 10), 1)), col = "#2b6cb0", w = .06))
    sc$bands <- list(list(x = g$bed_code, lo = pmax(pr$fit - h, 0), hi = pmin(pr$fit + h, 10), z = 1, col = "#2b6cb0"))
  }
  list(scene = sc, legend = paste0(sleep_dot_legend(), legend_html("#2b6cb0", "Blue line and band: linear trend with 95% interval")),
       note = "A downward line means later bedtimes go with less sleep.")
}

c3_gender_bars <- function(d) {
  gc <- table(d$gender); cols <- level_cols("gender", 3); lv <- names(gc)
  cells <- lapply(seq_along(lv), function(i) list(x = i, z = 1, h = as.integer(gc[i]), n = as.integer(gc[i]), w = .8, d = .8, col = cols[i], lab = as.character(gc[i]),
    tip = sprintf("<b>%s</b><br>%d respondents (%.0f%%)", lv[i], gc[i], 100 * gc[i] / nrow(d))))
  ax <- nice_max(max(gc) * 1.15)
  list(scene = c3_scene(lv, ax$ymax, ax$ystep, "Respondents", "Gender", cells = cells), legend = legend_html(cols, sprintf("%s (n=%d)", lv, gc)), note = "")
}

# ---- Distributions: histogram scene and box scene for one measure ----
c3_dist <- function(d, v, label, domain = NULL) {
  set.seed(1); ok <- !is.na(d[[v]]); x <- d[[v]][ok]; dd <- d[ok, ]
  discrete <- all(x == round(x)) && length(unique(x)) <= 12
  br <- if (discrete) seq(floor(min(x)) - .5, ceiling(max(x)) + .5, 1) else seq(min(x), max(x), length.out = 13)
  w <- diff(br)[1]; cen <- br[-length(br)] + w / 2; cnt <- graphics::hist(x, breaks = br, plot = FALSE, include.lowest = TRUE)$counts
  pos <- function(val) 1 + (val - cen[1]) / w
  lab <- if (max(abs(cen)) >= 100) as.character(round(cen)) else format(round(cen, 1), trim = TRUE)
  cells <- lapply(seq_along(cnt), function(i) list(x = i, z = 1, h = cnt[i], n = cnt[i], w = .85, d = .85, col = teal, lab = if (cnt[i]) as.character(cnt[i]) else "",
    tip = sprintf("<b>%s to %s</b><br>%d respondents", format(round(br[i], 2), trim = TRUE), format(round(br[i + 1], 2), trim = TRUE), cnt[i])))
  ax <- nice_max(max(cnt) * 1.15); m <- mean(x); md <- median(x)
  hist <- list(scene = c3_scene(lab, ax$ymax, ax$ystep, "Respondents", label, cells = cells, zoom = .78,
                 markers = list(list(x = pos(m), col = "#c0560a", lab = sprintf("mean %.2f", m)), list(x = pos(md), col = "#1b5e20", lab = sprintf("median %.2f", md), dy = .55))),
               legend = legend_html(c(teal, "#c0560a", "#1b5e20"), c("Bar: respondents in that range", "Plane: mean", "Plane: median")),
               note = "Mean and median far apart means a long tail pulls the average.")
  bx <- c3_scene(list(sprintf("All respondents\n(n=%d)", length(x))), nice_max(max(x))$ymax, nice_max(max(x))$ystep, label, "",
                 boxes = list(box_item(1, x, "#9aa8a4", "All respondents")), pts = dot_pts(1, 1, x, dot_cols(dd), dd$tip), zoom = 1.4)
  list(hist = hist, box = list(scene = bx, legend = sleep_dot_legend(), note = box_note))
}

# ---- Sleep by group: one box chart per grouping ----
c3_group_box <- function(d, var) {
  set.seed(1); g <- d[[var]]; lv <- levels(g); cols <- level_cols(var, length(lv)); boxes <- list(); pts <- list(); ns <- integer(length(lv))
  for (i in seq_along(lv)) { rows <- !is.na(g) & g == lv[i]; y <- d$sleep_hrs[rows]; ns[i] <- length(y); if (!length(y)) next
    if (length(y) >= 5) boxes[[length(boxes) + 1]] <- box_item(i, y, cols[i], lv[i])
    pts <- c(pts, dot_pts(i, 1, y, dot_cols(d[rows, ]), d$tip[rows])) }
  list(scene = c3_scene(wrap_lab(lv, ns, 10), 10, 2, "Sleep (h)", "", boxes = boxes, pts = pts, planes = list(list(y = 7, col = "#d64541", lab = "7 h")), zoom = .92),
       legend = paste0(legend_html(cols, sprintf("%s (n=%d)", lv, ns)), sleep_dot_legend(), legend_html("#d64541", "Red plane: 7 h")), note = paste(box_note, "Groups under 5 respondents show dots only."))
}

# ---- Complaints and respondents ----
c3_complaints <- function(d) {
  items <- c(eye_strain = "Eye strain", pain = "Neck/shoulder pain", headache = "Headaches", sleep_disrupt = "Sleep disruption", quality_time = "Less quality time")
  ramp <- colorRampPalette(ramp_cols)(100)
  cells <- lapply(seq_along(items), function(i) { x <- d[[names(items)[i]]]; n <- length(x); m <- mean(x); h <- qt(.975, n - 1) * sd(x) / sqrt(n)
    list(x = i, z = 1, h = m, n = n, w = .8, d = .8, col = ramp[1 + round(99 * (m - 1) / 4)], lab = sprintf("%.1f", m), err = c(max(m - h, 0), min(m + h, 5)),
         tip = sprintf("<b>%s</b><br>average %.2f out of 5<br>95%% interval %.2f to %.2f", items[i], m, m - h, m + h)) })
  list(scene = c3_scene(unname(items), 5, 1, "Average (1-5)", "", cells = cells, zoom = .85),
       legend = legend_html(ramp_cols[c(1, 3, 5)], c("Bar colour: low average", "middle", "high average (worse)")), note = "Average answer on a 1 (never) to 5 (daily) scale. Rods are 95% intervals.")
}
c3_count_bars <- function(f, xtitle, var) {
  t <- table(f); lv <- names(t); cols <- level_cols(var, length(lv)); ax <- nice_max(max(t) * 1.15)
  cells <- lapply(seq_along(lv), function(i) list(x = i, z = 1, h = as.integer(t[i]), n = as.integer(t[i]), w = .8, d = .8, col = cols[i], lab = as.character(t[i]),
    tip = sprintf("<b>%s</b><br>%d respondents (%.0f%%)", lv[i], t[i], 100 * t[i] / sum(t))))
  list(scene = c3_scene(wrap_lab(lv, as.integer(t), 10), ax$ymax, ax$ystep, "Respondents", xtitle, cells = cells, zoom = .92), legend = legend_html(cols, sprintf("%s (n=%d)", lv, t)), note = "")
}

# ---- Correlations: the towers from corr_view, as a standalone chart ----
c3_corr <- function(d) { r <- corr_view(d); r$scene$zoom <- .85; r$note <- "Red = go up together, blue = one up as the other goes down; labels show |rho| of 0.25 or more."; r }

# ---- Skewness: reference shapes, then our unlocks before and after the cap and log ----
# A curve with a chosen skewness on the display axis 0-9 (mean fixed at 4.5): gamma-shaped, mirrored for negative skew.
# Returns the heights (peak scaled to 10) and where the median sits, so the mean-median gap can be drawn.
skew_curve <- function(s, xs = seq(0, 9, length.out = 56)) {
  t <- (xs - 4.5) / 1.3
  if (abs(s) < .05) { y <- dnorm(t); tmed <- 0 }
  else { k <- 4 / s^2; sg <- sign(s); y <- dgamma(k + sg * t * sqrt(k), shape = k); tmed <- sg * (qgamma(.5, k) - k) / sqrt(k) }
  list(y = y / max(y) * 10, median = 4.5 + tmed * 1.3)
}

# extra: ribbons for our own data on the same stage; try_s: a skewness the user dials in (drawn with its mean and median planes).
# The three reference shapes carry pick = their skewness, so clicking one sets the dial.
c3_skew_ref <- function(extra = NULL, try_s = NULL, show_ref = TRUE) {
  xs <- seq(0, 9, length.out = 56)
  refs <- list(list("Left-skewed", -1.5, "#f0a830"), list("Symmetric", 0, teal), list("Right-skewed", 1.5, "#cc6a10"))
  if (!show_ref) refs <- list()
  rb <- lapply(refs, function(r) { cv <- skew_curve(r[[2]]); list(name = r[[1]], n = 1, col = r[[3]], x = 1 + xs, y = cv$y, pick = r[[2]], style = "line",
    tip = sprintf("<b>%s</b> (skewness %s)<br>mean %s median: a few extreme values on one side pull the mean<br><i>click to try this shape</i>", r[[1]], format(r[[2]]), if (r[[2]] < 0) "below" else if (r[[2]] > 0) "above" else "equals")) })
  mk <- NULL
  if (!is.null(try_s)) {
    cv <- skew_curve(try_s)
    rb <- c(rb, list(list(name = sprintf("Try: %.1f", try_s), n = 1, col = "#6b7f7a", x = 1 + xs, y = cv$y,
      tip = sprintf("<b>Your dial: skewness %.1f</b><br>median sits %.1f %s the mean on this axis", try_s, abs(cv$median - 4.5), if (cv$median > 4.5) "right of" else "left of"))))
    row <- length(rb)   # the dial ribbon was just added, so it is the last row so far (after the reference shapes, if shown)
    mk <- list(list(x = 5.5, col = "#c0560a", lab = "mean", row = row), list(x = 1 + cv$median, col = "#1b5e20", lab = "median", dy = .55, row = row))   # planes only around the dial row
  }
  rb <- c(rb, extra)
  leg <- if (show_ref) legend_html(c("#f0a830", teal, "#cc6a10"), c("Left-skewed (skewness below -0.5)", "Symmetric (-0.5 to 0.5)", "Right-skewed (above 0.5)")) else ""
  if (!is.null(try_s)) leg <- paste0(leg, legend_html(c("#6b7f7a", "#c0560a", "#1b5e20"), c(sprintf("Your dial: skewness %.1f", try_s), "Plane: mean", "Plane: median")))
  if (length(extra)) leg <- paste0(leg, legend_html(vapply(extra, `[[`, "", "col"), vapply(extra, `[[`, "", "name")))
  list(scene = c3_scene(rep("", 9), 10, 2, "Relative frequency", "Value (low to high, rescaled)", zlab = vapply(rb, `[[`, "", "name"), ribbons = rb, markers = mk,
                        zs = if (length(rb) > 3) 2 else if (!show_ref) 1.8 else 1.4, zoom = if (length(rb) > 3) 1.1 else if (!show_ref) 1 else .85, camy = if (length(rb) > 3) .9 else if (!show_ref) .8 else .5),
       legend = leg,
       note = if (!show_ref) "The grey ribbon follows the dial, with mean and median planes around it: the further the median drifts from the mean, the more skewed it is. Your own data is in front. Tick \"Show reference shapes\" to compare with the textbook shapes." else if (length(rb) > 3) "Thin lines are the reference shapes (click one to set the dial). The grey ribbon follows the dial, with mean and median planes around it: the further the median drifts from the mean, the more skewed it is. Your own data is in front." else "Reference shapes only. Our unlocks are the right-hand pattern before the cap and log, and the symmetric one after.")
}

# ---- Interactive skew explorer: any measure, any transform, on the filtered respondents ----
tf_labels <- c(raw = "Raw (no change)", sqrt = "Square root", log = "Log", caplog = "Cap, then log")
skew_tf <- function(x, tf, cap) {
  lg <- function(y) if (min(y) > 0) log(y) else log1p(y - min(y))   # log needs positive values; shift when there are zeros
  switch(tf, raw = x, sqrt = sqrt(pmax(x, 0)), log = lg(x), caplog = lg(pmin(x, cap)))
}
c3_skew_explore <- function(d, v, tf, cap, label, try_s = 1.5, show_ref = TRUE) {
  keep <- !is.na(d[[v]]); x <- d[[v]][keep]; rid <- d$id[keep]; rsl <- d$sleep_hrs[keep]; y <- skew_tf(x, tf, cap); tfl <- if (tf == "caplog") sprintf("Cap %d, then log", cap) else tf_labels[[tf]]
  sk0 <- skew(x); sk1 <- skew(y); g <- function(s) if (is.na(s)) "n/a" else sprintf("%.2f", s)
  cells <- list(); mx <- 0
  for (r in 1:2) { vv <- if (r == 1) x else y; if (length(unique(vv)) < 2) next
    br <- seq(min(vv), max(vv), length.out = 13); cnt <- graphics::hist(vv, breaks = br, plot = FALSE, include.lowest = TRUE)$counts; bin <- as.integer(cut(vv, br, include.lowest = TRUE)); cut90 <- quantile(vv, .9); mx <- max(mx, cnt)
    for (b in which(cnt > 0)) cells[[length(cells) + 1]] <- list(x = b, z = r, h = cnt[b], n = cnt[b], w = .8, d = .8, lab = if (cnt[b] >= 5) as.character(cnt[b]) else "", col = if (br[b] <= cut90) teal else orange, ids = as.list(rid[bin == b]),
      tip = sprintf("<b>%s</b><br>%d respondents<br>%s to %s%s", c("Raw", tfl)[r], cnt[b], format(round(br[b], 2), trim = TRUE), format(round(br[b + 1], 2), trim = TRUE), if (r == 2 && tf != "raw") " (transformed units)" else "")) }
  ax <- nice_max(max(mx, 1) * 1.15)
  bars <- list(scene = c3_scene(as.character(1:12), ax$ymax, ax$ystep, "Respondents", "12 equal-width bins, lowest to highest", zlab = c("Raw", tfl), cells = cells, zs = 2.8, zoom = .95, camy = .85, link = TRUE, sleepById = setNames(as.list(rsl), rid)),
               legend = legend_html(c(teal, orange), c("Body: lowest 90% of values", "Tail: top 10%")),
               note = sprintf("%s. Back row = as collected, front row = %s. Counts under 5 are shown on hover.", label, tolower(tfl)))
  ribbon <- function(vals, name, col, tip) { xs <- seq(0, 9, length.out = 56); s <- if (diff(range(vals)) > 0) (vals - min(vals)) / diff(range(vals)) * 9 else rep(4.5, length(vals))
    yy <- rowMeans(dnorm(outer(xs, s, "-") / .5)) / .5; list(name = name, n = length(vals), col = col, x = 1 + xs, y = yy / max(yy) * 10, tip = tip) }
  extra <- list(ribbon(x, "Yours: raw", "#6a51a3", sprintf("<b>Raw</b><br>skewness %s<br>mean %.2f, median %.2f", g(sk0), mean(x), median(x))))
  if (tf != "raw") extra[[2]] <- ribbon(y, paste("Yours:", c(sqrt = "square root", log = "log", caplog = "cap + log")[[tf]]), "#2b6cb0", sprintf("<b>%s</b><br>skewness %s<br>mean %.2f, median %.2f", tfl, g(sk1), mean(y), median(y)))
  tile <- function(cls, l, val, n = "") sprintf("<div class='stat %s'><div class='l'>%s</div><div class='v'>%s</div><div class='n'>%s</div></div>", cls, l, val, n)
  tiles <- paste0("<div class='stats'>", tile("", "Respondents", length(x)), tile("shape", "Raw skewness", g(sk0), shape(sk0)),
                  tile("", "Raw mean / median", sprintf("%.2f / %.2f", mean(x), median(x))),
                  if (tf != "raw") paste0(tile("shape", paste(tfl, "skewness"), g(sk1), shape(sk1)), tile("", "After: mean / median", sprintf("%.2f / %.2f", mean(y), median(y)))) else "", "</div>")
  verdict <- if (tf == "raw") sprintf("%s: skewness %s (%s). Pick a transform to see whether it tames the tail.", label, g(sk0), shape(sk0))
    else if (is.na(sk0) || is.na(sk1)) sprintf("%s: too few distinct values to measure skewness.", label)
    else sprintf("%s: %s moves skewness from %s (%s) to %s (%s). %s", label, tolower(tfl), g(sk0), shape(sk0), g(sk1), shape(sk1),
                 if (abs(sk1) < abs(sk0) - .1) "The transform pulls the long tail in, so averages and correlations are less driven by a few extreme answers." else if (abs(sk1) > abs(sk0) + .1) "It makes the shape worse here, so it is not the right transform for this measure." else "It changes little: this measure was not strongly skewed to begin with.")
  list(bars = bars, ref = c3_skew_ref(extra, try_s, show_ref), tiles = tiles, verdict = verdict, sk0 = sk0, sk1 = sk1)
}
