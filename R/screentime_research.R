# Research layer for the 3D tab: segments, anomaly flags, and the numbers each 3D view is meant to show.
# R decides every dot, bar, colour, label and sentence; www/three_view.js only draws them. Functions only.

seg_lv    <- c("Heavy use, short sleep", "Heavy use, rested", "Light use, short sleep", "Light use, rested")
seg_cols  <- c("#d64541", "#2b6cb0", "#edc948", "#59a14f")
flag_lv   <- c("Implausible sleep value", "Sleep outlier", "Extreme unlocks", "Typical")
flag_cols <- c("#8e44ad", "#d64541", "#e38b00", "#9aa8a4")
screen_short <- c("<3 h", "3-5 h", "6-8 h", ">8 h")
view_labels <- c(segments = "Segments", anomalies = "Anomalies", terrain = "Density terrain", donut = "Segment donut",
                 corr = "Correlation towers", pie = "3D pie", ribbon = "Ribbons", bars3d = "3D bars by variable", stack = "Stacked ribbons", skew = "Skew", hotspots = "Hotspots")
pie_vars <- c(age = "Age group", gender = "Gender", screen_time_f = "Screen time", late_f = "Late-night use", meal_f = "Phone at meals", routine_f = "Bedtime")

# Every 3D view the static report pre-renders: the plain views plus a pie and a ribbon chart for each variable.
report_views <- function() {
  out <- lapply(setdiff(names(view_labels), c("pie", "ribbon", "bars3d", "stack")), function(k) list(view = k, var = NULL, label = view_labels[[k]], key = k))
  for (kind in c("pie", "ribbon", "bars3d", "stack")) for (v in names(pie_vars))
    out[[length(out) + 1]] <- list(view = kind, var = v, label = paste0(view_labels[[kind]], ": ", pie_vars[[v]]), key = paste(kind, v, sep = "_"))
  setNames(out, vapply(out, `[[`, "", "key"))
}

# Segment = heavy use (6+ h of screen or late-night use frequently/always) x short sleep (under 7 h).
# Flags use fences from the whole sample, so a respondent keeps the same flag whatever the filters.
add_research <- function(d) {
  heavy <- d$screen_code >= 3 | d$late_code >= 4; short <- d$sleep_hrs < 7
  d$segment <- factor(seg_lv[ifelse(heavy, 0, 2) + ifelse(short, 1, 2)], seg_lv)
  q <- quantile(d$sleep_hrs, c(.25, .75)); fence <- q + c(-1, 1) * 1.5 * diff(q)
  d$flag <- factor(ifelse(d$sleep_hrs <= 2 | d$sleep_hrs >= 12, flag_lv[1],
                   ifelse(d$sleep_hrs < fence[1] | d$sleep_hrs > fence[2], flag_lv[2],
                   ifelse(!is.na(d$unlocks) & d$unlocks > unlock_cap, flag_lv[3], flag_lv[4]))), flag_lv)
  d
}

cell_means <- function(d, min_n = 3) {
  g <- expand.grid(late = seq_along(late_lv), screen = seq_along(screen_lv))
  g$n <- mapply(function(l, s) sum(d$late_code == l & d$screen_code == s), g$late, g$screen)
  g$m <- mapply(function(l, s) mean(d$sleep_hrs[d$late_code == l & d$screen_code == s]), g$late, g$screen)
  g$m[g$n < min_n] <- NA
  g
}

slice_choices <- function(d) c(list("No slice" = "none"), lapply(list(
    "Screen time" = c("screen_time_f", levels(d$screen_time_f)), "Late-night use" = c("late_f", levels(d$late_f)),
    "Bedtime" = c("routine_f", levels(d$routine_f))), function(x) setNames(paste0(x[1], "=", x[-1]), x[-1])))

dot <- function(col) sprintf("<span class='dot' style='background:%s'></span>", col)
legend_html <- function(cols, labels) paste0("<div class='legend3d'>", paste0(dot(cols), labels, collapse = " "), "</div>")

# Returns list(scene = message for three.js, legend = html, finding = html).
research_view <- function(d, view, slice = "none", var = "age") {
  scr <- screen_short
  base <- list(segnames = seg_lv, xlab = late_lv, zlab = scr, xtitle = "Late-night use", ztitle = "Screen time", ytitle = "Sleep (h)", ymax = 10, ystep = 2)
  keep <- if (slice == "none") rep(TRUE, nrow(d)) else { s <- strsplit(slice, "=", fixed = TRUE)[[1]]; as.character(d[[s[1]]]) == s[2] }
  tip <- paste0(d$tip, "<br>Segment: ", d$segment, ifelse(d$flag == "Typical", "", paste0("<br><b>Flag: ", d$flag, "</b>")))
  pct <- function(x) sprintf("%.0f%%", 100 * mean(x))

  if (view == "segments") {
    set.seed(1); n <- nrow(d)
    base$pts <- lapply(seq_len(n), function(i) list(x = d$late_code[i] + runif(1, -.2, .2), y = d$sleep_hrs[i], z = d$screen_code[i] + runif(1, -.2, .2),
      col = seg_cols[as.integer(d$segment[i])], a = if (keep[i]) .95 else .1, s = .085, sh = "sphere", tip = tip[i],
      sleep = d$sleep_hrs[i], seg = as.integer(d$segment[i]) - 1L, id = d$id[i]))
    st <- sapply(seg_lv, function(s) { x <- d[d$segment == s, ]; c(n = nrow(x), m = mean(x$sleep_hrs), sy = mean(x$symptom)) })
    heavy <- d$segment %in% seg_lv[1:2]
    msg <- sprintf("<b>Research segments.</b> %s of respondents are in the red segment (heavy use and under 7 h of sleep). Among heavy users %s sleep under 7 h, among light users %s. The blue group (heavy use, still rested) is the one to study next: it shows heavy use alone does not force short sleep. Red dots average %.1f h of sleep and a symptom score of %.1f, against %.1f h and %.1f for light, rested respondents.",
      pct(d$segment == seg_lv[1]), pct(d$sleep_hrs[heavy] < 7), pct(d$sleep_hrs[!heavy] < 7), st["m", 1], st["sy", 1], st["m", 4], st["sy", 4])
    lg <- legend_html(seg_cols, sprintf("%s (n=%d, %.1f h)", seg_lv, st["n", ], st["m", ]))
    return(list(scene = c(base, mode = "points", link = TRUE), legend = lg, finding = msg))
  }

  if (view == "anomalies") {
    ok <- !is.na(d$unlocks_log); lo <- max(1, floor(exp(min(d$unlocks_log, na.rm = TRUE))))
    ticks <- exp(seq(log(lo), log(unlock_cap), length.out = 6))
    pos <- function(v) 1 + (v - log(lo)) / (log(unlock_cap) - log(lo)) * 5
    base$xlab <- as.character(round(ticks)); base$xtitle <- "Phone unlocks per day (log scale, capped at 500)"
    base$zlab <- as.character(1:5); base$ztitle <- "Symptom index"
    idx <- which(ok); fl <- as.integer(d$flag)
    base$pts <- lapply(idx, function(i) { typ <- fl[i] == 4
      list(x = pos(d$unlocks_log[i]), y = d$sleep_hrs[i], z = d$symptom[i], col = flag_cols[fl[i]], a = if (!keep[i]) .1 else if (typ) .4 else 1,
           s = if (typ) .06 else .1, sh = if (typ) "sphere" else "octa", tip = tip[i], sleep = d$sleep_hrs[i], seg = as.integer(d$segment[i]) - 1L, id = d$id[i]) })
    nf <- table(d$flag)
    typ_m <- mean(d$sleep_hrs[d$flag == "Typical"]); all_m <- mean(d$sleep_hrs)
    msg <- sprintf("<b>Anomalies.</b> %d of %d respondents are flagged: %d implausible sleep value(s), %d sleep outlier(s), %d with extreme unlocks (over %d). Mean sleep is %.2f h with them and %.2f h without. They are kept and flagged, not deleted. %d respondent(s) with no usable unlocks answer are not drawn.",
      sum(d$flag != "Typical"), nrow(d), nf[[1]], nf[[2]], nf[[3]], unlock_cap, all_m, typ_m, sum(!ok))
    lg <- legend_html(flag_cols, sprintf("%s (n=%d)", flag_lv, as.integer(nf)))
    return(list(scene = c(base, mode = "points", link = TRUE), legend = lg, finding = msg))
  }

  if (view == "terrain") return(terrain_view(d, keep, tip, base))
  if (slice != "none" && view %in% c("donut", "pie", "ribbon", "bars3d", "stack", "corr", "skew")) {   # summary views have no dots to fade, so the slice narrows who is counted
    lab <- strsplit(slice, "=", fixed = TRUE)[[1]][2]
    if (sum(keep) < MIN_N) return(list(scene = list(mode = "none", msg = sprintf("Only %d respondents are in the slice '%s' (minimum %d).", sum(keep), lab, MIN_N)), legend = "", finding = ""))
    res <- research_view(d[keep, ], view, "none", var); res$finding <- paste0("<i>Slice '", lab, "': ", sum(keep), " respondents only.</i> ", res$finding)
    return(res)
  }
  if (view == "donut") return(donut_view(d))
  if (view == "pie") return(pie_view(d, var))
  if (view == "ribbon") return(ribbon_view(d, var))
  if (view == "bars3d") return(bars3d_view(d, var))
  if (view == "stack") return(stack_view(d, var))
  if (view == "corr") return(corr_view(d))

  if (view == "skew") {
    u <- d$unlocks[!is.na(d$unlocks)]; cells <- list()
    for (r in 1:2) {
      v <- if (r == 1) u else log(pmin(u, unlock_cap)); br <- seq(min(v), max(v), length.out = 13)
      cnt <- graphics::hist(v, breaks = br, plot = FALSE, include.lowest = TRUE)$counts; cut90 <- quantile(v, .9)
      for (b in which(cnt > 0)) cells[[length(cells) + 1]] <- list(x = b, z = r, h = cnt[b], lab = as.character(cnt[b]), n = cnt[b],
        col = if (br[b] <= cut90) teal else orange,
        tip = sprintf("<b>%s</b><br>%d respondents<br>%s", c("Raw unlocks", "Cap 500, then log")[r], cnt[b],
                      if (r == 1) sprintf("%.0f to %.0f unlocks/day", br[b], br[b + 1]) else sprintf("%.0f to %.0f unlocks/day", exp(br[b]), exp(br[b + 1]))))
    }
    mx <- max(vapply(cells, `[[`, 0, "h"))
    base <- modifyList(base, list(xlab = as.character(1:12), zlab = c("Raw unlocks", "Cap 500 + log"), xtitle = "12 equal-width bins, lowest to highest",
                                  ztitle = "Scale", zoom = .8, zs = 2.2, ytitle = "Respondents", ymax = ceiling(mx / 10) * 10, ystep = max(10, ceiling(mx / 50) * 10)))
    base$cells <- cells
    msg <- sprintf("<b>Skew.</b> Raw unlocks have skewness %.2f: the mean (%.0f) is far above the median (%.0f) because a few huge counts pull it up, and almost everyone sits in the first bins. After capping at %d and taking the log, skewness is %.2f and mean and median agree (%.1f vs %.1f on the log scale), so correlations and the regression are not driven by those few counts.",
      skew(u), mean(u), median(u), unlock_cap, skew(log(pmin(u, unlock_cap))), mean(log(pmin(u, unlock_cap))), median(log(pmin(u, unlock_cap))))
    return(list(scene = c(base, mode = "bars"), legend = legend_html(c(teal, orange), c("Body: lowest 90% of values", "Tail: top 10%")), finding = msg))
  }

  g <- cell_means(d); g <- g[!is.na(g$m), ]   # hotspots
  ramp <- colorRampPalette(c(orange, "#f3e3b0", teal))(100)
  rng <- range(g$m); colr <- ramp[1 + round(99 * (g$m - rng[1]) / max(diff(rng), 1e-9))]
  base$cells <- lapply(seq_len(nrow(g)), function(i) list(x = g$late[i], z = g$screen[i], h = g$m[i], n = g$n[i], lab = sprintf("%.1f", g$m[i]), col = colr[i],
    tip = sprintf("<b>%s / %s</b><br>mean sleep %.2f h<br>n = %d", late_lv[g$late[i]], screen_lv[g$screen[i]], g$m[i], g$n[i])))
  lo <- g[which.min(g$m), ]; hi <- g[which.max(g$m), ]
  msg <- sprintf("<b>Hotspots.</b> Each bar is one late-night use and screen time pairing with at least 3 people (%d of 20). Lowest average sleep: %s with %s screen time, %.1f h (n=%d). Highest: %s with %s, %.1f h (n=%d). Empty pairings had too few respondents to say anything.",
    nrow(g), tolower(late_lv[lo$late]), tolower(screen_lv[lo$screen]), lo$m, lo$n, tolower(late_lv[hi$late]), tolower(screen_lv[hi$screen]), hi$m, hi$n)
  list(scene = c(base, mode = "bars"), legend = legend_html(c(orange, "#f3e3b0", teal), c("Less sleep", "Middle", "More sleep")), finding = msg)
}

# Data for the d3 pattern charts (www/patterns.js). Sleep and symptom are lightly jittered so equal answers do not stack.
# scr = screen-time class 0-3, band = sleep band 0-2; the chord chart counts them for whatever is brushed.
patterns_payload <- function(d) {
  set.seed(1)
  band <- as.integer(cut(d$sleep_hrs, c(-Inf, 5.99, 6.99, Inf))) - 1L
  list(segLv = seg_lv, segCols = seg_cols, flagCols = flag_cols,
       pts = lapply(seq_len(nrow(d)), function(i) list(x = d$sleep_hrs[i] + runif(1, -.2, .2), y = d$symptom[i] + runif(1, -.08, .08),
         sleep = d$sleep_hrs[i], symptom = d$symptom[i], seg = as.integer(d$segment[i]) - 1L, flag = as.integer(d$flag[i]) - 1L,
         scr = d$screen_code[i] - 1L, band = band[i], id = d$id[i],
         tip = paste0(d$tip[i], "<br>Segment: ", d$segment[i], if (d$flag[i] != "Typical") paste0("<br><b>Flag: ", d$flag[i], "</b>") else ""))),
       chord = list(names = c(screen_short, "Sleep <6 h", "Sleep 6-7 h", "Sleep 7+ h"),
                    cols = c(level_cols("screen_time_f", 4), band_cols)))
}

# Titles and captions of the six d3 pattern cards; used by app.R and the static report so they cannot drift.
pattern_cards <- list(
  list(id = "pat-contour", title = "Density contours (d3-contour)", cap = "Where respondents concentrate: the density sharpens live and stars mark the peaks (typical profiles). Click \"density of\" to see only short or only rested sleepers, \"rings\" for more or fewer levels. Hover a ring for its respondent count, double-click it to select them everywhere, wheel for smoothing."),
  list(id = "pat-voronoi", title = "Voronoi cells (d3-delaunay)", cap = "Dark edges are the Delaunay triangulation, coloured cells its dual, the Voronoi diagram; they form live, one respondent at a time. Hover as a new respondent, or switch to triangle mode to see a triangle's empty circumcircle. Colour cells by segment, sleep class or area (crowding). Double-click to add your own site, drag to move it. Ringed points are the most isolated."),
  list(id = "pat-quad", title = "Neighbour search (d3-quadtree)", cap = "The grey boxes are the quadtree: it splits space until each box holds a few respondents, building up live. Hover to search a radius: orange boxes were checked, every other box was skipped without looking inside. The brown ring is the single nearest respondent. Mouse wheel changes the radius; shift-click pins a circle (blue) so you can compare two neighbourhoods."),
  list(id = "pat-hull", title = "Segment hulls (d3-polygon)", cap = "The smallest outline around each segment, grown live. Hover a hull for its centre, area and how much it overlaps another segment; dashed inner outlines peel the hull layer by layer. Double-click a hull to select everyone inside it."),
  list(id = "pat-force", title = "Segment clusters (d3-force)", cap = "Respondents burst out of the centre into their segment. Each is linked to its k most similar respondents (click \"links\" to change k); dashed links cross segments, so they mark borderline cases. Hover or click a node to light up its neighbours, drag to pull (it stays put until double-clicked), and switch the layout to group purely by similarity. Node size = symptom score, dark ring = flagged anomaly."),
  list(id = "pat-chord", title = "Screen time and sleep flow (d3-chord)", cap = "Ribbon width = number of respondents linking a screen-time class to a sleep band; the ribbons grow in live. Hover a band or ribbon to isolate it and read its counts, click to pin it, double-click to select those respondents in every chart."))

# Density terrain: smoothed density of respondents over sleep hours (x) and symptom index (z); the peak is the typical profile.
# Respondents sit on the surface as dots so the brush still works. Positions are in scene units (x = 1 + hours, z = symptom).
terrain_view <- function(d, keep, tip, base) {
  xs <- seq(0, 11, length.out = 45); zs <- seq(.7, 5.3, length.out = 36); s <- d$sleep_hrs; y <- d$symptom
  bx <- .8; bz <- .4; n <- nrow(d)
  dens <- dnorm(outer(xs, s, "-") / bx) %*% t(dnorm(outer(zs, y, "-") / bz)) / (n * bx * bz)
  h <- dens / max(dens) * 8
  pal <- colorRampPalette(c("#e8f3f0", "#7fb5a9", "#007a63", "#e38b00"))(100)
  colr <- pal[1 + round(99 * h / 8)]
  ix <- sapply(s, function(v) which.min(abs(xs - v))); iz <- sapply(y, function(v) which.min(abs(zs - v)))
  set.seed(1)
  base$xlab <- as.character(0:11); base$xtitle <- "Sleep hours"; base$zlab <- as.character(1:5); base$ztitle <- "Symptom index"
  base$ytitle <- "Relative density"; base$zoom <- .75
  base$grid <- list(nx = length(xs), nz = length(zs), x = 1 + xs, z = zs, y = as.vector(t(h)), col = as.vector(t(matrix(colr, nrow(h)))))
  base$pts <- lapply(seq_len(n), function(i) list(x = 1 + s[i] + runif(1, -.15, .15), y = h[ix[i], iz[i]] + .25, z = y[i],
    col = seg_cols[as.integer(d$segment[i])], a = if (keep[i]) .95 else .1, s = .07, sh = "sphere", tip = tip[i],
    sleep = s[i], seg = as.integer(d$segment[i]) - 1L, id = d$id[i]))
  pk <- which(h == max(h), arr.ind = TRUE)[1, ]
  near <- abs(s - xs[pk[1]]) <= 1 & abs(y - zs[pk[2]]) <= .75
  msg <- sprintf("<b>Density terrain.</b> The peak sits at about %.1f h of sleep and a symptom index of %.1f: %d of %d respondents (%.0f%%) are within 1 h and 0.75 index points of it, so that is the typical profile. The slopes show how quickly answers thin out; dots high on a slope are ordinary, dots far from any hill are the anomalies in the Voronoi view.",
    xs[pk[1]], zs[pk[2]], sum(near), n, 100 * mean(near))
  list(scene = c(base, mode = "points", link = TRUE), legend = legend_html(seg_cols, seg_lv), finding = msg)
}

# Donut: slice angle = share of respondents, slice height = mean symptom index (taller = more symptoms).
donut_view <- function(d) {
  sl <- lapply(seq_along(seg_lv), function(k) { x <- d[d$segment == seg_lv[k], ]
    list(name = seg_lv[k], share = nrow(x) / nrow(d), n = nrow(x), h = if (nrow(x)) mean(x$symptom) else 0, col = seg_cols[k],
         tip = sprintf("<b>%s</b><br>%d respondents (%.0f%%)<br>mean symptom index %.2f<br>mean sleep %.1f h", seg_lv[k], nrow(x), 100 * nrow(x) / nrow(d),
                       if (nrow(x)) mean(x$symptom) else NA, if (nrow(x)) mean(x$sleep_hrs) else NA)) })
  hs <- vapply(sl, `[[`, 0, "h"); worst <- which.max(hs)
  msg <- sprintf("<b>Segment donut.</b> Slice width is the share of respondents, slice height the mean symptom index. %s has the highest symptom index (%.2f) and is %.0f%% of respondents; %s has the lowest (%.2f).",
    seg_lv[worst], hs[worst], 100 * sl[[worst]]$share, seg_lv[which.min(hs)], min(hs))
  list(scene = list(mode = "donut", slices = sl), legend = legend_html(seg_cols, seg_lv), finding = msg)
}

# Correlation towers: every pair of measures is a tower; up = positive, down = negative (Spearman rho).
corr_view <- function(d) {
  cm <- cor(d[num_vars], method = "spearman", use = "pairwise.complete.obs"); cm[is.na(cm)] <- 0
  nm <- c(screen_code = "Screen time", unlocks_log = "Unlocks (log)", late_code = "Late-night", sleep_hrs = "Sleep hrs", quality_time = "Quality time",
          eye_strain = "Eye strain", pain = "Pain", headache = "Headache", sleep_disrupt = "Sleep disrupt")[colnames(cm)]
  pal <- colorRampPalette(c("#2b6cb0", "#f2f2f2", "#d64541"))(101)
  cells <- list()
  for (i in seq_along(nm)) for (j in seq_along(nm)) if (i != j) cells[[length(cells) + 1]] <- list(x = i, z = j, h = cm[i, j], n = 0,
    lab = if (abs(cm[i, j]) >= .25) sprintf("%.2f", cm[i, j]) else "", col = pal[1 + round(100 * (max(-1, min(1, cm[i, j] / .6)) + 1) / 2)],   # colour range +-0.6 so moderate links are visible
    
    tip = sprintf("<b>%s and %s</b><br>Spearman rho %.2f", nm[i], nm[j], cm[i, j]))
  sl <- cm["sleep_hrs", -which(colnames(cm) == "sleep_hrs")]; o <- order(-abs(sl))[1:3]
  msg <- sprintf("<b>Correlation towers.</b> Red towers rise where two measures go up together, blue towers sink where one goes up as the other goes down; labels show |rho| of 0.25 or more. The strongest links with sleep hours are %s.",
    paste(sprintf("%s (%.2f)", tolower(nm[names(sl)[o]]), sl[o]), collapse = ", "))
  msg <- paste0(msg, sprintf(" Rule of thumb: |rho| under 0.1 is nothing, 0.1 to 0.3 weak, 0.3 to 0.5 moderate, above 0.5 strong; with %d respondents a link must be about +/-%.2f or more to stand out from chance.", nrow(d), 2 / sqrt(max(nrow(d), 4))))
  list(scene = list(mode = "bars", xlab = unname(nm), zlab = unname(nm), xtitle = "", ztitle = "", ytitle = "Spearman rho", ymax = 1, ystep = .5, neg = TRUE, zs = 1.15, zoom = .95, cells = cells),
       legend = legend_html(c("#2b6cb0", "#f2f2f2", "#d64541"), c("Negative", "None", "Positive")), finding = msg)
}

# Colours for the levels of a grouping variable: ordered groups are a blue ramp (light = low), age a purple ramp, the rest fixed.
level_cols <- function(var, k) {   # orange and teal are reserved for sleep class, red for reference planes, so groups use blues, purples and greys
  if (var %in% c("screen_time_f", "late_f", "routine_f")) colorRampPalette(c("#c6dbef", "#08306b"))(k)
  else if (var == "age") colorRampPalette(c("#dadaeb", "#54278f"))(k)
  else if (var == "gender") c("#2b6cb0", "#c2185b", "#9aa8a4")[seq_len(k)]
  else c("#6a51a3", "#9aa8a4")[seq_len(k)]
}

# 3D pie: slice angle = share of respondents, slice height = mean sleep hours.
pie_view <- function(d, var) {
  g <- d[[var]]; lv <- levels(g); cols <- level_cols(var, length(lv)); sl <- list()
  for (k in seq_along(lv)) { x <- d[!is.na(g) & g == lv[k], ]; if (!nrow(x)) next
    sl[[length(sl) + 1]] <- list(name = lv[k], share = nrow(x) / sum(!is.na(g)), n = nrow(x), h = mean(x$sleep_hrs), col = cols[k],
      tip = sprintf("<b>%s</b><br>%d respondents (%.0f%%)<br>mean sleep %.1f h<br>%.0f%% sleep under 7 h", lv[k], nrow(x), 100 * nrow(x) / sum(!is.na(g)), mean(x$sleep_hrs), 100 * mean(x$sleep_hrs < 7))) }
  hs <- vapply(sl, `[[`, 0, "h"); ns <- vapply(sl, `[[`, 0, "n"); ok <- ns >= 5
  msg <- if (sum(ok) >= 2) sprintf("<b>3D pie: %s.</b> Slice angle is the share of respondents, slice height the mean sleep in hours. Among groups of 5 or more, %s sleeps least (%.1f h, n=%d) and %s most (%.1f h, n=%d).",
    pie_vars[[var]], sl[ok][[which.min(hs[ok])]]$name, min(hs[ok]), ns[ok][which.min(hs[ok])], sl[ok][[which.max(hs[ok])]]$name, max(hs[ok]), ns[ok][which.max(hs[ok])])
    else sprintf("<b>3D pie: %s.</b> Too few respondents in these groups to compare.", pie_vars[[var]])
  list(scene = list(mode = "donut", inner = 0, hscale = .5, slices = sl), legend = legend_html(cols[seq_along(lv)][lv %in% vapply(sl, `[[`, "", "name")], vapply(sl, function(s) sprintf("%s (n=%d)", s$name, s$n), "")), finding = msg)
}

# Ribbons: one ribbon per group, its height = % of that group sleeping each number of hours (smoothed).
ribbon_view <- function(d, var) {
  g <- d[[var]]; lv <- levels(g); cols <- level_cols(var, length(lv)); xs <- seq(0, 11, length.out = 56)
  rb <- lapply(seq_along(lv), function(k) { s <- d$sleep_hrs[!is.na(g) & g == lv[k]]; n <- length(s)
    y <- if (n >= 3) 100 * rowMeans(dnorm(outer(xs, s, "-") / .7)) / .7 else rep(0, length(xs))
    list(name = sprintf("%s (n=%d)", lv[k], n), n = n, col = cols[k], x = 1 + xs, y = y,
         tip = if (n >= 3) sprintf("<b>%s</b><br>%d respondents<br>median sleep %.1f h<br>%.0f%% sleep under 7 h", lv[k], n, median(s), 100 * mean(s < 7)) else sprintf("<b>%s</b><br>only %d respondents: too few to draw", lv[k], n)) })
  ymax <- max(10, ceiling(max(vapply(rb, function(r) max(r$y), 0)) / 5) * 5)
  med <- vapply(seq_along(lv), function(k) { s <- d$sleep_hrs[!is.na(g) & g == lv[k]]; if (length(s) >= 5) median(s) else NA_real_ }, 0)
  msg <- if (sum(!is.na(med)) >= 2) sprintf("<b>Ribbons: %s.</b> Each ribbon is one group's sleep-hours distribution (height = %% of the group per hour). A ribbon peaking further left means shorter sleep: %s has the lowest median (%.1f h), %s the highest (%.1f h). Groups under 3 respondents are not drawn.",
      pie_vars[[var]], lv[which.min(med)], min(med, na.rm = TRUE), lv[which.max(med)], max(med, na.rm = TRUE)) else "Too few respondents per group to compare."
  list(scene = list(mode = "ribbons", xlab = as.character(0:11), zlab = vapply(rb, `[[`, "", "name"), xtitle = "Sleep hours", ztitle = pie_vars[[var]],
                    ytitle = "% of group per hour", ymax = ymax, ystep = ymax / 5, zs = 1.6, zoom = 1, ribbons = rb),
       legend = legend_html(cols, vapply(rb, `[[`, "", "name")), finding = msg)
}

band_lv <- c("Under 6 h", "6 to 7 h", "7 h or more"); band_cols <- c("#b35900", "#e38b00", "#007a63")   # same family as the sleep-class dots: darker orange = shortest sleep

# 3D bars: for each group, the % of its respondents in each sleep band (so groups of different size compare).
bars3d_view <- function(d, var) {
  g <- d[[var]]; lv <- levels(g); band <- cut(d$sleep_hrs, c(-Inf, 5.99, 6.99, Inf), labels = FALSE); cells <- list(); under6 <- rep(NA_real_, length(lv)); ns <- integer(length(lv))
  for (i in seq_along(lv)) { rows <- !is.na(g) & g == lv[i]; ns[i] <- sum(rows); if (!ns[i]) next
    for (b in 1:3) { n <- sum(rows & band == b); pct <- 100 * n / ns[i]
      cells[[length(cells) + 1]] <- list(x = 4 - b, z = i, h = pct,   # tall "7 h or more" bars sit at the back so they do not hide the short ones
         n = n, lab = if (n) sprintf("%.0f%%", pct) else "", col = band_cols[b],
        tip = sprintf("<b>%s</b>, sleep %s<br>%d of %d respondents (%.0f%%)", lv[i], tolower(band_lv[b]), n, ns[i], pct)) }
    under6[i] <- 100 * sum(rows & band == 1) / ns[i] }
  ok <- which(ns >= 5)
  msg <- if (length(ok) >= 2) sprintf("<b>3D bars: %s.</b> Each bar is the %% of a group's respondents in one sleep band. Among groups of 5 or more, %s has the largest share under 6 h (%.0f%%, n=%d) and %s the smallest (%.0f%%, n=%d).",
      pie_vars[[var]], lv[ok][which.max(under6[ok])], max(under6[ok]), ns[ok][which.max(under6[ok])], lv[ok][which.min(under6[ok])], min(under6[ok]), ns[ok][which.min(under6[ok])]) else "Too few respondents per group to compare."
  list(scene = list(mode = "bars", xlab = rev(band_lv), zlab = lv, xtitle = "Sleep", ztitle = pie_vars[[var]], ytitle = "% of group", ymax = 100, ystep = 20, zs = 1.6, zoom = 1.05, camx = 1.1, cells = cells),
       legend = legend_html(band_cols, band_lv), finding = msg)
}

# Stacked ribbons: one ribbon of "respondents per sleep hour", split into layers by group, so the layers add up to everyone.
stack_view <- function(d, var) {
  g <- d[[var]]; lv <- levels(g); cols <- level_cols(var, length(lv)); xs <- seq(0, 11, length.out = 56); lo <- rep(0, length(xs)); layers <- list()
  for (k in seq_along(lv)) { s <- d$sleep_hrs[!is.na(g) & g == lv[k]]; if (length(s) < 1) next
    y <- rowSums(dnorm(outer(xs, s, "-") / .7)) / .7   # respondents per hour
    layers[[length(layers) + 1]] <- list(name = sprintf("%s (n=%d)", lv[k], length(s)), n = length(s), col = cols[k], lo = lo, hi = lo + y,
      tip = sprintf("<b>%s</b><br>%d respondents<br>median sleep %.1f h", lv[k], length(s), median(s)))
    lo <- lo + y }
  i7 <- which.min(abs(xs - 7)); at7 <- vapply(layers, function(l) l$hi[i7] - l$lo[i7], 0)
  under6 <- vapply(seq_along(lv), function(k) { s <- d$sleep_hrs[!is.na(g) & g == lv[k]]; if (length(s) >= 5) mean(s < 6) else NA_real_ }, 0)
  msg <- sprintf("<b>Stacked ribbons: %s.</b> The ribbon's height is the number of respondents at each sleep length, and the coloured layers show who they are. At 7 h, %s is the largest layer (%.0f%% of the people there).%s",
    pie_vars[[var]], sub(" \\(n=.*", "", layers[[which.max(at7)]]$name), 100 * max(at7) / sum(at7),
    if (sum(!is.na(under6)) >= 2) sprintf(" Among groups of 5 or more, %s has the highest share sleeping under 6 h (%.0f%%).", lv[which.max(under6)], 100 * max(under6, na.rm = TRUE)) else "")
  ymax <- max(5, ceiling(max(lo) / 5) * 5)
  list(scene = list(mode = "stack", xlab = as.character(0:11), zlab = list("All respondents"), xtitle = "Sleep hours", ztitle = "", ytitle = "Respondents per hour",
                    ymax = ymax, ystep = ymax / 5, zs = 1.4, zoom = .85, stack = list(x = 1 + xs, layers = layers)),
       legend = legend_html(cols[seq_along(lv)][lv %in% sub(" \\(n=.*", "", vapply(layers, `[[`, "", "name"))], vapply(layers, `[[`, "", "name")), finding = msg)
}

# Correlation surface: the whole Spearman matrix as one smooth shaded landscape (red hills = go up together, blue valleys = opposite).
corr_surface <- function(d) {
  cm <- cor(d[num_vars], method = "spearman", use = "pairwise.complete.obs"); cm[is.na(cm)] <- 0; k <- nrow(cm)
  nm <- c(screen_code = "Screen time", unlocks_log = "Unlocks (log)", late_code = "Late-night", sleep_hrs = "Sleep hrs", quality_time = "Quality time",
          eye_strain = "Eye strain", pain = "Pain", headache = "Headache", sleep_disrupt = "Sleep disrupt")[colnames(cm)]
  g <- seq(1, k, length.out = 4 * (k - 1) + 1); at <- function(v) { i <- min(floor(v), k - 1); list(i = i, t = v - i) }   # bilinear upsampling for a smooth surface
  Z <- outer(g, g, Vectorize(function(a, b) { p <- at(a); q <- at(b)
    (1 - p$t) * ((1 - q$t) * cm[p$i, q$i] + q$t * cm[p$i, q$i + 1]) + p$t * ((1 - q$t) * cm[p$i + 1, q$i] + q$t * cm[p$i + 1, q$i + 1]) }))
  pal <- colorRampPalette(c("#2b6cb0", "#f2f2f2", "#d64541"))(101)
  col <- pal[1 + round(100 * (pmax(-1, pmin(1, Z)) + 1) / 2)]
  sl <- cm["sleep_hrs", -which(colnames(cm) == "sleep_hrs")]; o <- order(-abs(sl))[1:3]
  list(scene = list(mode = "points", pts = list(), xlab = unname(nm), zlab = unname(nm), xtitle = "Question", ztitle = "Question", ytitle = "Spearman rho",
         ymax = 1, ystep = .5, neg = TRUE, zoom = .9, grid = list(nx = length(g), nz = length(g), x = g, z = g, y = as.vector(t(Z)), col = as.vector(t(matrix(col, nrow(Z)))))),
       legend = legend_html(c("#2b6cb0", "#f2f2f2", "#d64541"), c("Opposite (rho < 0)", "No link", "Together (rho > 0)")),
       note = sprintf("Red hills: two questions go up together; blue valleys: one rises as the other falls. Sleep hours is linked most with %s.",
                      paste(sprintf("%s (%.2f)", tolower(nm[names(sl)[o]]), sl[o]), collapse = ", ")),
       finding = sprintf("<b>Correlation surface.</b> Each point on the landscape is the rank correlation of one question (left) with another (front); the diagonal ridge is every question with itself (rho = 1). Red hills mean the two go up together, blue valleys mean one rises as the other falls. Sleep hours is linked most with %s.",
                         paste(sprintf("%s (%.2f)", tolower(nm[names(sl)[o]]), sl[o]), collapse = ", ")))
}
