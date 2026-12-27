# Patterns tables: typical profiles (k-means), a group finder, unusual people. Each row has a Select button that sets the shared brush (www/link.js).

sel_btn <- function(ids) sprintf("<button class='selbtn' data-ids='%s'>Select %d</button>", paste(ids, collapse = ","), length(ids))

profile_feats <- function(d) {
  f <- cbind(screen = d$screen_code, unlocks = d$unlocks_log, late = d$late_code, bed = d$bed_code, sleep = d$sleep_hrs, symptoms = d$symptom)
  f[is.na(f[, "unlocks"]), "unlocks"] <- median(f[, "unlocks"], na.rm = TRUE)
  scale(f[, apply(f, 2, sd) > 0, drop = FALSE])   # a filter can leave a measure constant; scaling it would give NaN and crash kmeans
}

profile_fit <- function(d, k = 4) {
  Z <- profile_feats(d); set.seed(1); km <- kmeans(Z, k, nstart = 50)
  o <- if ("sleep" %in% colnames(km$centers)) order(km$centers[, "sleep"]) else seq_len(k); cen <- km$centers[o, ]
  nm <- c(screen = "screen time", unlocks = "phone unlocks", late = "late-night use", bed = "late bedtime", sleep = "sleep", symptoms = "symptoms")
  lab <- vapply(1:k, function(i) { z <- cen[i, ]; t3 <- names(sort(abs(z), decreasing = TRUE))[1:3]
    sprintf("%d. %s", i, paste0(ifelse(z[t3] > 0, "high ", "low "), nm[t3], collapse = ", ")) }, "")
  list(cl = match(km$cluster, o), lab = lab, Z = Z)
}

profile_table <- function(d, k = 4) {
  p <- profile_fit(d, k); cl <- p$cl
  data.frame(Profile = p$lab, People = tabulate(cl, k), `Mean sleep (h)` = sprintf("%.1f", tapply(d$sleep_hrs, factor(cl, 1:k), mean)),
    `Under 7 h` = sprintf("%.0f%%", 100 * tapply(d$sleep_hrs < 7, factor(cl, 1:k), mean)),
    Highlight = vapply(1:k, function(i) sel_btn(d$id[cl == i]), ""), check.names = FALSE)
}

profile_cols <- c("#7b3fa0", "#2b6cb0", "#59a14f", "#8c6d31")   # purples/blues/greens: orange, teal and the segment reds stay reserved

# Flat map of respondents on the first two principal components, coloured by profile, ringed when unusual (Mahalanobis, 97.5% cut).
profile_map <- function(d) tryCatch(profile_map_(d), error = function(e) list(pts = list()))   # never let a small filtered sample end the session
profile_map_ <- function(d) {
  if (nrow(d) < 20) return(list(pts = list()))
  p <- profile_fit(d); pc <- prcomp(p$Z); md <- mahalanobis(p$Z, colMeans(p$Z), cov(p$Z)); far <- md > qchisq(.975, ncol(p$Z))
  list(pts = lapply(seq_len(nrow(d)), function(i) list(id = d$id[i], x = unname(pc$x[i, 1]), y = unname(pc$x[i, 2]), cl = p$cl[i] - 1L, odd = far[i] || d$flag[i] != flag_lv[4],
    tip = sprintf("<b>Respondent #%d</b><br>Profile %s<br>Sleep %.0f h, symptom index %.1f%s", d$id[i], p$lab[p$cl[i]], d$sleep_hrs[i], d$symptom[i], if (far[i] || d$flag[i] != flag_lv[4]) "<br><b>Unusual</b>" else ""))),
    labs = p$lab, cols = profile_cols, legend = legend_html(profile_cols, sprintf("%s (n=%d)", p$lab, tabulate(p$cl, 4))),
    xv = unname(100 * pc$sdev[1]^2 / sum(pc$sdev^2)), yv = unname(100 * pc$sdev[2]^2 / sum(pc$sdev^2)))
}

group_finder <- function(d, top = 8) {
  bin <- list("heavy screen time (6+ h)" = d$screen_code >= 3, "many unlocks (100+)" = !is.na(d$unlocks) & d$unlocks >= 100,
              "frequent late-night use" = d$late_code >= 4, "bedtime after midnight" = d$bed_code >= 3,
              "phone at meals" = d$meal_f == "Yes", "often has symptoms (3+)" = d$symptom >= 3)
  short <- d$sleep_hrs < 7; n <- nrow(d); res <- list()
  for (i in seq_along(bin)) for (j in c(NA, seq_along(bin))) {
    if (!is.na(j) && j <= i) next
    m <- if (is.na(j)) bin[[i]] else bin[[i]] & bin[[j]]; m[is.na(m)] <- FALSE; nn <- sum(m)
    if (nn < 10 || n - nn < 10) next
    a <- sum(short[m]); b <- sum(short[!m])
    res[[length(res) + 1]] <- list(g = paste(c(names(bin)[i], if (!is.na(j)) names(bin)[j]), collapse = " AND "), n = nn, s = a / nn, r = b / (n - nn),
      p = fisher.test(matrix(c(a, nn - a, b, n - nn - b), 2))$p.value, ids = d$id[m])
  }
  if (!length(res)) return(NULL)
  res <- res[order(vapply(res, `[[`, 0, "p"))][seq_len(min(top, length(res)))]
  data.frame(Group = vapply(res, `[[`, "", "g"), People = vapply(res, `[[`, 0L, "n"),
    `Sleep under 7 h` = sprintf("%.0f%%", 100 * vapply(res, `[[`, 0, "s")), `Everyone else` = sprintf("%.0f%%", 100 * vapply(res, `[[`, 0, "r")),
    `p (unadjusted)` = sprintf("%.3f", vapply(res, `[[`, 0, "p")), Highlight = vapply(res, function(x) sel_btn(x$ids), ""), check.names = FALSE)
}

unusual_table <- function(d) {
  Z <- profile_feats(d); md <- mahalanobis(Z, colMeans(Z), cov(Z)); far <- md > qchisq(.975, ncol(Z))
  x <- d[far | d$flag != flag_lv[4], ]; if (!nrow(x)) return(NULL)
  data.frame(Respondent = paste0("#", x$id), `Sleep (h)` = x$sleep_hrs, Unlocks = ifelse(is.na(x$unlocks), "missing", x$unlocks),
    Why = ifelse(x$flag != flag_lv[4], as.character(x$flag), "Unusual mix of answers (far from everyone, 97.5% cut)"), check.names = FALSE,
    Highlight = vapply(x$id, sel_btn, ""))
}

pattern_tables <- function(d) tryCatch(pattern_tables_(d), error = function(e) "<p class='note'>Not enough variation in this filtered group for profiles.</p>")
pattern_tables_ <- function(d) {
  if (nrow(d) < 20) return("<p class='note'>Profiles need at least 20 respondents.</p>")
  g <- group_finder(d); u <- unusual_table(d)
  paste0("<h4>Typical profiles</h4><p class='note'>k-means on screen time, unlocks, late-night use, bedtime, sleep and symptoms (4 groups, shortest sleepers first). Names describe the three strongest traits; they are descriptions, not diagnoses.</p>",
    html_table(profile_table(d)),
    "<h4>Group finder (exploratory)</h4><p class='note'>Every single trait and pair of six yes/no traits was tried, showing the 8 whose short-sleep rate differs most from everyone else. About 27 combinations were tried, so these p-values are optimistic.</p>",
    if (is.null(g)) "<p class='note'>No group has 10 or more people.</p>" else html_table(g),
    "<h4>Unusual people and odd values</h4><p class='note'>Flagged sleep or unlock values, plus people whose whole answer mix is far from everyone's. Kept in the data, never deleted.</p>",
    if (is.null(u)) "<p class='note'>None.</p>" else html_table(u))
}
