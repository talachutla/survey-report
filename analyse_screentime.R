# Screen time vs sleep. R does all the work: cleaning, statistics, every chart (PNG) and the HTML page.
# Run from the project root: Rscript analyse_screentime.R   ->   open output/screentime/report.html
# Needs readxl, ggplot2, patchwork. Functions live in R/screentime_*.R.

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

path <- "data/Screentime_sleep_dataset_with_dashboard.xlsx"
out  <- "output/screentime"
img  <- file.path(out, "img")
unlink(out, recursive = TRUE)                      # this script owns output/screentime; start clean
dir.create(img, recursive = TRUE)
dir.create(file.path(out, "js"))
invisible(file.copy(file.path("www", c("d3.min.js", "three.min.js", "OrbitControls.js", "link.js", "three_view.js", "patterns.js", "profilemap.js")), file.path(out, "js")))   # same scripts as the Shiny app

loaded <- load_screentime(path)
raw <- loaded$raw; d <- loaded$d
write.csv(clean_table(d), file.path(out, "clean_data.csv"), row.names = FALSE, na = "")

# Statistics (full text output goes to summary.txt)
res <- write_summary(d, file.path(out, "summary.txt"))

# Charts: every chart is a 3D scene built in R/screentime_charts3d.R and drawn in the page by three.js
views <- view_definitions(d)
c3_scene_of <- function(r) list(scene = r$scene, legend = r$legend, note = r$note)

measure_defs <- list(c("sleep_hrs", "Sleep hours per night", "0.5,10.5"), c("unlocks", "Phone unlocks per day (raw)", ""),
                     c("unlocks_log", "Phone unlocks, capped 500 then log", ""),
                     c("eye_strain", "Eye strain (1-5)", "0.5,5.5"), c("pain", "Neck/shoulder pain (1-5)", "0.5,5.5"),
                     c("headache", "Headaches (1-5)", "0.5,5.5"), c("sleep_disrupt", "Sleep disruption (1-5)", "0.5,5.5"),
                     c("quality_time", "Less quality time (1-5)", "0.5,5.5"))
dist_tab <- distribution_table(d)
measures <- lapply(measure_defs, function(m) list(var = m[1], label = m[2], reading = reading(d[[m[1]]], m[2]),
                                                  stats = html_table(dist_tab[dist_tab$Variable == m[1], ])))
dom_of <- function(m) if (nzchar(m[3])) as.numeric(strsplit(m[3], ",")[[1]]) else NULL
sk <- research_view(d, "skew")
c3sets <- list(
  overview = Filter(Negate(is.null), setNames(lapply(views, function(v) if (v$ok) { x <- d[v$rows, ]
    lapply(list("c3r-sleep" = c3_sleep_hist(x), "c3r-symptom" = c3_symptom_box(x), "c3r-bed" = c3_bed_scatter(x), "c3r-gender" = c3_gender_bars(x)), c3_scene_of) }), vapply(views, `[[`, "", "key"))),
  measure = setNames(lapply(measure_defs, function(m) { r <- c3_dist(d, m[1], m[2], dom_of(m)); list("c3r-dist" = c3_scene_of(r$hist), "c3r-distbox" = c3_scene_of(r$box)) }), vapply(measure_defs, `[[`, "", 1)),
  skew = list(x = list("c3r-skewref" = c3_scene_of(c3_skew_ref()), "c3r-skew" = list(scene = sk$scene, legend = sk$legend, note = gsub("<[^>]+>", "", sk$finding)))),
  groups = list(x = setNames(lapply(names(pie_vars), function(v) c3_scene_of(c3_group_box(d, v))), paste0("c3r-g-", names(pie_vars)))),
  more = list(x = list("c3r-compl" = c3_scene_of(c3_complaints(d)), "c3r-comp-age" = c3_scene_of(c3_count_bars(d$age, "Age group", "age")),
                       "c3r-comp-bed" = c3_scene_of(c3_count_bars(d$routine_f, "Usual bedtime", "routine_f")))),
  corr = list(x = list("c3r-corr" = c3_scene_of(c3_corr(d)), "c3r-corr-surf" = c3_scene_of(corr_surface(d)))))

# HTML: assembled from the R objects above
coefs <- data.frame(term = rownames(coef(summary(res$fit))), round(coef(summary(res$fit)), 4), row.names = NULL)
page <- build_showcase("Screen time and sleep", list(
  views = views, kpis = lapply(views, function(v) if (v$ok) kpi_cards(d[v$rows, ]) else ""),
  three = lapply(report_views(), function(rv) research_view(d, rv$view, var = if (is.null(rv$var)) "age" else rv$var)),
  three_labels = vapply(report_views(), `[[`, "", "label"),
  patterns = patterns_payload(d), pattern_tables = pattern_tables(d), profmap = profile_map(d), measures = measures, c3sets = c3sets, story = story_paragraphs(d, res$fit),
  key = key_correlations(d), stage0 = sample_table(d), audit = audit_table(raw, d), rules = cleaning_rules,
  dist = dist_tab, groups = group_table(d), fit = res$fit, coefs = coefs,
  unlocks_missing = sum(is.na(d$unlocks)), full_output = readLines(file.path(out, "summary.txt"))))
writeLines(page, file.path(out, "report.html"))
message("Done. Open ", file.path(out, "report.html"))
