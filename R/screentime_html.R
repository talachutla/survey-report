# Assembles the showcase page from R output (PNGs in img/, tables, text). Functions only.
# The page has no data and draws nothing: a small script switches between pre-rendered views.

img_tag <- function(file, alt) sprintf("<img src='img/%s' alt='%s' loading='lazy'>", basename(file), alt)
wrap    <- function(x) paste0("<div class='tblwrap'>", x, "</div>")
slug    <- function(...) tolower(gsub("[^A-Za-z0-9]+", "_", paste(..., sep = "_")))

kpi_cards <- function(d) {
  kpi <- function(label, value, note) sprintf(
    "<div class='kpi'><div class='v'>%s</div><div class='l'>%s</div><div class='n'>%s</div></div>", value, label, note)
  pct <- function(x) sprintf("%.0f%%", 100 * mean(x))
  paste0("<div class='kpis'>",
    kpi("Respondents", nrow(d), "in this view"),
    kpi("Average sleep", sprintf("%.1f h", mean(d$sleep_hrs)), "per night, self-reported"),
    kpi("Sleep under 7 h", pct(d$sleep_hrs < 7), "of this view"),
    kpi("Screen use 6+ h/day", pct(d$screen_code >= 3), "of this view"),
    kpi("Late-night use often", pct(d$late_code >= 4), "'Frequently' or 'Always'"), "</div>")
}

# Views to pre-render: everyone, then each single group (age, gender, screen time, late-night, phone at meals).
view_definitions <- function(d, min_n = 8) {
  dims <- list(list("Age group", "age"), list("Gender", "gender"), list("Screen time", "screen_time_f"),
               list("Late-night use", "late_f"), list("Phone at meals", "meal_f"))
  views <- list(list(key = "all", group = "Everyone", label = "All respondents", rows = rep(TRUE, nrow(d)), file = "four_views.png"))
  for (dm in dims) for (lv in levels(d[[dm[[2]]]])) {
    rows <- !is.na(d[[dm[[2]]]]) & d[[dm[[2]]]] == lv
    views[[length(views) + 1]] <- list(key = paste0(dm[[2]], "=", lv), group = dm[[1]], label = lv, rows = rows,
                                       file = paste0("four_views_", slug(dm[[2]], lv), ".png"))
  }
  views <- lapply(views, function(v) { v$n <- sum(v$rows); v$ok <- v$n >= min_n; v })
  views
}

select_options <- function(views) {
  groups <- unique(vapply(views, `[[`, "", "group")); out <- character()
  for (g in groups) {
    vs <- Filter(function(v) v$group == g, views)
    out <- c(out, sprintf("<optgroup label='%s'>", g), vapply(vs, function(v) sprintf(
      "<option value='%s'%s>%s (n=%d)%s</option>", v$key, if (v$ok) "" else " disabled", v$label, v$n,
      if (v$ok) "" else ", too few"), ""), "</optgroup>")
  }
  paste(out, collapse = "\n")
}

# JSON for a <script type='application/json'> block: '</' would end the tag early.
json_safe <- function(x) gsub("</", "<\\/", jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"), fixed = TRUE)

c3r_card <- function(id, title, height = 340) sprintf("<div class='pcard'><h4>%s</h4><div id='%s' class='c3' style='height:%dpx'></div><div id='%s_leg'></div></div>", title, id, height, id)
c3r_grid <- function(...) paste0("<div class='pgrid'>", paste0(c(...), collapse = ""), "</div>")

build_showcase <- function(title, p) {
  views <- p$views
  view_blocks <- vapply(seq_along(views), function(i) { v <- views[[i]]
    if (!v$ok) return("")
    sprintf("<div class='view' data-key='%s'%s>%s</div>", v$key, if (i == 1) "" else " hidden", p$kpis[[i]])
  }, "")
  measure_blocks <- vapply(seq_along(p$measures), function(i) { m <- p$measures[[i]]
    sprintf("<div class='measure' data-key='%s'%s><p>%s</p>%s</div>", m$var, if (i == 1) "" else " hidden", m$reading, wrap(m$stats))
  }, "")
  measure_opts <- paste(vapply(p$measures, function(m) sprintf("<option value='%s'>%s</option>", m$var, m$label), ""), collapse = "")

  body <- c(
    "<p class='kicker'>Survey report</p>", paste0("<h1>", title, "</h1>"),
    "<p class='sub'>Every number, table and chart on this page is produced by R (analyse_screentime.R). The page only displays them.</p>",
    "<nav class='nav'><a href='#overview'>Overview</a><a href='#story'>What it means</a><a href='#dist'>Distributions</a><a href='#groups'>Sleep by group</a><a href='#more'>Complaints and respondents</a><a href='#corr'>Correlations</a><a href='#three'>3D research</a><a href='#patterns-sec'>Patterns</a><a href='#s0'>0 Know the data</a><a href='#s1'>1 Data quality</a><a href='#s2'>2 Group tables</a><a href='#model'>Model</a></nav>",

    "<h2 id='overview'>Overview: four views on one page</h2>",
    "<p class='sub'>Each panel answers one question: how long, how healthy, how late, who. Pick a group to see the same four views for that group only. Every chart is a shaded 3D scene: drag to rotate, scroll to zoom, hover for details. Dots are always sleep class (orange under 7 h, teal 7 h or more); bars and boxes take the colour of their group.</p>",
    sprintf("<div class='ctl'><label>Show <select data-target='view' data-c3='overview'>%s</select></label></div>", select_options(views)),
    view_blocks,
    c3r_grid(c3r_card("c3r-sleep", "Sleep hours"), c3r_card("c3r-symptom", "Symptoms by screen class"), c3r_card("c3r-bed", "Bedtime vs sleep"), c3r_card("c3r-gender", "Respondents by gender")),
    "<p class='note'>Symptom index = mean of eye strain, neck/shoulder pain and headaches.</p>",

    "<h2 id='story'>What the results mean</h2>",
    paste0("<div class='card story'>", paste(p$story, collapse = "\n"), "</div>"),

    "<h2 id='dist'>Distributions: histogram, box plot, skewness</h2>",
    "<p class='sub'>Histogram with mean and median planes, and a box plot with every respondent as a dot. Skewness 0 = symmetric; positive = long tail of high values; negative = long tail of low values.</p>",
    sprintf("<div class='ctl'><label>Measure <select data-target='measure' data-c3='measure'>%s</select></label></div>", measure_opts),
    measure_blocks,
    c3r_grid(c3r_card("c3r-dist", "Histogram", 380), c3r_card("c3r-distbox", "Box plot", 380)),

    "<h3>Skewness: what it looks like, and what to do about a long tail</h3>",
    "<p class='note'>Unlocks have a heavy right tail (a few very high counts). Capping at 500 and taking the log makes them roughly bell-shaped, and that is the scale used for the correlations, tables and regression in this report.</p>",
    c3r_grid(c3r_card("c3r-skewref", "What skew looks like", 400), c3r_card("c3r-skew", "Our unlocks, before and after the cap and log", 400)),

    "<h2 id='groups'>Sleep hours by group</h2>",
    "<p class='note'>Wide spread or small n means a group's average is unreliable. The red plane marks 7 h.</p>",
    c3r_grid(vapply(names(pie_vars), function(v) c3r_card(paste0("c3r-g-", v), pie_vars[[v]], 400), "")),

    "<h2 id='more'>Health complaints and who answered</h2>",
    c3r_grid(c3r_card("c3r-compl", "Health complaints", 380), c3r_card("c3r-comp-age", "Respondents by age group", 380), c3r_card("c3r-comp-bed", "Usual bedtime", 380)),

    "<h2 id='corr'>Correlations</h2>",
    c3r_grid(c3r_card("c3r-corr", "Spearman correlations (towers)", 520), c3r_card("c3r-corr-surf", "Correlation surface", 520)),
    "<p class='note'>Scale -1 to +1: negative means more of one goes with less of the other. Under 0.1 negligible, 0.1-0.3 weak, 0.3-0.5 moderate.</p>",
    wrap(html_table(p$key)),

    "<h2 id='three'>3D research: segments, anomalies, skew, hotspots</h2>",
    "<p class='sub'>Drag to rotate, scroll to zoom, hover a dot or bar. Turn Brush on and drag a box to select; the selection is shared with the pattern charts below.</p>",
    sprintf("<div class='ctl'><label>View <select id='sel3d' data-target='v3'>%s</select></label></div>", paste0(sprintf("<option value='%s'>%s</option>", names(p$three), p$three_labels), collapse = "")),
    paste0("<div class='card story v3' data-key='", names(p$three), "'", c("", rep(" hidden", length(p$three) - 1)), ">", vapply(p$three, `[[`, "", "finding"), "</div>", collapse = "\n"),
    "<div id='three3d'></div><div id='sum3d' class='callout'></div>",
    paste0("<div class='v3' data-key='", names(p$three), "'", c("", rep(" hidden", length(p$three) - 1)), ">", vapply(p$three, `[[`, "", "legend"), "</div>", collapse = "\n"),

    "<h2 id='patterns-sec'>Patterns: six d3 views of the same respondents</h2>",
    "<p class='sub'>Sleep hours across, symptom index up (positions lightly jittered). Colours are the research segments. Drag a box on any chart except the chord to brush: every chart highlights the same respondents.</p>",
    "<div class='callout' id='pat-sum'></div>", legend_html(seg_cols, seg_lv),
    paste0("<div id='patterns' class='pgrid'><div id='pat-tip' class='ptip'></div>",
           paste0(vapply(pattern_cards, function(c) sprintf("<div class='pcard'><h4>%s</h4><svg id='%s'></svg><p class='cap'>%s</p></div>", c$title, c$id, c$cap), ""), collapse = ""), "</div>"),
    "<div class='pgrid'><div class='pcard'><h4>Profile map: typical profiles and unusual people</h4><svg id='profmap' style='width:100%;max-width:900px;height:auto;aspect-ratio:900/420'></svg><div id='profmap-leg'></div><p class='cap'>Each dot is a respondent placed by how similar their answers are (screen time, unlocks, late-night use, bedtime, sleep, symptoms). Colour = k-means profile; a black ring = unusual. Drag a box to select; the same people light up in every other chart.</p></div></div>",
    p$pattern_tables,
    sprintf("<script type='application/json' id='dataprof'>%s</script>", json_safe(p$profmap)),
    sprintf("<script type='application/json' id='data3d'>%s</script><script type='application/json' id='datapat'>%s</script>",
            json_safe(lapply(p$three, `[[`, "scene")), json_safe(p$patterns)),
    paste0(sprintf("<script type='application/json' id='c3-%s'>%s</script>", names(p$c3sets), vapply(p$c3sets, json_safe, "")), collapse = ""),
    paste0("<script src='js/", c("d3.min.js", "three.min.js", "OrbitControls.js", "link.js", "three_view.js", "patterns.js", "profilemap.js"), "'></script>", collapse = ""),
    "<script>try { var D3 = JSON.parse(document.getElementById('data3d').textContent), s3 = document.getElementById('sel3d'); s3.addEventListener('change', function () { scene3(D3[s3.value]); }); scene3(D3[s3.value]); patterns(JSON.parse(document.getElementById('datapat').textContent)); profmap(JSON.parse(document.getElementById('dataprof').textContent)); } catch (e) { document.getElementById('three3d').dataset.msg = '3D and pattern charts need WebGL and JavaScript'; }</script>",
    "<script>try { var C3 = {}; document.querySelectorAll('script[id^=c3-]').forEach(function (s) { C3[s.id.slice(3)] = JSON.parse(s.textContent); });
      var drawSet = function (set, key) { var o = C3[set][key]; if (!o) return; Object.keys(o).forEach(function (id) { chart3(id, o[id].scene); var lg = document.getElementById(id + '_leg'); if (lg) lg.innerHTML = o[id].legend + (o[id].note ? \"<p class='note'>\" + o[id].note + '</p>' : ''); }); };
      document.querySelectorAll('select[data-c3]').forEach(function (s) { s.addEventListener('change', function () { drawSet(s.dataset.c3, s.value); }); drawSet(s.dataset.c3, s.value); });
      ['skew', 'groups', 'more', 'corr'].forEach(function (k) { drawSet(k, 'x'); }); } catch (e) { console.error(e); }</script>",

    "<h2 id='s0'>0 &middot; Know the data</h2>", wrap(html_table(p$stage0)),
    "<p class='note'>Not analysed: the screenshot upload link (dropped from the clean file) and the multi-select 'purpose of screen usage' answer.</p>",

    "<h2 id='s1'>1 &middot; Data quality</h2>", wrap(html_table(p$audit)), "<h3>Cleaning rules</h3>",
    paste0("<ol>", paste0("<li>", p$rules, "</li>", collapse = ""), "</ol>"),
    "<p>Clean file: <a href='clean_data.csv'>clean_data.csv</a> (one row per respondent, recoded columns).</p>",

    "<h2 id='s2'>2 &middot; Exploratory tables</h2>", "<h3>Distributions</h3>", wrap(html_table(p$dist)),
    "<h3>Sleep hours by group</h3>",
    "<p class='note'>Intervals that overlap are not clearly different. Groups under 5 show no interval.</p>", wrap(html_table(p$groups)),

    paste0("<h2 id='model'>Regression: ", paste(deparse(formula(p$fit)), collapse = ""), "</h2>"),
    sprintf("<p>R&sup2; = %.3f, adjusted R&sup2; = %.3f</p>", summary(p$fit)$r.squared, summary(p$fit)$adj.r.squared),
    wrap(html_table(p$coefs)),

    "<h2>Data notes</h2>",
    sprintf("<p>Unlocks was free text; %d answers were unusable and are excluded from anything using it. Unlocks are capped at 500 and logged for the analysis. Ordinal answers are treated as numbers; no multiple-comparison correction.</p>", p$unlocks_missing),
    "<h2>Full output</h2>", paste0("<pre>", paste(gsub("<", "&lt;", p$full_output), collapse = "\n"), "</pre>"))

  # split on the placeholder instead of sub(): the body contains characters that sub() would treat as escapes
  parts <- strsplit(paste(readLines("R/showcase_template.html", warn = FALSE), collapse = "\n"), "__BODY__", fixed = TRUE)[[1]]
  paste0(sub("__TITLE__", title, parts[1], fixed = TRUE), paste(body, collapse = "\n"), parts[2])
}
