# Live screen time report with multi-select filters. R draws everything; the browser only shows it.
# Run from the project root:  Rscript -e 'shiny::runApp("app.R", port = 8765, launch.browser = TRUE)'
# Needs shiny, readxl, ggplot2, patchwork. Uses the same R/screentime_*.R functions as analyse_screentime.R.

library(shiny)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

loaded <- load_screentime("data/Screentime_sleep_dataset_with_dashboard.xlsx")
raw <- loaded$raw; all_d <- loaded$d

filters <- list(
  list(id = "age",    label = "Age group",      col = "age"),
  list(id = "gender", label = "Gender",         col = "gender"),
  list(id = "screen", label = "Screen time",    col = "screen_time_f"),
  list(id = "late",   label = "Late-night use", col = "late_f"),
  list(id = "meal",   label = "Phone at meals", col = "meal_f"))

measures <- c("Sleep hours per night" = "sleep_hrs", "Phone unlocks per day (raw)" = "unlocks",
              "Phone unlocks, capped 500 then log" = "unlocks_log", "Eye strain (1-5)" = "eye_strain",
              "Neck/shoulder pain (1-5)" = "pain", "Headaches (1-5)" = "headache",
              "Sleep disruption (1-5)" = "sleep_disrupt", "Less quality time (1-5)" = "quality_time")
domains <- list(sleep_hrs = c(.5, 10.5), eye_strain = c(.5, 5.5), pain = c(.5, 5.5), headache = c(.5, 5.5),
                sleep_disrupt = c(.5, 5.5), quality_time = c(.5, 5.5))

css <- "
body{background:#f7f3ec;color:#12302b}
h1{font-weight:700;margin:.2em 0 .1em}.kicker{color:#007a63;letter-spacing:.12em;text-transform:uppercase;font-size:.85em;font-weight:600;margin:14px 0 0}
.filterbar{background:#fff;border:1px solid #ddd6c6;border-radius:8px;padding:12px 14px 4px;margin:10px 0}
.frow{display:flex;flex-wrap:wrap;gap:12px}.frow>div{flex:1 1 180px;min-width:0}
.filterbar label{font-size:.8em;color:#4d6560;font-weight:600}
.selectize-input{border-color:#ddd6c6} .selectize-input .item{background:#c9e6e0!important;color:#12302b!important;border:1px solid #007a63!important;border-radius:999px!important;padding:1px 8px!important}
.selectize-input .item .remove{border-left:0!important;color:#007a63!important}
.kpis{display:grid;grid-template-columns:repeat(auto-fit,minmax(150px,1fr));gap:12px;margin:10px 0}
.kpi{background:#fff;border:1px solid #ddd6c6;border-radius:8px;padding:12px 14px}
.kpi .v{font-size:1.9em;font-weight:700;color:#007a63}.kpi .l{font-weight:600}.kpi .n{color:#4d6560;font-size:.85em}
.nav-tabs>li.active>a{color:#007a63!important;font-weight:600}
.note{color:#4d6560;font-size:.85em}
.callout{background:#e8f3f0;border-left:4px solid #007a63;border-radius:6px;padding:10px 14px;margin:10px 0;font-size:.95em}
.stats{display:grid;grid-template-columns:repeat(auto-fit,minmax(130px,1fr));gap:10px;margin:10px 0 14px}
.stat{background:#fff;border:1px solid #ddd6c6;border-radius:8px;padding:8px 12px}
.stat .l{color:#4d6560;font-size:.75em;text-transform:uppercase;letter-spacing:.06em;font-weight:600}
.stat .v{font-size:1.45em;font-weight:700;color:#12302b}.stat .n{color:#4d6560;font-size:.8em}
.stat.mean .v{color:#e38b00}.stat.median .v{color:#1b5e20}.stat.shape .v{color:#007a63}
table{border-collapse:collapse;width:100%;font-size:.82em} th,td{border:1px solid #ddd6c6;padding:4px 8px;text-align:left;vertical-align:top} th{background:#fff}
.tblwrap{overflow-x:auto} .selbtn{font-size:.9em;padding:1px 8px;border:1px solid #2b6cb0;background:#fff;color:#2b6cb0;border-radius:10px;cursor:pointer} .selbtn:hover{background:#2b6cb0;color:#fff}
#three3d,.c3{position:relative;background:#fff;border:1px solid #ddd6c6;border-radius:8px;overflow:hidden}
#three3d{height:620px}.c3{height:340px}
#three3d canvas,.c3 canvas{display:block;width:100%;height:100%}
#three3d::after,.c3::after{content:attr(data-msg);position:absolute;inset:0;display:flex;align-items:center;justify-content:center;color:#4d6560;pointer-events:none}
.legend3d{margin:8px 0;font-size:.85em}.dot{display:inline-block;width:11px;height:11px;border-radius:50%;margin:0 4px 0 12px;vertical-align:-1px}
.frow3{display:flex;gap:24px;align-items:flex-end;flex-wrap:wrap}
.pgrid{display:grid;grid-template-columns:repeat(auto-fit,minmax(560px,1fr));gap:14px;position:relative;margin-top:10px}
.pcard{background:#fff;border:1px solid #ddd6c6;border-radius:8px;padding:10px 12px}.pcard h4{margin:0 0 6px;color:#007a63}.pcard .legend3d{margin:6px 0 0}.pcard .legend3d .dot{margin-left:0;margin-right:4px}.pcard .legend3d{line-height:1.7}
.pcard svg{width:100%;height:auto;display:block}.pcard .cap{color:#4d6560;font-size:.82em;margin:4px 0 0}
.pcard text.ax{font-size:12.5px;fill:#4d6560}.pcard text.readout{font-size:12.5px;fill:#12302b;font-weight:600}
.ptip{position:absolute;display:none;pointer-events:none;background:#fff;border:1px solid #007a63;border-radius:6px;padding:6px 8px;font-size:12px;max-width:190px;z-index:5}
.brush3d{position:absolute;top:8px;left:8px;z-index:3;background:#fff;border:1px solid #007a63;color:#007a63;border-radius:6px;padding:3px 10px;font-size:12px;cursor:pointer}
.tip3d{position:absolute;pointer-events:none;background:#fff;border:1px solid #007a63;border-radius:6px;padding:6px 8px;font-size:12px;color:#12302b;max-width:190px}
"

c3card <- function(id, title, h = 340) div(class = "pcard", h4(title), div(id = id, class = "c3", style = sprintf("height:%dpx", h)), uiOutput(paste0(id, "_leg")))
pcard <- function(id, title, cap) div(class = "pcard", h4(title), tags$svg(id = id), p(class = "cap", cap))
ui <- fluidPage(
  tags$head(tags$style(HTML(css))),
  tags$p(class = "kicker", "Survey report"),
  h1("Screen time and sleep"),
  p(class = "note", "Pick one or more values in any box to filter; click the x on a value to remove it. An empty box means everyone."),
  div(class = "filterbar",
    div(class = "frow",
      lapply(filters, function(f) div(selectizeInput(
        f$id, f$label, choices = levels(all_d[[f$col]]), multiple = TRUE, width = "100%",
        options = list(placeholder = "All", plugins = list("remove_button"))))),
      div(style = "flex:0 0 auto", tags$label("\u00a0"), br(), actionButton("reset", "Clear all filters")))),
  textOutput("count"),
  uiOutput("kpis"),
  tabsetPanel(
    tabPanel("Overview", br(),
             p(class = "note", "Every chart is a shaded 3D scene: drag to rotate, scroll to zoom, hover for details. Dots are always sleep class (orange under 7 h, teal 7 h or more); bars and boxes take the colour of their group."),
             div(class = "pgrid", c3card("c3-sleep", "Sleep hours"), c3card("c3-symptom", "Symptoms by screen class"),
                 c3card("c3-bed", "Bedtime vs sleep"), c3card("c3-gender", "Respondents by gender")),
             p(class = "note", "Symptom index = mean of eye strain, neck/shoulder pain and headaches.")),
    tabPanel("Distributions", br(),
             selectInput("measure", "Measure", measures, width = "320px"),
             uiOutput("reading"), uiOutput("dist_stats"),
             div(class = "pgrid", c3card("c3-dist", "Histogram", 380), c3card("c3-distbox", "Box plot", 380))),
    tabPanel("3D research", br(),
             div(class = "frow3",
                 radioButtons("view3d", NULL, inline = TRUE, setNames(names(view_labels), view_labels)),
                 conditionalPanel("['pie', 'ribbon', 'bars3d', 'stack'].indexOf(input.view3d) >= 0", selectInput("var3d", "Variable", setNames(names(pie_vars), pie_vars), width = "200px")),
                 selectInput("slice", "Highlight a slice", slice_choices(all_d), width = "260px")),
             uiOutput("finding3d"), div(id = "three3d"), div(id = "sum3d", class = "callout"), uiOutput("legend3d"),
             p(class = "note", "Drag to rotate, scroll to zoom, hover a dot or bar. A slice fades everyone outside it on the dot views (segments, anomalies, terrain) and narrows the counts to that group on the pie, ribbon, bar, stacked ribbon, donut, correlation and skew views. Brush selections on the dot views are shared with the Patterns tab. Follows the filters."),
             tags$script(src = "d3.min.js"), tags$script(src = "three.min.js"), tags$script(src = "OrbitControls.js"), tags$script(src = "link.js"), tags$script(src = "three_view.js")),
    tabPanel("Patterns", br(),
             p(class = "note", "Six d3 views of the same respondents: sleep hours across, symptom index up (positions lightly jittered). Colours are the research segments. Drag a box on any chart (not the chord) to brush: every chart highlights the same respondents, and the selection is shared with the 3D research tab (dot views). Follows the filters."),
             uiOutput("seglegend"), div(id = "pat-sum", class = "callout"),
             div(id = "patterns", class = "pgrid", div(id = "pat-tip", class = "ptip"),
               lapply(pattern_cards, function(c) pcard(c$id, c$title, c$cap))),
             tags$script(src = "patterns.js"), tags$script(src = "profilemap.js"),
             div(class = "pgrid", div(class = "pcard", h4("Profile map: typical profiles and unusual people"), tags$svg(id = "profmap", style = "width:100%;max-width:900px;height:auto;aspect-ratio:900/420"), div(id = "profmap-leg"),
               p(class = "cap", "Each dot is a respondent placed by how similar their answers are. Colour = k-means profile; a black ring = unusual. Drag a box to select; the same people light up in every other chart."))),
             div(class = "tblwrap", htmlOutput("pat_tables"))),
    tabPanel("Sleep by group", br(),
             p(class = "note", "Sleep hours for each group. The red plane marks 7 h."),
             div(class = "pgrid", lapply(names(pie_vars), function(v) c3card(paste0("c3-g-", v), pie_vars[[v]], 400))),
             h4("Sleep hours by group"), div(class = "tblwrap", htmlOutput("group_tab"))),
    tabPanel("Complaints and respondents", br(),
             div(class = "pgrid", c3card("c3-compl", "Health complaints", 380), c3card("c3-comp-age", "Respondents by age group", 380), c3card("c3-comp-bed", "Usual bedtime", 380))),
    tabPanel("Correlations", br(), div(class = "pgrid", c3card("c3-corr", "Spearman correlations (towers)", 560), c3card("c3-corr-surf", "Correlation surface", 560)),
             div(class = "tblwrap", htmlOutput("key_tab"))),
    tabPanel("Skewness", br(),
             div(class = "frow3",
                 selectInput("skew_var", "Measure", measures[measures != "unlocks_log"], width = "260px"),
                 radioButtons("skew_tf", "Transform", inline = TRUE, setNames(names(tf_labels), tf_labels)),
                 conditionalPanel("input.skew_tf == 'caplog' && input.skew_var == 'unlocks'", sliderInput("skew_cap", "Cap values at", min = 50, max = 1000, value = 500, step = 25, width = "260px")),
                 conditionalPanel("input.skew_tf == 'caplog' && input.skew_var != 'unlocks'", p(class = "note", style = "max-width:260px", "The cap only changes phone unlocks (up to 1000 a day). Every other measure stays below 50, so there is nothing to cap: pick 'Phone unlocks per day (raw)' to use the slider."))),
             div(class = "frow3", sliderInput("skew_try", "Try a skewness (dial the grey curve)", min = -3, max = 3, value = 1.5, step = .1, width = "320px"),
                 actionButton("skew_match_raw", "Match my raw data"), actionButton("skew_match_tf", "Match transformed"),
                 checkboxInput("skew_refs", "Show reference shapes", TRUE)),
             uiOutput("skew_verdict"), uiOutput("skew_tiles"),
             div(class = "pgrid", c3card("c3-skewref", "What skew looks like, and where your data sits", 420), c3card("c3-skew", "Your data, before and after the transform", 420)),
             div(id = "sum-skew", class = "callout"),
             p(class = "note", "Follows the filters. Turn Brush on over the right-hand chart and drag a box over some bins: those respondents are selected in every other tab, and any selection made elsewhere lights up the bins that hold them. Skewness is the adjusted Fisher-Pearson G1: 0 = symmetric, above 0 = long tail of high values. The cap only matters for measures with values above it (phone unlocks).")),
    tabPanel("Data and quality", br(), h4("Know the data"), div(class = "tblwrap", htmlOutput("stage0")),
             h4("Data quality"), div(class = "tblwrap", htmlOutput("audit")),
             tags$ol(lapply(cleaning_rules, tags$li)))
  ))

server <- function(input, output, session) {
  d <- reactive({
    keep <- rep(TRUE, nrow(all_d))
    for (f in filters) { sel <- input[[f$id]]; if (length(sel)) keep <- keep & all_d[[f$col]] %in% sel }
    all_d[keep, ]
  })
  need_n <- function(x) validate(need(nrow(x) >= MIN_N,
    sprintf("Only %d respondents match these filters. Remove a filter to see charts (minimum %d).", nrow(x), MIN_N)))

  observeEvent(input$reset, for (f in filters) updateSelectizeInput(session, f$id, selected = character(0)))

  output$count <- renderText(sprintf("Showing %d of %d respondents", nrow(d()), nrow(all_d)))
  output$kpis  <- renderUI({ x <- d(); if (nrow(x) == 0) return(NULL); HTML(kpi_cards(x)) })

  # Charts: R builds each scene (and its colour key), three.js draws it. reg() sends the scene and fills the legend.
  reg <- function(id, build) {
    rx <- reactive({ x <- d(); if (nrow(x) < MIN_N) c3_none(nrow(x)) else build(x) })
    output[[paste0(id, "_leg")]] <- renderUI({ r <- rx(); HTML(paste0(r$legend, if (nzchar(r$note)) paste0("<p class='note'>", r$note, "</p>") else "")) })
    observe(session$sendCustomMessage("chart3", list(id = id, payload = rx()$scene)))
  }
  reg("c3-sleep", c3_sleep_hist); reg("c3-symptom", c3_symptom_box); reg("c3-bed", c3_bed_scatter); reg("c3-gender", c3_gender_bars)
  reg("c3-compl", c3_complaints); reg("c3-comp-age", function(x) c3_count_bars(x$age, "Age group", "age"))
  reg("c3-comp-bed", function(x) c3_count_bars(x$routine_f, "Usual bedtime", "routine_f")); reg("c3-corr", c3_corr); reg("c3-corr-surf", corr_surface)
  for (v in names(pie_vars)) local({ vv <- v; reg(paste0("c3-g-", vv), function(x) c3_group_box(x, vv)) })
  dist_rx <- reactive({ x <- d(); if (nrow(x) < MIN_N) NULL else c3_dist(x, input$measure, names(measures)[measures == input$measure], domains[[input$measure]]) })
  for (part in c("hist", "box")) local({ p <- part; id <- if (p == "hist") "c3-dist" else "c3-distbox"
    output[[paste0(id, "_leg")]] <- renderUI({ r <- dist_rx(); if (is.null(r)) return(NULL); HTML(paste0(r[[p]]$legend, "<p class='note'>", r[[p]]$note, "</p>")) })
    observe({ r <- dist_rx(); session$sendCustomMessage("chart3", list(id = id, payload = if (is.null(r)) c3_none(nrow(d()))$scene else r[[p]]$scene)) }) })
  skew_rx <- reactive({ x <- d(); if (nrow(x) < MIN_N) return(NULL)
    c3_skew_explore(x, input$skew_var, input$skew_tf, if (is.null(input$skew_cap)) 500 else input$skew_cap, names(measures)[measures == input$skew_var],
                    if (is.null(input$skew_try)) 1.5 else input$skew_try, is.null(input$skew_refs) || input$skew_refs) })
  clampS <- function(v) if (is.na(v)) 0 else round(max(-3, min(3, v)), 1)
  observeEvent(input[["c3-skewref_pick"]], updateSliderInput(session, "skew_try", value = input[["c3-skewref_pick"]]))   # clicked a reference shape
  observeEvent(input$skew_match_raw, { r <- skew_rx(); if (!is.null(r)) updateSliderInput(session, "skew_try", value = clampS(r$sk0)) })
  observeEvent(input$skew_match_tf, { r <- skew_rx(); if (!is.null(r)) updateSliderInput(session, "skew_try", value = clampS(r$sk1)) })
  observe({ r <- skew_rx(); none <- c3_none(nrow(d()))$scene
    session$sendCustomMessage("chart3", list(id = "c3-skewref", payload = if (is.null(r)) none else r$ref$scene))
    session$sendCustomMessage("chart3", list(id = "c3-skew", payload = if (is.null(r)) none else r$bars$scene)) })
  output[["c3-skewref_leg"]] <- renderUI({ r <- skew_rx(); if (is.null(r)) return(NULL); HTML(paste0(r$ref$legend, "<p class='note'>", r$ref$note, "</p>")) })
  output[["c3-skew_leg"]] <- renderUI({ r <- skew_rx(); if (is.null(r)) return(NULL); HTML(paste0(r$bars$legend, "<p class='note'>", r$bars$note, "</p>")) })
  output$skew_verdict <- renderUI({ x <- d(); need_n(x); div(class = "callout", skew_rx()$verdict) })
  output$skew_tiles <- renderUI({ x <- d(); need_n(x); HTML(skew_rx()$tiles) })

  output$reading    <- renderUI({ x <- d(); need_n(x)
    div(class = "callout", reading(x[[input$measure]], names(measures)[measures == input$measure])) })
  output$dist_stats <- renderUI({ x <- d(); need_n(x)
    t <- distribution_table(x); r <- t[t$Variable == input$measure, ]
    tile <- function(cls, l, v, n = "") div(class = paste("stat", cls), div(class = "l", l), div(class = "v", v), div(class = "n", n))
    div(class = "stats",
      tile("", "Respondents", r$n),
      tile("mean", "Mean", r$Mean, "orange line"),
      tile("median", "Median", r$Median, "dashed line"),
      tile("", "Spread (SD)", r$SD, paste("middle 50%:", r$Q1, "to", r$Q3)),
      tile("", "Range", paste(r$Min, "to", r$Max)),
      tile("shape", "Skewness", r$Skewness, r$Shape),
      tile("shape", "Excess kurtosis", r$`Excess kurtosis`, "0 = bell-like; above 0 = heavier tails"))
  })

  view3 <- reactive({ x <- d(); need_n(x); research_view(x, input$view3d, input$slice, input$var3d) })
  observe({   # R decides what is drawn; three.js only displays it
    x <- d()
    session$sendCustomMessage("scene3", if (nrow(x) < MIN_N)
      list(mode = "none", msg = sprintf("Only %d respondents match these filters (minimum %d).", nrow(x), MIN_N))
      else view3()$scene)
  })
  observe({ x <- d(); if (nrow(x) >= MIN_N) { session$sendCustomMessage("patterns", patterns_payload(x)); session$sendCustomMessage("profmap", profile_map(x)) } })
  output$seglegend <- renderUI(HTML(legend_html(seg_cols, seg_lv)))
  output$finding3d <- renderUI(div(class = "callout", HTML(view3()$finding)))
  output$legend3d  <- renderUI(HTML(view3()$legend))
  output$pat_tables <- renderUI({ x <- d(); need_n(x); HTML(pattern_tables(x)) })
  output$group_tab <- renderUI({ x <- d(); need_n(x); HTML(html_table(group_table(x))) })
  output$key_tab <- renderUI({ x <- d(); need_n(x); HTML(html_table(key_correlations(x))) })

  output$stage0 <- renderUI(HTML(html_table(sample_table(all_d))))
  output$audit  <- renderUI(HTML(html_table(audit_table(raw, all_d))))
}

shinyApp(ui, server)
