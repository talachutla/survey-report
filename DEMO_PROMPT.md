# Demo prompt: build the whole screen-time and sleep dashboard from the data sheet alone

Start a fresh project folder that contains only `data/Screentime_sleep_dataset_with_dashboard.xlsx`, open Claude Code in it, and paste everything inside the box below.

```
You are building a research dashboard for a survey of 117 people on screen time and sleep. The only input is
data/Screentime_sleep_dataset_with_dashboard.xlsx (Sheet1, columns A:O; ignore anything to the right of column O). Work autonomously
end to end and do not ask me questions: make sensible choices, state them in the README, and verify your own work as you go.

GOAL
A research person should be able to open one app, filter the survey, and see what the data says about screen time and sleep. Two
deliverables from the same code:
  1. A Shiny app (app.R) with live multi-select filters that every chart follows.
  2. A static report (Rscript analyse_screentime.R -> output/screentime/report.html) with the same charts, plain-English findings,
     data-quality tables and a regression.

ARCHITECTURE (strict)
- R does all the work: cleaning, statistics, and deciding every point, bar, colour, label, legend and sentence. The browser only draws
  what R sends. Charts are drawn with three.js (3D, shaded) and d3 (pattern charts). Download three.js r128 + OrbitControls and d3 v7
  into www/ so nothing needs the internet. Base R + readxl + shiny only; no ggplot2/plotly.
- Code layout: R/*.R holds functions only (data, stats, charts3d payload builders, research layer, html), www/*.js holds the browser
  code, app.R is the Shiny app, analyse_screentime.R builds the static report (copy www scripts to output/screentime/js).
- Follow the filters everywhere. Below 8 matching respondents show a message instead of charts.

STAGE 0-1: KNOW THE DATA, DATA QUALITY
- Inspect the sheet first. Columns: age group, gender, screenshot link (drop it), daily screen time, phone unlocks (free text), purpose
  (multi-select, not analysed), late-night phone use, phone at meals, usual bedtime, sleep hours, and five 1-5 answers (less quality
  time, eye strain, neck/shoulder pain, headaches, sleep disruption; answers look like "4 - Agree": keep the leading digit).
- Unlocks: ranges -> midpoint, "100+"/"More than 150" -> the stated number, unreadable ("Idk") or above 1000 (Excel date corruption) ->
  missing. Then cap at 500 and take the log (state the skewness before and after).
- Build an audit table (missing, implausible values such as 1 h of sleep, recodes) and a cleaning-rules list.
- Derived fields: symptom index = mean of eye strain, pain, headache; ordinal codes for screen time, late-night use, bedtime.
- Research segments = heavy use (6+ h screen time OR late-night use Frequently/Always) x short sleep (under 7 h): four segments.
- Anomaly flags from whole-sample fences: implausible sleep (<=2 or >=12 h), sleep outlier (1.5 x IQR), extreme unlocks (>500). Keep
  flagged rows, never delete.

STAGE 2: STATISTICS (base R)
Distribution table (mean, median, SD, quartiles, adjusted Fisher-Pearson skewness, excess kurtosis, shape label), group tables with 95%
intervals (only when n >= 5), Spearman correlations with p-values, Kruskal-Wallis / Wilcoxon where relevant, and a regression of sleep
hours on screen-time code, late-night code and log-unlocks. Write a plain-English "what the results mean" section whose numbers are
computed, not typed.

COLOUR AND LABEL RULES (use everywhere, show a legend on every chart)
- Dots are always sleep class: orange under 7 h, teal 7 h or more. Bars and boxes take their group's colour: ordered groups a light-to-dark
  blue ramp, age a purple ramp, gender/other fixed. Red is reserved for the 7 h reference plane. Mean = dark orange, median = green.
- Every axis has a title with units, categories show their n, bars show values, hover shows the respondent or group detail.

SHINY APP TABS (all follow the filters; KPI cards on top: respondents, mean sleep, % under 7 h, % screen 6+ h, % late-night often)
1. Overview: shaded 3D sleep-hours histogram (mean/median planes), symptom box plots by screen class with respondent dots, bedtime vs
   sleep scatter with trend line and 95% band, gender bars.
2. Distributions: measure dropdown, stat tiles (mean, median, SD, range, skewness, kurtosis), 3D histogram and 3D box plot.
3. 3D research: views Segments, Anomalies, Density terrain, Segment donut, Correlation towers, 3D pie / ribbons / 3D bars / stacked
   ribbons for any categorical variable, Skew, Hotspots. Each view has an R-written finding sentence and legend. Slice dropdown fades
   everyone outside one group. d3 brush on the 3D scene.
4. Patterns: six d3 charts of sleep hours vs symptom index: density contours (peaks, ring hover, smoothing wheel, show short/rested
   sleepers), Delaunay/Voronoi (live formation, cursor as a new respondent, triangle + empty circumcircle mode, add/drag your own
   sites, colour by segment/sleep/cell area), quadtree (live build, radius search showing which cells were checked, wheel radius,
   shift-click pin), convex hulls per segment (live growth, overlap %, nested layers), force layout (live formation, k-nearest links,
   hover/click/drag, segment vs similarity layout, colour modes + legend) and chord (screen time x sleep band, hover/click/select).
5. Sleep by group: six 3D box charts (age, gender, screen time, late-night, phone at meals, bedtime) with the 7 h plane, plus table.
6. Complaints and respondents: complaint averages with 95% rods; age and bedtime counts.
7. Correlations: 3D towers + key-correlation table.
8. Skewness explorer: pick a measure, transform (raw/sqrt/log/cap then log) and cap slider; verdict sentence and tiles; reference
   skew shapes with a "try a skewness" dial, click-to-set, match-my-data buttons, mean/median planes and a hide-references checkbox;
   brushable before/after histogram.
9. Data and quality: the stage 0/1 tables and cleaning rules.
- One shared brush: selections in the 3D scene, the Patterns charts and the skew histogram highlight the same respondents everywhere
  (link by respondent id). Charts only hold a WebGL context while on screen (cap about 12).

STATIC REPORT
Same charts embedded with their data (no server), with group and measure dropdowns, plus the story, tables, regression and a
clean_data.csv. Must work from output/screentime/ with its js/ folder.

QUALITY BAR
- Test every R function; run the app's server logic with shiny::testServer for each tab, including a filter that leaves too few people.
- If a headless browser is available, render each chart and look at it; fix overlapping labels, cropped charts and unreadable colours.
  If WebGL is unavailable, say so plainly instead of claiming the visuals are verified.
- Do not claim a feature works unless you ran it. Finish with a README (how to run, decisions, limits) and list anything you did not verify.
```

Notes for the demo
- Say "start with plan mode off" and let it run; expect it to take a while and many tool calls.
- It will need `install.packages(c("readxl", "shiny"))` and internet once, to download three.js and d3 into `www/`.
- Run the app with `Rscript -e 'shiny::runApp("app.R", port = 8766)'` and the report with `Rscript analyse_screentime.R`.
- A safer way to demo live: paste the prompt, then show the finished project from this session as the "result", and let the audience watch the first few stages (cleaning, audit table, first charts) being built.

---

# Short version (plain English, no technical terms)

```
I have a survey spreadsheet in the data folder about students' screen time and sleep (117 people). I am a researcher, not a programmer.
Please turn it into an interactive dashboard I can open in my browser, and a report file I can share. Choose the tools yourself, do all
the work without asking me questions, and tell me at the end, in simple steps, how to open each thing.

First check and clean the data: look at every column, fix messy answers (for example phone unlocks typed as text like "50-70" or
"100+"), flag odd values instead of deleting them, and show me a short table of what you found and changed.

Then build the dashboard so that:
- I can filter by age, gender, screen time, late-night phone use and phone at meals, and every chart updates instantly.
- Each chart is a shaded 3D chart I can rotate and hover over: sleep hours, symptoms by screen time, bedtime vs sleep, complaints,
  groups compared, correlations, and how skewed the data is (let me try different transformations and see the effect).
- Colours mean the same thing everywhere (for example orange dots = sleeps under 7 hours, teal = 7 or more), and every chart has a
  title, labelled axes, group sizes and a colour key.
- There is a section that finds patterns: typical profiles, unusual people, and groups such as "heavy phone users who sleep badly".
  Let me select a few people on one chart and see the same people highlighted on all the others.
- Plain-English sentences, with real numbers, say what each result means.

Also make a report file with the same charts, the statistics (averages, correlations, a simple model of sleep hours) and a short
written summary of the findings. Test everything yourself, and be honest about anything you could not check.
```

Tip: this short version leaves more choices to Claude, so the result will be similar in spirit but not identical to the dashboard from
this session. For the live demo, use the long version if you want the same dashboard; use this one to show how little a researcher
needs to say.
