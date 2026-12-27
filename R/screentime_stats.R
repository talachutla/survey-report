# Screen time / sleep survey: statistics and the tables shown in the report. Functions only.

f1  <- function(x, k = 1) formatC(x, format = "f", digits = k)
cnt <- function(x) { t <- table(x); paste(sprintf("%s: %d", names(t), t), collapse = "; ") }
skew <- function(x) { x <- x[!is.na(x)]; n <- length(x)   # adjusted Fisher-Pearson G1
  if (n < 3 || sd(x) == 0) return(NA_real_); n / ((n - 1) * (n - 2)) * sum(((x - mean(x)) / sd(x))^3) }
kurt <- function(x) { x <- x[!is.na(x)]; n <- length(x)   # excess kurtosis G2
  if (n < 4 || sd(x) == 0) return(NA_real_); z <- (x - mean(x)) / sd(x)
  n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4) - 3 * (n - 1)^2 / ((n - 2) * (n - 3)) }
shape <- function(g) ifelse(is.na(g), "n/a", trimws(paste(ifelse(abs(g) < .5, "roughly symmetric",
  ifelse(abs(g) < 1, "moderately skewed", "strongly skewed")), ifelse(abs(g) < .5, "", ifelse(g > 0, "right", "left")))))

# Prints the full test output to summary.txt (and the console); returns the fitted model and correlations.
write_summary <- function(d, file) {
  sink(file, split = TRUE); on.exit(sink())
  cat("== Rows:", nrow(d), " Missing per column ==\n")
  print(colSums(is.na(d[c("age", "gender", "screen_time", num_vars)])))
  cat("\n== Counts ==\n")
  for (v in c("age", "gender", "screen_time", "late_night", "sleep_routine", "meal_phone"))
    { cat("\n", v, "\n"); print(table(d[[v]], useNA = "ifany")) }
  cat("\n== Numeric summary ==\n"); print(summary(d[num_vars]))
  cat("\n== Mean sleep hours by screen time ==\n")
  print(aggregate(sleep_hrs ~ screen_time_f, d, function(x) c(n = length(x), mean = mean(x), sd = sd(x))))
  cat("\n== Spearman correlations (rho) ==\n")
  corr <- cor(d[num_vars], method = "spearman", use = "pairwise.complete.obs"); print(round(corr, 2))
  cat("\n== Tests (sleep hours) ==\n")   # rank-based: sleep and Likert answers are ordinal / skewed
  print(cor.test(d$screen_code, d$sleep_hrs, method = "spearman", exact = FALSE))
  print(cor.test(d$late_code, d$sleep_hrs, method = "spearman", exact = FALSE))
  print(kruskal.test(sleep_hrs ~ screen_time_f, d))
  print(wilcox.test(sleep_hrs ~ meal_phone, d, exact = FALSE))
  print(wilcox.test(sleep_hrs ~ gender, subset(d, gender %in% c("Male", "Female")), exact = FALSE))  # 1-person group left out
  cat("\n== Linear model: sleep_hrs ~ screen_code + late_code + unlocks_log (unlocks capped at", unlock_cap, "then logged) ==\n")
  fit <- lm(sleep_hrs ~ screen_code + late_code + unlocks_log, d); print(summary(fit))
  list(fit = fit, corr = corr)
}

rho_row <- function(d, a, b) {
  t <- cor.test(d[[a]], d[[b]], method = "spearman", exact = FALSE)
  data.frame(pair = paste(a, "vs", b), rho = round(unname(t$estimate), 2), p = signif(t$p.value, 2))
}
key_correlations <- function(d)
  rbind(rho_row(d, "screen_code", "sleep_hrs"), rho_row(d, "late_code", "sleep_hrs"), rho_row(d, "unlocks_log", "sleep_hrs"),
        rho_row(d, "late_code", "sleep_disrupt"), rho_row(d, "headache", "sleep_hrs"))

# ---- Stage 0: sample and coding rules ----
vsum <- function(x) if (is.numeric(x)) sprintf("mean %s (SD %s), range %g to %g", f1(mean(x, na.rm = TRUE)),
                                               f1(sd(x, na.rm = TRUE)), min(x, na.rm = TRUE), max(x, na.rm = TRUE)) else cnt(x)
vrow <- function(v, meaning, type, coding, x)
  data.frame(Variable = v, Meaning = meaning, Type = type, Coding = coding,
             `Valid n` = sum(!is.na(x)), Summary = vsum(x), check.names = FALSE)
sample_table <- function(d) {
  likert5 <- "1 = Strongly disagree/Never ... 5 = Strongly agree/Daily"
  rbind(
    vrow("age", "Age group", "Ordinal (5)", "Kept as ordered labels", d$age),
    vrow("gender", "Gender", "Nominal (3)", "Kept as labels", d$gender),
    vrow("screen_time", "Average daily total screen time", "Ordinal (4)", "screen_code: 1 = under 3 h ... 4 = over 8 h", d$screen_time_f),
    vrow("unlocks", "Average daily phone unlocks (free text)", "Count (parsed)", "Range = midpoint; 'N+' or 'More than N' = N; unreadable or over 1000 = missing", d$unlocks),
    vrow("unlocks_log", "Unlocks on the analysis scale", "Derived (log)", sprintf("log(min(unlocks, %d)): cap, then natural log", unlock_cap), d$unlocks_log),
    vrow("late_night", "Late-night screen behaviour", "Ordinal (5)", "late_code: 1 = Never ... 5 = Always", d$late_f),
    vrow("meal_phone", "Uses phone at meals", "Binary", "Yes / No", d$meal_f),
    vrow("sleep_routine", "Usual bedtime band", "Ordinal (4)", "bed_code: 1 = before 10pm ... 4 = after 3am", d$routine_f),
    vrow("sleep_hrs", "Sleep duration, hours per night", "Numeric", "As reported", d$sleep_hrs),
    vrow("quality_time", "Q14 phone reduces quality time", "Likert 1-5", likert5, d$quality_time),
    vrow("eye_strain", "Q18 eye strain", "Likert 1-5", likert5, d$eye_strain),
    vrow("pain", "Q19 neck/shoulder pain", "Likert 1-5", likert5, d$pain),
    vrow("headache", "Q20 headaches", "Likert 1-5", likert5, d$headache),
    vrow("sleep_disrupt", "Q21 sleep disruption", "Likert 1-5", likert5, d$sleep_disrupt),
    vrow("symptom", "Symptom index: mean of eye strain, pain, headaches", "Derived 1-5", "Average of three Likert items", d$symptom))
}

# ---- Stage 1: data-quality audit ----
num_in <- function(x) as.numeric(regmatches(x, gregexpr("[0-9]+", x))[[1]])
fence  <- function(x) { q <- quantile(x, c(.25, .75), na.rm = TRUE); i <- diff(q)
                        sum(x < q[1] - 1.5 * i | x > q[2] + 1.5 * i, na.rm = TRUE) }
audit_table <- function(raw, d) {
  big    <- sapply(raw$unlocks, function(s) any(num_in(s) > 1000), USE.NAMES = FALSE)
  no_num <- !grepl("[0-9]", raw$unlocks)
  ranges <- grepl("[0-9]+ *(-|to) *[0-9]+", raw$unlocks) & !big
  floors <- grepl("\\+|[Mm]ore", raw$unlocks) & !big & !no_num
  survey_cols <- setdiff(names(raw), c("screenshot", "unlocks"))
  data.frame(
    Check = c("Blank survey answers", "Screenshot link blank", "Unlocks: unreadable text", "Unlocks: over 1000",
              "Unlocks: ranges / 'N+' answers", "Outliers: sleep hours", "Outliers: unlocks (heavy right tail)",
              "Duplicate answer rows", "Values out of range", "Very small groups"),
    Finding = c(sprintf("%d blank cells", sum(is.na(raw[survey_cols]))),
                sprintf("%d row(s)", sum(is.na(raw$screenshot) | raw$screenshot == "")),
                sprintf("%d row(s), e.g. 'Idk', garbled text", sum(no_num)),
                sprintf("%d row(s), a date-corrupted value such as 44105", sum(big)),
                sprintf("%d ranges, %d 'N+' / 'More than N'", sum(ranges), sum(floors)),
                sprintf("%d beyond 1.5 x IQR (range %g to %g h)", fence(d$sleep_hrs), min(d$sleep_hrs), max(d$sleep_hrs)),
                sprintf("%d beyond 1.5 x IQR; %d above the %d cap (max %g); skewness %.2f raw", fence(d$unlocks), sum(d$unlocks > unlock_cap, na.rm = TRUE), unlock_cap, max(d$unlocks, na.rm = TRUE), skew(d$unlocks)),
                sprintf("%d (no respondent ID to tell them apart)", sum(duplicated(raw[setdiff(names(raw), "screenshot")]))),
                sprintf("%d Likert codes outside 1-5; %d sleep value(s) outside 2-14 h",
                        sum(unlist(d[likerts]) < 1 | unlist(d[likerts]) > 5, na.rm = TRUE), sum(d$sleep_hrs < 2 | d$sleep_hrs > 14)),
                sprintf("Gender 'Prefer not to say' n = %d; age 26-30 n = %d; age 30+ n = %d",
                        sum(d$gender == "Prefer not to say"), sum(d$age == "26 - 30 yrs"), sum(d$age == "30 and above"))),
    Action = c("None needed", "Not analysed; link dropped from clean file", "Set to missing", "Set to missing",
               "Midpoint / stated number (a floor, so true values may be higher)",
               "Kept and flagged: includes very low answers (see range)",
               sprintf("Kept and flagged. Capped at %d, then logged: skewness %.2f", unlock_cap, skew(d$unlocks_log)),
               "Kept and flagged", "Kept and flagged: a 1-2 h average night is implausible, so confirm with respondents if possible",
               "Shown, but left out of tests and not interpreted"),
    check.names = FALSE)
}
cleaning_rules <- c(
  "Likert answers: keep the leading digit (e.g. '4 - Agree' becomes 4).",
  "Ordered categories get integer codes in their natural order (screen_code, late_code, bed_code).",
  "Unlocks free text: ranges become the midpoint, 'N+' and 'More than N' become N, anything unreadable or over 1000 becomes missing.",
  "Unlocks have a heavy right tail, so for correlations, tables and the model they are capped at 500 and logged (flagged rows are kept).",
  "Missing values are dropped test by test (pairwise), never imputed.",
  "Outliers are flagged, not removed, unless the value is impossible or corrupted.",
  "Rank-based tests (Spearman, Kruskal-Wallis, Wilcoxon) are used because sleep and Likert answers are ordinal or skewed.")

# ---- Stage 2: distributions and group tables ----
distribution_table <- function(d) do.call(rbind, lapply(c("unlocks", num_vars), function(v) {
  x <- d[[v]]; q <- quantile(x, c(.25, .75), na.rm = TRUE)
  data.frame(Variable = v, n = sum(!is.na(x)), Mean = f1(mean(x, na.rm = TRUE), 2), SD = f1(sd(x, na.rm = TRUE), 2),
             Median = f1(median(x, na.rm = TRUE), 1), Q1 = f1(q[1], 1), Q3 = f1(q[2], 1), IQR = f1(q[2] - q[1], 1),
             Min = min(x, na.rm = TRUE), Max = max(x, na.rm = TRUE), Skewness = f1(skew(x), 2),
             `Excess kurtosis` = f1(kurt(x), 2), Shape = shape(skew(x)), check.names = FALSE)
}))
group_table <- function(d) {
  one <- function(g, label) do.call(rbind, lapply(levels(g), function(l) {
    x <- d$sleep_hrs[!is.na(g) & g == l]; n <- length(x)
    h <- if (n >= 5) qt(.975, n - 1) * sd(x) / sqrt(n) else NA   # n < 5: interval too wide to mean anything
    data.frame(Factor = label, Group = l, n = n, `Mean sleep (h)` = f1(mean(x), 2),
               `95% CI` = if (is.na(h)) "n too small" else sprintf("%.1f to %.1f", mean(x) - h, mean(x) + h),
               `Under 7 h` = sprintf("%.0f%%", 100 * mean(x < 7)), check.names = FALSE)
  }))
  rbind(one(d$age, "Age group"), one(d$gender, "Gender"), one(d$screen_time_f, "Screen time"),
        one(d$late_f, "Late-night use"), one(d$meal_f, "Phone at meals"), one(d$routine_f, "Bedtime"))
}

# One sentence per measure: is the mean a fair summary, and what is the shape?
reading <- function(x, name) {
  x <- x[!is.na(x)]; m <- mean(x); md <- median(x)
  gap <- if (abs(m - md) < .1 * sd(x)) "close, so the average is a fair summary"
         else if (m > md) "mean above median: a few high answers pull the average up"
         else "mean below median: a few low answers pull the average down"
  sprintf("%s: mean %.2f vs median %.2f (%s). Shape: %s (skewness %.2f).", name, m, md, gap, shape(skew(x)), skew(x))
}

# ---- Plain-English story (numbers computed; wording assumes the current direction of effects) ----
story_paragraphs <- function(d, fit) {
  r_late <- cor(d$late_code, d$sleep_hrs, method = "spearman")
  scr <- cor.test(d$screen_code, d$sleep_hrs, method = "spearman", exact = FALSE)
  cf <- coef(summary(fit))
  c(sprintf("<p><b>Main finding:</b> people who use their phone late at night more often sleep less (correlation %.2f). This is the clearest result in the data. In the model, each step up the late-night scale (Never to Always) goes with about %.1f fewer hours of sleep, even after allowing for total screen time.</p>",
            r_late, abs(cf["late_code", 1])),
    sprintf("<p><b>Total screen time</b> on its own does not show a reliable link to sleep (correlation %.2f, p = %.2f). <i>When</i> people use screens seems to matter more than <i>how long</i>.</p>",
            unname(scr$estimate), scr$p.value),
    sprintf("<p><b>Phone unlocks</b> (capped at %d and logged, because raw counts have a very long tail) show a link to shorter sleep: about %.1f fewer hours each time daily unlocks double. %s</p>",
            unlock_cap, abs(cf["unlocks_log", 1]) * log(2),
            if (cf["unlocks_log", 4] < .05) "This is statistically significant but small; treat it as a hint." else "This is not statistically significant."),
    "<p><b>Health complaints:</b> eye strain, neck/shoulder pain and headaches tend to occur together, and people with more headaches or pain also tend to sleep less.</p>",
    sprintf("<p><b>How much to trust this:</b> the three factors together explain only about %.0f%% of the differences in sleep, so most of what affects sleep is not captured here. The sample is small (%d), mostly male and under 25, and everything is self-reported. These are associations, not proof that screens cause poor sleep: people who sleep badly may simply be up late on their phones.</p>",
            100 * summary(fit)$r.squared, nrow(d)))
}
