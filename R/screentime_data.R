# Screen time / sleep survey: constants, loading and cleaning. Functions only (main.R sources every R/*.R).

screen_lv  <- c("Less than 3 hours", "3-5 hours", "6 -8 hours", "More than 8 hours")
late_lv    <- c("Never", "Rarely", "Sometimes", "Frequently", "Always")
age_lv     <- c("less than 18", "18 - 20 yrs", "21 - 25 yrs", "26 - 30 yrs", "30 and above")
routine_lv <- c("Before 10pm", "Between 10pm to 12am", "Between 12 to 03am", "After 3am")
likerts    <- c("quality_time", "eye_strain", "pain", "headache", "sleep_disrupt")
unlock_cap <- 500   # unlocks above this are capped, then logged for the analysis (skewness 6.3 -> about 0)
num_vars   <- c("screen_code", "unlocks_log", "late_code", "sleep_hrs", likerts)

# Unlocks is free text: "50-70" -> midpoint, "More than 150"/"100+" -> the stated floor,
# anything else ("Idk") -> NA. Values >1000 are Excel-date corruption (e.g. 44105) -> NA.
parse_unlocks <- function(x) {
  sapply(x, function(s) {
    n <- as.numeric(regmatches(s, gregexpr("[0-9]+", s))[[1]])
    if (length(n) == 0 || any(n > 1000)) NA_real_ else mean(n)  # shortcut: floor, not true value, for "N+"
  }, USE.NAMES = FALSE)
}

# Returns list(raw = text as read, d = recoded data). Sheet1 cols A:O hold the survey; the rest is dashboard material.
load_screentime <- function(path) {
  if (!file.exists(path)) stop("Input file not found: ", path)
  raw <- as.data.frame(readxl::read_excel(path, sheet = "Sheet1", range = readxl::cell_cols("A:O"),
                                          col_types = "text"))
  stopifnot(ncol(raw) == 15, nrow(raw) > 0)
  names(raw) <- c("age", "gender", "screenshot", "screen_time", "unlocks", "purpose",
                  "late_night", "meal_phone", "sleep_routine", "sleep_hrs",
                  "quality_time", "eye_strain", "pain", "headache", "sleep_disrupt")
  stopifnot(all(raw$screen_time %in% screen_lv), all(raw$late_night %in% late_lv),
            all(raw$sleep_routine %in% routine_lv))

  d <- within(raw, {
    screen_time_f <- factor(screen_time, screen_lv, ordered = TRUE)
    screen_code   <- as.integer(screen_time_f)
    late_code     <- as.integer(factor(late_night, late_lv))
    late_f        <- factor(late_night, late_lv)
    age           <- factor(age, age_lv)
    unlocks       <- parse_unlocks(unlocks)
    sleep_hrs     <- as.numeric(sleep_hrs)
    meal_f        <- factor(ifelse(meal_phone == "Yes", "Yes", "No"), c("Yes", "No"))
    routine_f     <- factor(sleep_routine, routine_lv)
    bed_code      <- as.integer(routine_f)
    # Likert answers look like "4 - Agree": keep the leading digit
    for (v in likerts) assign(v, as.numeric(substr(get(v), 1, 1)))
    gender        <- factor(gender, c("Male", "Female", "Prefer not to say"))
  })
  d$meal_phone <- d$meal_f == "Yes"
  d$unlocks_log <- log(pmin(d$unlocks, unlock_cap))   # analysis scale; the raw count stays in d$unlocks
  d$symptom    <- rowMeans(d[c("eye_strain", "pain", "headache")])  # symptom index, 1-5
  # hover label and colour class for every plotted dot (id survives filtering)
  d$id    <- seq_len(nrow(d))
  d$short <- factor(ifelse(d$sleep_hrs < 7, "Under 7 h", "7 h or more"), c("Under 7 h", "7 h or more"))
  d$tip   <- sprintf("<b>Respondent #%d</b><br>%s, %s<br>Screen time: %s<br>Late-night use: %s<br>Bedtime: %s<br>Sleep: %.1f h<br>Unlocks/day: %s",
                     d$id, d$age, d$gender, d$screen_time, d$late_night, d$sleep_routine, d$sleep_hrs,
                     ifelse(is.na(d$unlocks), "n/a", format(round(d$unlocks))))
  list(raw = raw, d = add_research(d))
}

# One row per respondent, recoded; no screenshot links.
clean_table <- function(d) {
  data.frame(age = as.character(d$age), gender = as.character(d$gender), screen = d$screen_time,
             screen_code = d$screen_code, late = d$late_night, late_code = d$late_code,
             meal = as.character(d$meal_f), routine = d$sleep_routine, bed_code = d$bed_code,
             sleep = d$sleep_hrs, unlocks = d$unlocks, unlocks_log = d$unlocks_log, quality_time = d$quality_time, eye = d$eye_strain,
             pain = d$pain, headache = d$headache, sleep_disrupt = d$sleep_disrupt, symptom = d$symptom)
}

MIN_N <- 8   # below this, charts and statistics are not worth drawing
