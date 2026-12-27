# Central configuration for the report pipeline
config <- list(
  input_file = "data/sample.csv",
  output_dir = "output",
  report_title = "Statistical Report",
  response = "mpg",                      # numeric outcome variable
  predictors = c("wt", "hp", "cyl"),     # predictors for the regression model
  group_var = "cyl"                      # grouping variable for group summaries
)
