# Data loading and basic validation

load_data <- function(path) {
  if (!file.exists(path)) stop("Input file not found: ", path)
  df <- read.csv(path, stringsAsFactors = FALSE)
  if (nrow(df) == 0) stop("Input file has no rows: ", path)
  df
}

validate_columns <- function(df, cols) {
  missing <- setdiff(cols, names(df))
  if (length(missing) > 0) {
    stop("Missing columns in data: ", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}
