# Statistical analysis functions (base R only)

# Descriptive statistics for all numeric columns
describe_numeric <- function(df) {
  nums <- df[sapply(df, is.numeric)]
  out <- t(sapply(nums, function(x) {
    c(n = sum(!is.na(x)), missing = sum(is.na(x)),
      mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
      min = min(x, na.rm = TRUE), median = median(x, na.rm = TRUE),
      max = max(x, na.rm = TRUE))
  }))
  data.frame(variable = rownames(out), round(out, 3), row.names = NULL)
}

# Mean/SD of the response by group
group_summary <- function(df, response, group_var) {
  agg <- aggregate(df[[response]], by = list(group = df[[group_var]]),
                   FUN = function(x) c(n = length(x), mean = mean(x), sd = sd(x)))
  res <- data.frame(group = agg$group, round(agg$x, 3))
  names(res)[1] <- group_var
  res
}

# Correlation matrix of numeric columns
correlation_matrix <- function(df) {
  round(cor(df[sapply(df, is.numeric)], use = "pairwise.complete.obs"), 3)
}

# Linear regression; returns model and tidy coefficient table
fit_model <- function(df, response, predictors) {
  f <- reformulate(predictors, response = response)
  model <- lm(f, data = df)
  coefs <- as.data.frame(summary(model)$coefficients)
  names(coefs) <- c("estimate", "std_error", "t_value", "p_value")
  coefs <- data.frame(term = rownames(coefs), round(coefs, 4), row.names = NULL)
  list(model = model, coefficients = coefs,
       r_squared = summary(model)$r.squared,
       adj_r_squared = summary(model)$adj.r.squared)
}

# One-way ANOVA of response across groups
group_anova <- function(df, response, group_var) {
  f <- as.formula(paste(response, "~ factor(", group_var, ")"))
  summary(aov(f, data = df))
}
