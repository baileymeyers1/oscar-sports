required_columns <- c(
  "Id",
  "Season",
  "HomeTeam",
  "AwayTeam",
  "HomeScore",
  "AwayScore",
  "HomeMoneyline",
  "AwayMoneyline",
  "LineProvider"
)

validate_required_columns <- function(df, required = required_columns) {
  missing <- setdiff(required, names(df))
  list(valid = length(missing) == 0, missing = missing)
}

assert_required_columns <- function(df, required = required_columns) {
  res <- validate_required_columns(df, required)
  if (!res$valid) {
    stop(sprintf("Missing required columns: %s", paste(res$missing, collapse = ", ")), call. = FALSE)
  }
  df
}
