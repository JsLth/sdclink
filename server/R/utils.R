"%except%" <- function(x, y) {
  if (inherits(try(x, silent = TRUE), "try-error")) y else x
}


shuffle_df <- function(df) {
  idx <- row.names(df)
  idx <- sample(idx, nrow(df))
  df[idx, , drop = FALSE]
}