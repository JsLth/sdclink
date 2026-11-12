"%except%" <- function(x, y) {
  if (inherits(try(x, silent = TRUE), "try-error")) y else x
}


with_connection <- function(con, code) {
  force(con)
  on.exit({
    for (connection in con) {
      close(connection)
    }
  })

  eval(substitute(code), envir = con, enclos = parent.frame())
}


shuffle_df <- function(df) {
  idx <- row.names(df)
  idx <- sample(idx, nrow(df))
  df[idx, , drop = FALSE]
}