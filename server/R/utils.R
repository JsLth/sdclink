"%except%" <- function(x, y) {
  if (inherits(try(x, silent = TRUE), "try-error")) y else x
}


shuffle_df <- function(df) {
  idx <- row.names(df)
  idx <- sample(idx, nrow(df))
  df[idx, , drop = FALSE]
}

read_rules <- function(path) {
  lines <- readLines(path, warn = FALSE)
  lines <- sub("(^|[[:space:]])#.*$", "", lines)
  lines <- lines[nzchar(trimws(lines))]

  out <- list()
  keys <- character()
  for (line in lines) {
    indent <- nchar(line) - nchar(sub("^ +", "", line))
    lvl <- indent %/% 2 + 1
    key <- trimws(sub(":.*$", "", line))
    val <- trimws(sub("^[^:]*:", "", line))
    keys <- c(keys[seq_len(lvl - 1)], key)

    if (!nzchar(val)) {
      out[[keys]] <- list()
    } else {
      num <- suppressWarnings(as.numeric(val))
      out[[keys]] <- if (is.na(num)) gsub("^[\"']|[\"']$", "", val) else num
    }
  }
  out
}
