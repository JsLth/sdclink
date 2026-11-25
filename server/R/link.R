link <- function(survey, context) {
  dims <- dim(context)
  sdc_log("Received context data with %s rows and %s columns.", dims[1], dims[2])

  if (nrow(survey) < 1000) {
    safe_error("Survey data required to include at least 1,000 rows.")
  }

  path <- get_file("lookup")
  lookup <- read.csv(path)

  id_type <- names(context)[1]
  sdc_log(sprintf("Linking by %s.", id_type))

  pid <- survey[[1]]
  cid <- context[[1]]
  lookup <- lookup[c("pid", id_type)]

  looked_up <- merge(
    survey,
    lookup,
    by = "pid",
    all.x = TRUE,
    sort = FALSE
  )

  missing <- is.na(looked_up[[id_type]])
  if (all(missing)) {
    safe_error("Could not link survey data. Did you provide valid PIDs?")
  }

  if (any(missing)) {
    safe_warning("Some linked identifiers are missing. Are all PIDs you provided valid?")
  }

  survey <- merge(looked_up, context, by = id_type, all.x = TRUE, sort = FALSE)
  survey[[id_type]] <- NULL

  if (!nrow(survey)) {
    safe_error("Output has zero rows.")
  }

  ctx_cols <- setdiff(names(context), id_type)
  shuffle_df(apply_sdc(survey, ctx_cols))
}


apply_sdc <- function(df, cols) {
  rules <- yaml::read_yaml(get_file(
    "rules",
    default = system.file("rules.yml", package = "sdclink.server")
  ))

  for (col in cols) {
    r <- rules$defaults
    own <- rules$columns[[col]]
    r[names(own)] <- own
    x <- df[[col]]

    if (is.numeric(x) && !is.integer(x)) {
      df[[col]] <- signif(x, r$digits)
    } else if (is.character(x) || is.factor(x)) {
      x <- as.character(x)
      n <- table(x)
      rare <- x %in% names(n)[n < r$min_n]
      x[rare] <- r$other
      df[[col]] <- x
      sdc_log("Collapsed %s rows in '%s'.", sum(rare), col)
    }
  }
  df
}
