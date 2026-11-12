link <- function(survey, context) {
  path <- "example/lookup.csv"
  lookup <- read.csv(path)
  
  id_type <- names(context)[1]
  pid <- survey[[1]]
  cid <- context[[1]]
  lookup <- lookup[c("pid", id_type)]

  looked_up <- merge(
    survey["pid"],
    lookup,
    by = "pid",
    all.x = TRUE,
    sort = FALSE
  )
  looked_up <- looked_up[c("pid", id_type)]

  missing <- is.na(looked_up[[id_type]])
  if (all(missing)) {
    safe_error("Could not link survey data. Did you provide valid PIDs?")
  }

  if (any(missing)) {
    safe_warning("Some linked identifiers are missing. Are all PIDs you provided valid?")
  }

  survey <- merge(survey, looked_up, by = "pid", all.x = TRUE, sort = FALSE)
  survey <- merge(survey, context, by = id_type, all.x = TRUE, sort = FALSE)
  survey[[id_type]] <- NULL

  if (!nrow(survey)) {
    safe_error("Output has zero rows.")
  }

  survey
}
