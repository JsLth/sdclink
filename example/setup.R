# This script should be run by a server instance!

link <- function(x, y, x_id, y_id, id_type) {
  path <- "example/lookup.csv"
  lookup <- read.csv(path)
  
  id_type <- names(id)
  names(id) <- "pid"
  lookup <- lookup[vapply(
    names(lookup),
    startsWith,
    id_type,
    FUN.VALUE = logical(1)
  )]
  looked_up <- merge(id, lookup, by.x = "pid", by.y = paste0(id_type, "_a"))
}