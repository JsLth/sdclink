library(sf)
library(dplyr)
library(terra)
library(z22)
library(ffm)
library(httr2)
library(exactextractr)


gem <- bkg_admin(level = "gem", scale = "5000", sn_l == "10")
income <- request("https://prod-univ-paris-saclay.opens3r-tls.stockage.inrae.fr/10.57745/QRBINB/19355756670-17b8ffa74e57?response-content-disposition=attachment%3B%20filename%2A%3DUTF-8%27%27DEU_disp_inc_2015.tif&response-content-type=image%2Ftiff&X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Date=20261030T080104Z&X-Amz-SignedHeaders=host&X-Amz-Expires=14400&X-Amz-Credential=R3X5Q6G6KOZ7RCOJJ59K%2F20261030%2Fdataverse%2Fs3%2Faws4_request&X-Amz-Signature=422e798e4229f8d24c18bbe76087762f4018e850ea158e7965eaf624988b100d") |>
  req_perform(path = "income.tiff") |>
  _$body |>
  as.character() |>
  rast() |>
  project("EPSG:3035")
population <- z22_data("population", as = "raster")
sex <- z22_data("sex", year = 2011, res = "100m", as = "raster") |>
  resample(population)
age <- z22_data("age_avg", as = "raster")
marital <- z22_data("marital_status", as = "raster")
gem$income <- exact_extract(income, gem, "mean")

n_per_muni <- 20
pts <- gem |>
  rowwise() |>
  reframe({
    pts <- st_sample(geometry, size = n_per_muni)
    tibble(
      ags = ags,
      nuts = nuts,
      geometry = pts
    )
  }) |>
  ungroup() |>
  slice_sample(n = n_per_muni * nrow(gem)) |>
  st_as_sf()

pts$income <- (extract(income, pts, ID = FALSE)[[1]] / 12) + rnorm(nrow(pts), 0, 1000)
pts$income[is.na(pts$income)] <- sample(1:1000, size = sum(is.na(pts$income)), replace = TRUE)
income_brks <- c(
  -Inf, 200, 300, 400, 500, 625, 750, 875, 1000, 1125,
  1250, 1375, 1500, 1750, 2000, 2250, 2500, 2750, 3000,
  4000, 5000, 7500, Inf
)
pts$di02a <- cut(pts$income, breaks = income_brks, labels = 1:22)


pts$age <- extract(age, pts, ID = FALSE)[[1]] + rnorm(nrow(pts), 0, 2)
pts$age[is.na(pts$age)] <- sample(na.omit(pts$age), size = sum(is.na(pts$age)), replace = TRUE)
pts$age <- round(pts$age, 0)

sex_counts <- extract(sex, pts, ID = FALSE)[1:2]
rand_sex <- function(male, female) {
  total <- sum(male, female, na.rm = TRUE)
  if (is.na(total) || total == 0) return(sample(1:3, prob = c(0.495, 0.495, 0.01), 1))
  probs <- c(male, female, 0.01 * total)
  probs[is.na(probs)] <- 0
  sample(1:3, 1, prob = probs)
}
pts$sex <- mapply(rand_sex, sex_counts[,1], sex_counts[,2])

mar_counts <- extract(marital, pts, ID = FALSE)
choose_marstat <- function(mar) which.max(mar)
pts$mstat_raw <- apply(mar_counts, 1, choose_marstat)

map_marstat <- function(cat) {
  if (identical(cat, 2)) return(1)
  if (identical(cat, 3)) return(3)
  if (identical(cat, 4)) return(4)
  if (identical(cat, 1)) return(5)
  sample(1:5, 1)
}
pts$mstat <- sapply(pts$mstat_raw, map_marstat)
pts$mstat_raw <- NULL

gem$income_mean <- extract(income, gem, "mean", na.rm = TRUE, ID = FALSE)[[1]] / 12
mean_income <- gem |>
  select(ags, income_mean) |>
  st_drop_geometry()
pts <- pts |>
  left_join(mean_income, by = "ags")
pts$id01 <- with(pts, ifelse(
  income < 0.8 * income_mean, 1,
  ifelse(
    income < income_mean, 2,
    ifelse(income < 1.2 * income_mean, 3, 4)
  )
))
pts$income <- NULL
pts$income_mean <- NULL
pts <- st_drop_geometry(pts)

anon_id <- function(n = 7) {
  symbols <- c(0:9, letters, LETTERS)
  sam <- sample(symbols, size = n, replace = TRUE)
  paste(sam, collapse = "")
}

pid <- replicate(nrow(pts), anon_id())
pid <- sprintf("A%s", pid)
lookup <- data.frame(
  pid = pid,
  ags = pts$ags,
  nuts = pts$nuts
)

readr::write_csv(lookup, "lookup.csv")
readr::write_csv(mutate(pts, ags = anon_ags, nuts = anon_nuts), "anon_data.csv")
readr::write_csv(select(gem, ags, nuts, name = gen, income = income_mean), "example/context.csv")
