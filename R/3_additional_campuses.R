library(tidyverse)
library(tidygeocoder)

# Adds rows for schools with more than one campus.
#
# The state issues one report card per school, so every campus row
# carries the same report card data as its parent school. Only the
# id, name, grade band, address and coordinates differ.
#
# Campuses are listed by hand in data/additional_campuses.csv:
#   parent_dpi_true_id  the school's dpi_true_id
#   id_suffix           blank for the campus that keeps the parent id
#                       and the parent's address and coordinates;
#                       otherwise appended to the id (e.g. 8011_8127_HS)
#   school_name         campus-specific name
#   grade_band          grade band served at the campus
#   address             campus address
#   lat, long           optional; blank values are geocoded from address

x <- read_rds("data/internal/prepped_data_2.rda") |>
  ungroup()

campuses <- read_csv(
  "data/additional_campuses.csv",
  col_types = cols(
    .default = col_character(),
    lat = col_double(),
    long = col_double()
  )
)

# checks on the campus list

missing_parents <- setdiff(campuses$parent_dpi_true_id, x$dpi_true_id)

if (length(missing_parents) > 0) {
  stop(
    "Parent school not in this year's data: ",
    paste(missing_parents, collapse = ", ")
  )
}

primary_n <- campuses |>
  group_by(parent_dpi_true_id) |>
  summarise(n_primary = sum(is.na(id_suffix)))

if (any(primary_n$n_primary != 1)) {
  stop("Each school needs exactly one campus with a blank id_suffix.")
}

# geocode campuses without coordinates

needs_geo <- campuses |>
  filter(!is.na(id_suffix) & (is.na(lat) | is.na(long)))

if (nrow(needs_geo) > 0) {
  geo <- needs_geo |>
    select(parent_dpi_true_id, id_suffix, address) |>
    geocode(
      address = address,
      method = "arcgis",
      lat = geo_lat,
      long = geo_long
    ) |>
    select(-address)

  campuses <- campuses |>
    left_join(geo, by = c("parent_dpi_true_id", "id_suffix")) |>
    mutate(
      lat = coalesce(lat, geo_lat),
      long = coalesce(long, geo_long)
    ) |>
    select(-c(geo_lat, geo_long))
}

not_located <- campuses |>
  filter(!is.na(id_suffix) & (is.na(lat) | is.na(long)))

if (nrow(not_located) > 0) {
  stop(
    "Could not geocode: ",
    paste(not_located$address, collapse = "; "),
    ". Add lat and long to data/additional_campuses.csv."
  )
}

# check the geocoded points before they go on the map

campuses |>
  select(school_name, address, lat, long)

# build one row per campus from the parent school's row

campus_rows <- campuses |>
  rename(
    c_name = school_name,
    c_grade_band = grade_band,
    c_address = address,
    c_lat = lat,
    c_long = long
  ) |>
  left_join(x, by = c("parent_dpi_true_id" = "dpi_true_id")) |>
  mutate(
    dpi_true_id = if_else(
      is.na(id_suffix),
      parent_dpi_true_id,
      paste(parent_dpi_true_id, id_suffix, sep = "_")
    ),
    school_name = coalesce(c_name, as.character(school_name)),
    grade_band = coalesce(c_grade_band, as.character(grade_band)),
    address = if_else(is.na(id_suffix), address, c_address),
    lat = if_else(is.na(id_suffix), lat, c_lat),
    long = if_else(is.na(id_suffix), long, c_long)
  ) |>
  select(all_of(names(x)))

final <- x |>
  filter(!dpi_true_id %in% campuses$parent_dpi_true_id) |>
  mutate(
    school_name = as.character(school_name),
    grade_band = as.character(grade_band)
  ) |>
  bind_rows(campus_rows) |>
  arrange(overall_score)

# checks on the final table

stopifnot(
  !any(duplicated(final$dpi_true_id)),
  nrow(final) == nrow(x) + sum(!is.na(campuses$id_suffix))
)

final |>
  filter(str_detect(dpi_true_id, "^(8011_8127|0000_5710)")) |>
  select(dpi_true_id, school_name, grade_band, address, lat, long)

write_csv(final, "data/wisconsin_schools_data.csv")
