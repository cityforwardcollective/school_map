library(tidyverse)
library(wisconsink12)

x <- read_rds("data/internal/prepped_data_1.rda") |>
  ungroup()

# how VAM is converted to 100 pt scale
# i.e., average VAM of 3 = 66.0

map_dbl(1:5, function(i) {
  ((i * .19) + .09) * 100
})

# break into quintiles, recomputed each year from the
# current statewide growth scores (no hard-coded cut points)

quantile(x$sch_growth, probs = seq(0, 1, 0.2), na.rm = TRUE)

growth_cuts <- quantile(
  x$sch_growth,
  probs = seq(0.2, 0.8, 0.2),
  na.rm = TRUE
) |>
  unname() |>
  round(1)

growth_cuts

# recode based on quintiles

w_growth_rating <- x |>
  mutate(
    growth_rating = case_when(
      is.na(sch_growth) ~ "No Growth Rating",
      sch_growth <= growth_cuts[1] ~ "Well Below Average Growth",
      sch_growth <= growth_cuts[2] ~ "Below Average Growth",
      sch_growth <= growth_cuts[3] ~ "Average Growth",
      sch_growth <= growth_cuts[4] ~ "Above Average Growth",
      sch_growth <= 101 ~ "Well Above Average Growth",
      TRUE ~ "ERROR"
    ) |>
      factor(
        levels = c(
          "No Growth Rating",
          "Well Below Average Growth",
          "Below Average Growth",
          "Average Growth",
          "Above Average Growth",
          "Well Above Average Growth"
        )
      )
  ) |>
  arrange(overall_score)

count(w_growth_rating, growth_rating)

# The final csv is written by R/3_additional_campuses.R,
# which adds rows for schools with more than one campus.

saveRDS(w_growth_rating, "data/internal/prepped_data_2.rda")
