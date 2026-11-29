library(dplyr)
library(readr)

path <- function(name) file.path("data", "03_optimizer_input", name)
candidates <- read_csv(path("candidates_history.csv"), show_col_types = FALSE)
labels <- read_csv(path("labels_history.csv"), show_col_types = FALSE)

candidates |>
  arrange(desc(predicted_risk), store_uid) |>
  group_by(city, split, as_of) |>
  slice_head(n = 36L %/% 3L) |>
  ungroup() |>
  left_join(labels, by = join_by(event_id, city, split), relationship = "one-to-one") |>
  summarise(
    selected_records = n(),
    observed_positive = sum(observed_target_y),
    observed_precision = mean(observed_target_y),
    .by = c(city, split)
  ) |>
  arrange(city, split) |>
  print()
