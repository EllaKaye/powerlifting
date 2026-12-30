use("readr", c("read_csv", "write_csv"))
library(ragg)

source("powerlifting_helpers.R")

# TODO: update date
date <- "2026-10-14"

# TODO: update start_date if needed
# To keep track of effect of menstrual cycle on lifts
start_date <- as.Date("2026-10-10")
cycle_day <- as.numeric(as.Date(date) - start_date) + 1

# TODO: update weight and maybe reps and note
# CHECK: only one of the three
# NOTE: WEEK 1: SQUAT AND BENCH
# fmt: skip
latest_lifts <- tibble::tribble(
  ~lift,        ~set,      ~reps, ~weight, ~note,
  "squat",      "bar",       10L, 20,      NA, 
  "squat",      "light",      8L, 35,      NA, 
  "squat",      "moderate_6", 6L, 45,      NA, 
  "squat",      "moderate_3", 3L, 55,      NA, 
  "squat",      "heavy_1",    3L, 60,      NA,
  "squat",      "heavy_2",    3L, NA,      NA,
  "squat",      "heavy_3",    3L, NA,      NA,
  "benchpress", "bar",       10L, 20,      NA, 
  "benchpress", "light",      8L, 25,      NA, 
  "benchpress", "moderate_6", 6L, 30,      NA, 
  "benchpress", "moderate_3", 3L, 35,      NA, 
  "benchpress", "heavy_1",    3L, 37.5,    NA,
  "benchpress", "heavy_2",    2L, 37.5,    NA,
  "benchpress", "heavy_3",    3L, 37,      NA
)

# NOTE: WEEK 2: BENCHPRESS AND DEADLIFT
# fmt: skip
latest_lifts <- tibble::tribble(
  ~lift,        ~set,      ~reps, ~weight, ~note,
  "benchpress", "bar",       10L, 15,      NA, 
  "benchpress", "light",      8L, 22.5,    NA, 
  "benchpress", "moderate_6", 6L, 30,      NA, 
  "benchpress", "moderate_3", 3L, 35,      NA, 
  "benchpress", "heavy_1",    1L, 40,      "failed 2nd rep",
  "benchpress", "heavy_2",    3L, 37.5,      NA,
  "benchpress", "heavy_3",    3L, 37.5,      NA,
  "deadlift",   "bar",       10L, 20,      "RDL", 
  "deadlift",   "light",      8L, 40,      NA, 
  "deadlift",   "moderate_6", 6L, 55,      NA, 
  "deadlift",   "moderate_3", 3L, 70,      NA, 
  "deadlift",   "heavy_1",    3L, 80,      NA,
  "deadlift",   "heavy_2",    3L, 80,      "weight fine but taking it a bit easier after failed bench",
  "deadlift",   "heavy_3",    3L, 80,      NA
)

# NOTE: WEEK 3: DEADLIFT AND SQUAT
# fmt: skip
latest_lifts <- tibble::tribble(
  ~lift,      ~set,      ~reps, ~weight, ~note,
  "deadlift", "bar",       10L, 20,      "RDL", 
  "deadlift", "light",      8L, 40,      NA, 
  "deadlift", "moderate_6", 6L, 55,      NA, 
  "deadlift", "moderate_3", 3L, 70,      NA, 
  "deadlift", "heavy_1",    3L, 85,      NA,
  "deadlift", "heavy_2",    3L, 85,      NA,
  "deadlift", "heavy_3",    8L, 90,      NA,
  "squat",    "bar",       10L, 20,      NA, 
  "squat",    "light",      8L, 35,      NA, 
  "squat",    "moderate_6", 6L, 42.5,    "worked well to drop a bit on earlier sets", 
  "squat",    "moderate_3", 3L, 52.5,    NA, 
  "squat",    "heavy_1",    3L, 60,      "missed depth on first rep",
  "squat",    "heavy_2",    3L, 60,      "hit depth",
  "squat",    "heavy_3",    3L, 60,      "hit depth - weight on heavies felt easy"
)

# combine with previous data
latest_data <- cbind(date = as.Date(date), latest_lifts, cycle_day = cycle_day)
previous_data <- read_csv("powerlifting_tracker.csv", col_types = "Dccidci")
lifting_data <- rbind(previous_data, latest_data)

# append latest data to csv
write_csv(latest_data, "powerlifting_tracker.csv", na = "", append = TRUE)

# one-time fix to change medium to moderate_6
# latest_data_csv <- read_csv("powerlifting_tracker.csv", col_types = "Dccidci")
# latest_data_csv |>
#   mutate(set = replace_when(set, set == "medium" ~ "moderate_6")) |>
#   write_csv("powerlifting_tracker.csv", na = "")

# create and save plot
plot_data <- prep_data_for_plot(lifting_data)
create_powerlifting_plot(plot_data)
save_powerlifting_plot() # a wrapper to ggsave

# git workflow
system(
  "git add powerlifting_workflow.R powerlifting_plot.png powerlifting_tracker.csv"
)
system(paste0('git commit -m "', date, '"'))
system("git push")

# check
usethis::browse_github()

# total weight
total_weight <- lifting_data |>
  filter(!(set %in% c("one_rep", "two_rep", "heavy_4"))) |>
  filter(!is.na(weight)) |>
  filter(date != as.Date("2024-11-14")) |> # PT session is different
  filter(date != as.Date("2024-12-11")) |> # PT session is different
  summarise(total = sum(reps * weight), .by = date)

total_weight |>
  arrange(desc(total))
