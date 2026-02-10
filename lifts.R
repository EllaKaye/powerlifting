library(cli)

# To plan warm-up and lifts for comp
lifts <- function(
  target,
  warm_up_pct = c(0.5, 0.6, 0.725, 0.825),
  lifts_pct = c(0.9, 0.95, 1)
) {
  warm_up_weights <- target * warm_up_pct
  lifts_weights <- target * lifts_pct

  # Rep ranges for warm-up sets
  warm_up_reps <- c("10", "5-8", "3-4", "1-2", "1")

  # Print warm-up sets
  cli_h2("Warm-up")
  cli_text("{.strong Bar:} {warm_up_reps[1]} × 20kg")
  for (i in seq_along(warm_up_weights)) {
    cli_text(
      "{.strong {warm_up_pct[i] * 100}%:} {warm_up_reps[i + 1]} × {warm_up_weights[i]}kg"
    )
  }

  # Print working sets
  cli_h2("Working Sets")
  for (i in seq_along(lifts_weights)) {
    cli_text("{.strong {lifts_pct[i] * 100}%:} {lifts_weights[i]} kg")
  }

  invisible(list(warm_up = c(20, warm_up_weights), lifts = lifts_weights))
}

# Squat
lifts(72)

# Benchpress
lifts(43.5)

# Deadlift
lifts(92)
