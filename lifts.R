library(cli)

lifts <- function(
  target,
  warm_up_pct = c(0.5, 0.6, 0.725, 0.825),
  lifts_pct = c(0.9, 0.95, 1)
) {
  warm_up_weights <- target * warm_up_pct
  lifts_weights <- target * lifts_pct
  warm_up_reps <- c("10", "5-8", "3-4", "1-2", "1")

  cli_h2("Warm-up")
  cli_text("{.strong Bar:} {warm_up_reps[1]} × 20kg")
  for (i in seq_along(warm_up_weights)) {
    cli_text(
      "{.strong {warm_up_pct[i] * 100}%:} {warm_up_reps[i + 1]} × {warm_up_weights[i]}kg"
    )
  }

  cli_h2("Working Sets")
  for (i in seq_along(lifts_weights)) {
    cli_text("{.strong {lifts_pct[i] * 100}%:} {lifts_weights[i]} kg")
  }

  invisible(list(warm_up = c(20, warm_up_weights), lifts = lifts_weights))
}

round_to_loadable <- function(target, bar = 20) {
  if (target <= bar) {
    return(bar)
  }
  per_side <- (target - bar) / 2
  if (per_side >= 3) {
    return(bar + 2 * round(per_side * 4) / 4)
  }
  # Below 3kg per side, only specific values are achievable
  achievable_ps <- c(0, 1, 1.25, 2, 2.25, 2.5, 3)
  achievable_total <- bar + 2 * achievable_ps
  achievable_total[which.min(abs(achievable_total - target))]
}

plates_per_side <- function(total, bar = 20) {
  if (total <= bar) {
    return(numeric(0))
  }
  available <- c(20, 15, 10, 5, 2.5, 2, 1.25, 1)
  target_units <- round((total - bar) / 2 * 4)
  plate_units <- round(available * 4)

  find_plates <- function(remaining, start_idx) {
    if (remaining == 0) {
      return(numeric(0))
    }
    if (remaining < 0 || start_idx > length(plate_units)) {
      return(NULL)
    }
    for (i in start_idx:length(plate_units)) {
      if (plate_units[i] <= remaining) {
        result <- find_plates(remaining - plate_units[i], i)
        if (!is.null(result)) return(c(available[i], result))
      }
    }
    NULL
  }

  find_plates(target_units, 1)
}

format_plates <- function(plates) {
  if (is.null(plates) || length(plates) == 0) {
    return("—")
  }
  paste(plates, collapse = " + ")
}

comp_lifts <- function(
  squat = NULL,
  bench = NULL,
  deadlift = NULL,
  date = NULL,
  warm_up_pct = c(0.5, 0.6, 0.725, 0.825),
  working_pct = c(0.9, 0.95, 1),
  warm_up_reps = c("10", "5-8", "3-4", "1-2", "1"),
  bar = 20
) {
  if (is.null(date)) {
    date <- as.character(Sys.Date())
  }
  file <- sprintf("comp-lift-plans/%s-comp-lift-plan.md", date)

  lifts <- Filter(
    Negate(is.null),
    list(
      Squat = squat,
      Bench = bench,
      Deadlift = deadlift
    )
  )
  if (length(lifts) == 0) {
    stop("Provide at least one lift target weight")
  }

  lines <- character()
  add <- function(line) lines <<- c(lines, line)

  add("# Competition Warm-up Plan")
  add("")
  add(sprintf("*%s*", date))
  add("")

  for (name in names(lifts)) {
    target <- lifts[[name]]
    add(sprintf("## %s (Target: %gkg)", name, target))
    add("")
    add("### Warm-up")
    add("")
    add("| Set | % | Weight | Reps | Plates per side |")
    add("|-----|---|--------|------|-----------------|")
    add(sprintf("| 1 | — | %gkg | %s | — |", bar, warm_up_reps[1]))

    for (i in seq_along(warm_up_pct)) {
      w <- round_to_loadable(target * warm_up_pct[i], bar)
      p <- format_plates(plates_per_side(w, bar))
      add(sprintf(
        "| %d | %g%% | %gkg | %s | %s |",
        i + 1,
        warm_up_pct[i] * 100,
        w,
        warm_up_reps[i + 1],
        p
      ))
    }

    add("")
    add("### Working Sets")
    add("")
    add("| Set | % | Weight | Plates per side |")
    add("|-----|---|--------|-----------------|")

    for (i in seq_along(working_pct)) {
      w <- round_to_loadable(target * working_pct[i], bar)
      p <- format_plates(plates_per_side(w, bar))
      add(sprintf("| %d | %g%% | %gkg | %s |", i, working_pct[i] * 100, w, p))
    }

    add("")
  }

  report <- paste(lines, collapse = "\n")
  writeLines(report, file)
  message("Report written to ", file)
  invisible(report)
}

# Interactive cli output for a single lift
lifts(72)
lifts(44)
lifts(100)

# Markdown report with plate breakdowns for all lifts
comp_lifts(squat = 72, bench = 44, deadlift = 100, date = "2026-06-28")
