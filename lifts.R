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

# Round a target to the closest weight loadable from `plates` on the given bar
# (assuming an unlimited supply of each plate). Works for any plate set by
# computing every reachable per-side weight (in 0.25kg units) and picking the
# total nearest the target.
round_to_loadable <- function(
  target,
  bar = 20,
  plates = c(20, 15, 10, 5, 2.5, 2, 1.5, 1.25, 1)
) {
  if (target <= bar) {
    return(bar)
  }
  per_side <- (target - bar) / 2
  unit <- 0.25
  plate_units <- unique(round(plates / unit))
  plate_units <- plate_units[plate_units > 0]
  max_units <- ceiling(per_side / unit) + max(plate_units)

  # Unbounded knapsack: which per-side unit totals are reachable.
  reachable <- logical(max_units + 1L)
  reachable[1L] <- TRUE # index 1 == 0 units
  for (pu in plate_units) {
    for (u in pu:max_units) {
      if (reachable[u - pu + 1L]) {
        reachable[u + 1L] <- TRUE
      }
    }
  }

  reachable_total <- bar + 2 * (which(reachable) - 1L) * unit
  reachable_total[which.min(abs(reachable_total - target))]
}

plates_per_side <- function(
  total,
  bar = 20,
  plates = c(20, 15, 10, 5, 2.5, 2, 1.5, 1.25, 1)
) {
  if (total <= bar) {
    return(numeric(0))
  }
  available <- sort(plates, decreasing = TRUE)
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
  bar = 20,
  plates = c(20, 15, 10, 5, 2.5, 2, 1.5, 1.25, 1)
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
      w <- round_to_loadable(target * warm_up_pct[i], bar, plates)
      p <- format_plates(plates_per_side(w, bar, plates))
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
      w <- round_to_loadable(target * working_pct[i], bar, plates)
      p <- format_plates(plates_per_side(w, bar, plates))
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
comp_lifts(squat = 63, bench = 44, deadlift = 100, date = "2026-06-28")
