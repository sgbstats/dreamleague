period_results <- function(daily, season, start, end, days, friday_only = FALSE) {
  start <- as.Date(start)
  end <- as.Date(end)
  last_start <- end - (days - 1L)
  if (last_start < start) return(data.frame())
  starts <- seq(start, last_start, by = "day")
  if (friday_only) {
    starts <- starts[as.POSIXlt(starts)$wday == 5L]
  }
  if (length(starts) == 0L) return(data.frame())

  rows <- daily[!is.na(daily$season) & !is.na(daily$league) &
                  daily$season == season & tolower(daily$league) == "didsbury", , drop = FALSE]
  if (nrow(rows) == 0L) stop("No Didsbury daily data for ", season, call. = FALSE)
  if (anyNA(rows$Date) || anyNA(rows$SBgoals) || anyNA(rows$team) ||
      anyNA(rows$position)) {
    stop("Missing required daily values for ", season, call. = FALSE)
  }
  outfield <- rows$position != "GOALKEEPER"
  scoring_names <- trimws(as.character(rows$player[outfield & rows$SBgoals > 0]))
  if (any(rows$SBgoals[outfield] < 0) || any(rows$SBgoals[!outfield] > 0) ||
      anyNA(scoring_names) || any(!nzchar(scoring_names))) {
    stop("Invalid daily goals or missing scorer for ", season, call. = FALSE)
  }

  results <- lapply(split(rows, rows$team), function(team_rows) {
    team_rows <- team_rows[order(team_rows$Date), , drop = FALSE]
    dates <- as.numeric(team_rows$Date)
    ends <- starts + days - 1L
    before <- findInterval(as.numeric(starts) - 1, dates)
    through <- findInterval(as.numeric(ends), dates)
    goals <- ifelse(team_rows$position == "GOALKEEPER", 0, team_rows$SBgoals)
    cumulative_goals <- c(0, cumsum(goals))
    cumulative_conceded <- c(0, cumsum(ifelse(team_rows$position == "GOALKEEPER",
                                              -team_rows$SBgoals, 0)))
    cumulative_net <- c(0, cumsum(team_rows$SBgoals))
    scorers <- toupper(trimws(as.character(team_rows$player)))
    if ("url" %in% names(team_rows)) {
      id <- sub(".*player_id=([0-9]+).*", "\\1", as.character(team_rows$url))
      has_id <- !is.na(team_rows$url) & grepl("player_id=[0-9]+", team_rows$url)
      scorers[has_id] <- paste0("id:", id[has_id])
    }
    scored <- goals > 0
    scorer_count <- vapply(seq_along(starts), function(i) {
      if (before[i] == through[i]) return(0L)
      idx <- seq.int(before[i] + 1L, through[i])
      length(unique(scorers[idx][scored[idx]]))
    }, integer(1))
    data.frame(
      season = season, team = team_rows$team[[1]],
      start_date = starts, end_date = ends,
      net_score = cumulative_net[through + 1L] - cumulative_net[before + 1L],
      goals_scored = cumulative_goals[through + 1L] - cumulative_goals[before + 1L],
      goals_conceded = cumulative_conceded[through + 1L] - cumulative_conceded[before + 1L],
      different_scorers = scorer_count
    )
  })
  do.call(rbind, results)
}

remove_overlapping_records <- function(records) {
  seven <- which(records$period == "7 days")
  groups <- split(seven, interaction(records$metric[seven], records$team[seven], drop = TRUE))
  keep <- rep(TRUE, nrow(records))
  for (group in groups) {
    group <- group[order(records$start_date[group])]
    last_start <- as.Date(NA)
    for (i in group) {
      if (!is.na(last_start) && records$start_date[i] < last_start + 7L) {
        keep[i] <- FALSE
      } else {
        last_start <- records$start_date[i]
      }
    }
  }
  records[keep, , drop = FALSE]
}

didsbury_records <- function(daily, coverage) {
  included <- coverage[coverage$status == "complete", , drop = FALSE]
  if (nrow(included) == 0L) stop("No complete seasons available", call. = FALSE)
  periods <- list()
  for (i in seq_len(nrow(included))) {
    season <- as.character(included$season[i])
    start <- included$start[i]
    end <- included$end[i]
    for (period in c("7 days", "Friday to Monday")) {
      result <- period_results(daily, season, start, end,
                               if (period == "7 days") 7L else 4L,
                               friday_only = period != "7 days")
      if (nrow(result) > 0L) {
        result$period <- period
        periods[[length(periods) + 1L]] <- result
      }
    }
  }
  if (length(periods) == 0L) stop("No complete periods available", call. = FALSE)
  periods <- do.call(rbind, periods)
  metrics <- c("net_score", "goals_scored", "goals_conceded", "different_scorers")
  records <- lapply(c("7 days", "Friday to Monday"), function(period) {
    p <- periods[periods$period == period, , drop = FALSE]
    if (nrow(p) == 0L) stop("No complete ", period, " periods available", call. = FALSE)
    do.call(rbind, lapply(metrics, function(metric) {
      best <- p[p[[metric]] == max(p[[metric]]), , drop = FALSE]
      data.frame(metric = metric, period = period, team = best$team,
                 value = best[[metric]], start_date = best$start_date,
                 season = best$season)
    }))
  })
  records <- do.call(rbind, records)
  records <- records[order(records$metric, records$period, records$team,
                           records$season, records$start_date), , drop = FALSE]
  records <- remove_overlapping_records(records)
  rownames(records) <- NULL
  records
}

if (sys.nframe() == 0L) {
  source("analysis/didsbury-records-data.R")
  data <- didsbury_records_data()
  print(data$coverage, row.names = FALSE)
  records <- didsbury_records(data$daily, data$coverage)
  write.csv(records, "analysis/didsbury-records.csv", row.names = FALSE, na = "")
  print(records, row.names = FALSE)
}
