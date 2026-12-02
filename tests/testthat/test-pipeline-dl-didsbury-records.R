root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/didsbury-records.R")

test_that("rolling records sum games, preserve ties and count distinct scorers", {
  daily <- data.frame(
    season = "2024/25", league = "didsbury", team = c(rep("A", 5), "B", "C"),
    Date = as.Date(c("2024-08-02", "2024-08-03", "2024-08-05",
                     "2024-08-05", "2024-08-06", "2024-08-06", "2024-08-06")),
    position = c("FORWARD", "FORWARD", "MIDFIELDER", "GOALKEEPER",
                 "FORWARD", "FORWARD", "FORWARD"),
    player = c("One", "One", "Two", NA, "Three", "Other", "Ignored"),
    SBgoals = c(2, 1, 1, -2, 1, 5, 100),
    url = c("player_id=1", "player_id=1", "player_id=2", NA,
            "player_id=3", "player_id=4", "player_id=5")
  )
  daily$league[7] <- "original"
  coverage <- data.frame(season = "2024/25", start = as.Date("2024-08-01"),
                         end = as.Date("2024-08-08"), status = "complete")
  records <- didsbury_records(daily, coverage)
  seven <- subset(records, period == "7 days")
  expect_equal(unique(seven$value[seven$metric == "goals_scored"]), 5)
  expect_setequal(seven$team[seven$metric == "goals_scored"], c("A", "B"))
  expect_equal(unique(seven$value[seven$metric == "different_scorers"]), 3)
  weekend <- subset(records, period == "Friday to Monday")
  expect_equal(unique(weekend$value[weekend$metric == "net_score"]), 2)
  expect_equal(unique(weekend$value[weekend$metric == "goals_scored"]), 4)
  expect_equal(unique(weekend$value[weekend$metric == "different_scorers"]), 2)
  expect_true(all(weekend$start_date == as.Date("2024-08-02")))
  expect_false("end_date" %in% names(records))
  expect_equal(order(records$metric, records$period, records$team,
                     records$season, records$start_date), seq_len(nrow(records)))
})

test_that("completed periods stay inside season coverage and exclude incomplete seasons", {
  daily <- data.frame(season = c("A", "B"), league = "didsbury", team = "X",
                      Date = as.Date(c("2024-08-08", "2025-08-02")),
                      position = "FORWARD", player = "Player", SBgoals = c(1, 100))
  coverage <- data.frame(season = c("A", "B"),
                         start = as.Date(c("2024-08-01", "2025-08-01")),
                         end = as.Date(c("2024-08-08", "2025-08-08")),
                         status = c("complete", "excluded"))
  records <- didsbury_records(daily, coverage)
  expect_true(all(records$season == "A"))
  expect_true(all(records$start_date <= as.Date("2024-08-05")))
  expect_equal(max(records$value), 1)
  expect_error(didsbury_records(daily, transform(coverage, status = "excluded")),
               "No complete seasons")
})

test_that("a scorer is counted once across matches and team ownership changes", {
  daily <- data.frame(
    season = "2024/25", league = "didsbury",
    team = c("A", "A", "B"), Date = as.Date(c("2024-08-02", "2024-08-04", "2024-08-05")),
    position = "FORWARD", player = c("A Player", "A PLAYER", "A PLAYER"),
    url = "https://example.test/player?player_id=42", SBgoals = c(2, 1, 1)
  )
  result <- period_results(daily, "2024/25", as.Date("2024-08-02"),
                           as.Date("2024-08-08"), 7L)
  expect_equal(result$goals_scored[result$team == "A"], 3)
  expect_equal(result$different_scorers[result$team == "A"], 1)
  expect_equal(result$different_scorers[result$team == "B"], 1)
})
