root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/didsbury-records.R")

test_that("seven-day ties keep earliest non-overlapping periods per metric and team", {
  records <- data.frame(
    metric = c(rep("goals", 5), "net", "goals"),
    period = c(rep("7 days", 6), "Friday to Monday"),
    team = c(rep("A", 4), "B", "A", "A"),
    start_date = as.Date(c("2024-01-08", "2024-01-01", "2024-01-07",
                           "2024-01-14", "2024-01-02", "2024-01-02", "2024-01-05"))
  )
  result <- remove_overlapping_records(records)
  expect_equal(sort(result$start_date[result$metric == "goals" &
                                        result$period == "7 days" & result$team == "A"]),
               as.Date(c("2024-01-01", "2024-01-08")))
  expect_true(any(result$team == "B"))
  expect_true(any(result$metric == "net"))
  expect_true(any(result$period == "Friday to Monday"))
})

test_that("generated records filter overlapping ties", {
  daily <- data.frame(
    season = "2024-25", league = "didsbury", team = "A",
    Date = as.Date("2024-08-03"), position = "FORWARD",
    player = "Player", SBgoals = 1
  )
  coverage <- data.frame(season = "2024-25", start = as.Date("2024-08-01"),
                         end = as.Date("2024-08-08"), status = "complete")
  result <- didsbury_records(daily, coverage)
  goals <- result[result$metric == "goals_scored" & result$period == "7 days", ]
  expect_equal(goals$start_date, as.Date("2024-08-01"))
})
