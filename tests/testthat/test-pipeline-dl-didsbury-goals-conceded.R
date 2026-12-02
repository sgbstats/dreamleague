root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/didsbury-records.R")

test_that("conceded records count goalkeeper goals separately and retain ties", {
  daily <- data.frame(
    season = "2024-25", league = "didsbury",
    team = c("A", "A", "A", "B", "B", "C"),
    Date = as.Date(c("2024-08-02", "2024-08-05", "2024-08-05",
                     "2024-08-02", "2024-08-05", "2024-08-05")),
    position = c("GOALKEEPER", "GOALKEEPER", "FORWARD",
                 "GOALKEEPER", "GOALKEEPER", "FORWARD"),
    player = c("Club A", "Club A", "Player A", "Club B", "Club B", "Player C"),
    SBgoals = c(-3, -2, 20, -4, -1, 100)
  )
  daily$league[6] <- "original"
  coverage <- data.frame(season = "2024-25", start = as.Date("2024-08-01"),
                         end = as.Date("2024-08-08"), status = "complete")
  result <- subset(didsbury_records(daily, coverage), metric == "goals_conceded")
  expect_equal(nrow(result), 4L)
  expect_setequal(result$team, c("A", "B"))
  expect_true(all(result$value == 5))
  expect_equal(result$start_date[result$period == "7 days"],
               rep(as.Date("2024-08-01"), 2))
  expect_equal(result$start_date[result$period == "Friday to Monday"],
               rep(as.Date("2024-08-02"), 2))
})
