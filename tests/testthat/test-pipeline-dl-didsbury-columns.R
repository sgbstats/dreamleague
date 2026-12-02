root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/didsbury-records.R")

test_that("records put value and start date immediately after team", {
  daily <- data.frame(season = "2024-25", league = "didsbury", team = "A",
                      Date = as.Date("2024-08-03"), position = "FORWARD",
                      player = "Player", SBgoals = 1)
  coverage <- data.frame(season = "2024-25", start = as.Date("2024-08-01"),
                         end = as.Date("2024-08-08"), status = "complete")
  expect_equal(names(didsbury_records(daily, coverage)),
               c("metric", "period", "team", "value", "start_date", "season"))
})
