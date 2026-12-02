root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/didsbury-records-data.R")

test_that("reconstruction applies transfer dates to every match", {
  env <- new.env(parent = globalenv())
  sys.source("analysis/didsbury-records-data.R", env)
  env$dr_fetch_matches <- function(id, goalkeeper, year, cutoff) {
    data.frame(Date = as.Date(c("2024-08-01", "2024-08-02", "2024-08-05", "2024-08-06")),
               SBgoals = c(9, 1, 2, 9))
  }
  roster <- data.frame(team = "A", position = "FORWARD", player = "PLAYER",
                       club = "CLUB", bought2 = as.Date("2024-08-01"),
                       sold2 = as.Date("2024-08-05"), expected = 3, expected_apps = 2)
  ids <- list(players = data.frame(name = "PLAYER", id = "1", club = "CLUB"),
              clubs = data.frame(name = character(), id = character()))
  result <- env$dr_reconstruct(roster, ids, 2024L, as.Date("2025-06-30"))
  expect_equal(result$Date, as.Date(c("2024-08-02", "2024-08-05")))
  expect_equal(sum(result$SBgoals), 3)
  roster$expected_apps <- 3
  expect_error(env$dr_reconstruct(roster, ids, 2024L, as.Date("2025-06-30")),
               "appearance count differs")
  ids$players <- ids$players[FALSE, ]
  expect_error(env$dr_reconstruct(roster, ids, 2024L, as.Date("2025-06-30")),
               "unmatched or ambiguous")
})

test_that("current daily goalkeeper rows are restricted to ownership dates", {
  roster <- data.frame(team = "A", position = "GOALKEEPER", player = "CLUB",
                       bought2 = as.Date("2024-08-01"), sold2 = as.Date("2024-08-05"))
  daily <- data.frame(league = "didsbury", team = "A", position = "GOALKEEPER",
                      player = NA_character_, club = "CLUB",
                      Date = as.Date(c("2024-08-01", "2024-08-02", "2024-08-06")),
                      bought2 = as.Date("2024-08-01"), sold2 = as.Date("2024-08-05"),
                      SBgoals = c(-5, -1, -6))
  verified <- dr_bundle_daily_totals(list(daily = daily), roster, as.Date("2024-08-10"))
  expect_equal(verified$expected, -1)
  expect_equal(verified$expected_apps, 1)
})

test_that("excluded I ROBOT roster does not inherit the previous team", {
  roster <- dr_workbook("data/old/DreamLeague25-26.xlsx", 2025L)
  expect_false(any(roster$team == "ATLETICO DEC" & roster$player == "NICO O'REILLY"))
  expect_false(any(roster$team == "ATLETICO DEC" & roster$club == "OLDHAM" &
                     roster$position == "GOALKEEPER"))
})

test_that("2023-24 CASEMIGOS transfer uses the user-confirmed date", {
  roster <- dr_workbook("data/old/DreamLeague23-24.xlsx", 2023L)
  hendry <- roster[roster$team == "CASEMIGOS" & roster$player == "CALLUM HENDRY", ]
  nkunku <- roster[roster$team == "CASEMIGOS" & roster$player == "CHRISTOPHER NKUNKU", ]
  expect_equal(hendry$sold2, as.Date("2023-12-21"))
  expect_equal(nkunku$bought2, as.Date("2023-12-21"))
})
