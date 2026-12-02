root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/never-signed-report.R")

test_that("candidates exclude players ever signed in either league", {
  stored <- data.frame(
    player_id = 1:4, player = c("ONE", "TWO", "THREE", "FOUR"), team_id = 10
  )
  dl <- data.frame(player = c("ONE", "TWO"), url = c(
    "https://example.test/player?player_id=1", NA
  ))
  expect_equal(never_signed_candidates(stored, dl, data.frame(team_id = 10))$player,
               c("THREE", "FOUR"))
})

test_that("goalkeepers exclude currently owned clubs and Huddersfield", {
  dl <- data.frame(
    league = "didsbury", position = "GOALKEEPER",
    bought2 = as.Date(c("2026-07-01", "2026-07-01")),
    sold2 = as.Date(c("2027-06-30", "2026-09-01")),
    url = c("https://example.test/team?team_id=1", "https://example.test/team?team_id=2")
  )
  clubs <- data.frame(team_id = 1:4, club = c("OWNED", "SOLD", "HUDDERSFIELD", "FREE"))
  expect_equal(available_goalkeeper_clubs(dl, clubs, as.Date("2026-11-12"))$club,
               c("SOLD", "FREE"))
  dl$url[1] <- NA
  expect_error(available_goalkeeper_clubs(dl, clubs, as.Date("2026-11-12")), "club ID")
})

test_that("goalkeeper totals use the correct side and count eligible competitions", {
  html <- paste(readLines("tests/testthat/fixtures/team_results.html", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  totals <- goalkeeper_conceded(html, 2598, as.Date("2026-08-01"))
  expect_equal(totals$goals, 2L)
  expect_equal(totals$apps, 1L)
  expect_error(goalkeeper_conceded("<html></html>", 2598, Sys.Date()), "No Soccerbase results")
})

test_that("scouting uses player and goalkeeper pages and surfaces retrieval errors", {
  env <- new.env(parent = globalenv())
  sys.source("analysis/never-signed-report.R", envir = env)
  env$sb_get_html <- function(path, ...) {
    file <- if (grepl("/players/", path, fixed = TRUE)) "player_page.html" else "team_results.html"
    paste(readLines(file.path("tests", "testthat", "fixtures", file),
                    warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  player <- env$scout_never_signed(
    data.frame(player_id = 55425, player = "PLAYER"),
    data.frame(team_id = 2598), "159"
  )
  expect_equal(player$position, "MIDFIELDER")
  expect_equal(player$goals, 2)
  keeper <- env$scout_goalkeeper(
    data.frame(team_id = 2598, club = "TRANMERE"), "159", as.Date("2026-08-01")
  )
  expect_equal(keeper$goals, 2L)
  env$sb_get_html <- function(...) NA_character_
  expect_error(env$scout_never_signed(data.frame(player_id = 1, player = "A"),
                                      data.frame(team_id = 1), "159"), "Could not retrieve")
  expect_error(env$scout_goalkeeper(data.frame(team_id = 1, club = "A"),
                                   "159", Sys.Date()), "Could not retrieve")
})

test_that("team has a ranked starting XI and one bench player per position", {
  players <- data.frame(
    position = rep(c("DEFENDER", "MIDFIELDER", "FORWARD"), c(3, 4, 6)),
    player = letters[1:13], club = "Club",
    goals = c(3, 4, 4, 7, 6, 5, 4, 9, 8, 7, 6, 5, 4),
    apps = c(1, 10, 5, rep(10, 10))
  )
  goalkeepers <- data.frame(position = "GOALKEEPER", player = c("G1", "G2", "G3"),
                            club = c("G1", "G2", "G3"), goals = c(9, 10, 0),
                            apps = c(10, 10, 0))
  report <- build_never_signed_team(players, goalkeepers)
  expect_equal(sum(report$selection == "Starting XI"), 11)
  expect_equal(sum(report$selection == "Bench"), 4)
  expect_equal(report$player[report$position == "DEFENDER"], c("c", "b", "a"))
  expect_equal(report$player[report$position == "GOALKEEPER"], c("G1", "G2"))
  expect_error(build_never_signed_team(players[-1, ], goalkeepers), "Not enough candidates")
})
