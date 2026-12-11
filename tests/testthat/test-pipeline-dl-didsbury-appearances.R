root <- normalizePath(file.path("..", ".."))
withr::local_dir(root)
source("analysis/didsbury-appearances.R")

test_that("old workbooks preserve ownership and confirmed transfer corrections", {
  roster <- da_roster("data/old/DreamLeague20-21.xlsx", 2020L)
  expect_false(anyNA(roster$player))
  expect_true(any(roster$player == "PADDY MCNAIR" & roster$club == "MIDDLESBROUGH"))
  expect_false(any(roster$player == "MIDDLESBROUGH"))
  roster <- da_roster("data/old/DreamLeague21-22.xlsx", 2021L)
  pairs <- subset(roster, team == "ROBS ROVERS")
  expect_equal(pairs$sold2[pairs$player == "REECE JAMES"], as.Date("2021-12-30"))
  expect_equal(pairs$bought2[pairs$player == "JAMES MCLEAN"], as.Date("2021-12-30"))
})

test_that("appearances retain zero goals and respect purchase and sale boundaries", {
  roster <- data.frame(
    team = c("A", "B"), position = "FORWARD", player = "PLAYER", club = "CLUB",
    bought2 = as.Date(c("2020-08-01", "2020-08-03")),
    sold2 = as.Date(c("2020-08-03", "2021-06-30")),
    season = "2020-21", year = 2020L, id = "1"
  )
  fetches <- 0L
  fetch <- function(...) {
    fetches <<- fetches + 1L
    data.frame(Date = as.Date(c("2020-08-01", "2020-08-02", "2020-08-03", "2020-08-04")),
               SBgoals = c(9, 0, 1, 2))
  }
  daily <- da_owned_appearances(roster, fetch)
  expect_equal(fetches, 1L)
  expect_equal(daily$SBgoals, c(0, 1, 2))
  expect_equal(daily$team, c("A", "A", "B"))
  result <- da_export(daily, roster)
  expect_equal(result$App, rep(1L, 3))
  expect_true(all(result$soccerbase_id == "1"))
  expect_equal(attr(result, "tenures")$appearances, c(2L, 1L))
  expect_equal(attr(result, "tenures")$scoring_total, c(1, 2))
  unused <- roster[1L, ]
  unused$team <- "C"
  unused$bought2 <- as.Date("2020-08-05")
  unused$sold2 <- as.Date("2020-08-06")
  coverage <- attr(da_export(daily, rbind(roster, unused)), "tenures")
  expect_equal(coverage$appearances, c(2L, 1L, 0L))
  expect_equal(coverage$scoring_total, c(1, 2, 0))
  roster$bought2[2] <- as.Date("2020-08-02")
  expect_error(da_export(daily, rbind(roster, roster[1, ])),
               "exactly one roster tenure")
})

test_that("historical mappings cannot silently change known identities", {
  roster <- data.frame(year = 2020L, season = "2020-21", position = "FORWARD",
                        player = "PLAYER", club = "CLUB")
  ids <- list(players = data.frame(name = "PLAYER", id = "1", club = "CLUB"),
              clubs = data.frame(name = character(), id = character()))
  mappings <- data.frame(year = 2020L, position = "FORWARD", player = "PLAYER",
                          club = "CLUB", id = "2")
  expect_error(da_resolve_roster(roster, ids, mappings), "disagrees")
  mappings$replaces_id <- "1"
  expect_equal(da_resolve_roster(roster, ids, mappings)$id, "2")
  mappings$replaces_id <- "9"
  expect_error(da_resolve_roster(roster, ids, mappings), "disagrees")
  ids$players <- ids$players[FALSE, ]
  expect_equal(da_resolve_roster(roster, ids, mappings)$id, "2")
  expect_error(da_resolve_roster(roster, ids, mappings[FALSE, ]), "Unresolved")
})

test_that("bundle URLs disambiguate only independently known identities", {
  roster <- data.frame(year = 2026L, season = "2026-27", position = "GOALKEEPER",
                        player = "CLUB", club = "CLUB",
                        url = "https://www.soccerbase.com/teams/team.sd?team_id=2&season_id=159")
  ids <- list(players = data.frame(name = character(), id = character(), club = character()),
              clubs = data.frame(name = c("CLUB", "CLUB"), id = c("1", "2")))
  mappings <- data.frame(year = integer(), position = character(), player = character(),
                          club = character(), id = character())
  expect_equal(da_resolve_roster(roster, ids, mappings)$id, "2")
  roster$url <- sub("team_id=2", "team_id=3", roster$url, fixed = TRUE)
  expect_error(da_resolve_roster(roster, ids, mappings), "Unresolved")
})

test_that("cached match pages are parsed without a network request", {
  cache <- withr::local_tempdir()
  file.copy("tests/testthat/fixtures/player_page.html",
            file.path(cache, "player-55425-2026.html"))
  games <- da_cached_matches("55425", FALSE, 2026L, as.Date("2027-06-30"), cache)
  expect_equal(nrow(games), 14L)
  expect_equal(sum(games$SBgoals), 2)
})
