suppressPackageStartupMessages({
  library(shiny)
  library(tidyverse)
  library(shinyWidgets)
  library(reactable)
  library(shinydashboard)
})

test_that("goalkeeper breakdowns show only the selected club and tenure", {
  env <- new.env(parent = globalenv())
  for (expression in parse(file.path("..", "..", "dreamleague", "app.R"))) {
    if (
      is.call(expression) && identical(expression[[1]], as.name("<-")) &&
      is.call(expression[[3]]) && identical(expression[[3]][[1]], as.name("function"))
    ) {
      eval(expression, env)
    }
  }
  env$app_env <- env
  env$remote_data_state <- reactiveVal(list(status = "updated", source = "test"))
  env$no_data_message <- "No data"
  env$managers <- data.frame(team = "TEAM", manager = "MANAGER", league = "didsbury")
  env$dl <- data.frame(
    team = "TEAM", league = "didsbury", player = NA_character_,
    position = "GOALKEEPER", club = c("OLD CLUB", "NEW CLUB"),
    SBgoals = c(-4, -2), sold = c("01-Sep", NA), bought = c(NA, "01-Sep"),
    bought2 = as.Date(c("2026-07-01", "2026-09-01")),
    sold2 = as.Date(c("2026-09-01", "2027-06-30")),
    SBapp = 1, is_transfer = c(FALSE, TRUE), goals = 0, cost = 1, url = ""
  )
  env$daily <- rbind(
    transform(env$dl[1, ], Date = as.Date("2026-08-01"), SBgoals = -1),
    transform(env$dl[1, ], Date = as.Date("2026-09-01"), SBgoals = -3),
    transform(env$dl[1, ], Date = as.Date("2026-10-01"), SBgoals = -9),
    transform(env$dl[2, ], Date = as.Date("2026-09-01"), SBgoals = -9),
    transform(env$dl[2, ], Date = as.Date("2026-10-02"), SBgoals = -2),
    transform(env$dl[2, ], league = "original", Date = as.Date("2026-10-03"), SBgoals = -9)
  )
  details <- NULL
  histories <- list()
  env$reactable <- function(data, ..., details = NULL) {
    if (!is.null(details)) {
      assign("details", details, envir = test_env)
    } else if (identical(names(data), c("date", "goals"))) {
      histories[[length(histories) + 1L]] <<- data
    }
    reactable::reactable(data, ..., details = details)
  }
  test_env <- environment()
  testServer(env$server, {
    session$setInputs(league_teams = "didsbury", team = "TEAM", current = FALSE)
    output$team_out
    histories <<- list()
    details(1)
    details(2)
    expect_equal(histories[[1]]$goals, c(-3, -1))
    expect_equal(histories[[2]]$goals, -2)
  })
})
