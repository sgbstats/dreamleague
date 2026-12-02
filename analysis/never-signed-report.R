workflow_dir <- if (dir.exists("R/workflow")) "R/workflow" else "R"
source(file.path(workflow_dir, "wengerboys-lib.R"))
source(file.path(workflow_dir, "supabase-storage.R"))

never_signed_candidates <- function(stored, dl, league92) {
  taken_ids <- wb_taken_ids(dl)
  taken_names <- toupper(trimws(as.character(dl$player)))
  stored |>
    filter(
      !is.na(player_id), team_id %in% league92$team_id,
      !player_id %in% taken_ids,
      !toupper(trimws(player)) %in% taken_names
    ) |>
    distinct(player_id, .keep_all = TRUE)
}

scout_never_signed <- function(candidate, league92, season_id) {
  html <- sb_get_html(sprintf(
    "/players/player.sd?player_id=%s&season_id=%s",
    candidate$player_id, season_id
  ), delay = 0.2)
  if (is.na(html)) {
    stop("Could not retrieve player ", candidate$player, " (", candidate$player_id, ")", call. = FALSE)
  }
  page <- parse_player_page(html, candidate$player_id)
  if (is.na(page$club_id) || !nzchar(page$position)) {
    warning("Could not determine club or position for ", candidate$player, " (", candidate$player_id, ")", call. = FALSE)
    return(NULL)
  }
  if (!page$club_id %in% league92$team_id) return(NULL)

  games <- page$games[page$games$played & wb_comp_match(page$games$comp), , drop = FALSE]
  data.frame(
    player_id = candidate$player_id, player = candidate$player,
    club = page$club, position = page$position,
    goals = sum(games$goals, na.rm = TRUE), apps = nrow(games)
  )
}

available_goalkeeper_clubs <- function(dl, league92, today) {
  owned <- dl |>
    filter(
      tolower(league) == "didsbury", position == "GOALKEEPER",
      (is.na(bought2) | bought2 <= today),
      (is.na(sold2) | sold2 >= today)
    )
  ids <- as.numeric(stringr::str_match(as.character(owned$url), "team_id=(\\d+)")[, 2])
  if (anyNA(ids)) {
    stop("Cannot determine the Soccerbase club ID for every owned goalkeeper", call. = FALSE)
  }
  league92 |>
    filter(!team_id %in% ids, !grepl("HUDDERSFIELD", club, ignore.case = TRUE))
}

goalkeeper_conceded <- function(html, team_id, today) {
  rows <- xml2::read_html(html) |>
    rvest::html_elements("table#tgc tr.match")
  if (length(rows) == 0) stop("No Soccerbase results found for club ", team_id, call. = FALSE)

  conceded <- integer()
  for (row in rows) {
    match <- parse_match_row(row, prefix = "tgc")
    if (!match$played || is.na(match$date) || match$date > today ||
        !wb_comp_match(match$comp)) next
    scores <- row |> rvest::html_elements("td.score em") |> rvest::html_text2()
    if (match$home_id == team_id) {
      conceded <- c(conceded, as.integer(scores[[2]]))
    } else if (match$away_id == team_id) {
      conceded <- c(conceded, as.integer(scores[[1]]))
    } else {
      stop("Soccerbase result does not include club ", team_id, call. = FALSE)
    }
  }
  data.frame(goals = sum(conceded), apps = length(conceded))
}

scout_goalkeeper <- function(club, season_id, today) {
  html <- sb_get_html(sprintf(
    "/teams/team.sd?team_id=%s&teamTabs=results&season_id=%s",
    club$team_id, season_id
  ), delay = 0.2)
  if (is.na(html)) stop("Could not retrieve results for ", club$club, call. = FALSE)
  totals <- goalkeeper_conceded(html, club$team_id, today)
  data.frame(position = "GOALKEEPER", player = club$club, club = club$club, totals)
}

build_never_signed_team <- function(players, goalkeepers) {
  quotas <- c(DEFENDER = 2L, MIDFIELDER = 3L, FORWARD = 5L)
  picked <- scout_best(players, quotas + 1L)
  goalkeepers <- goalkeepers |> filter(apps > 0)
  if (nrow(goalkeepers) < 2L ||
      any(vapply(names(quotas), function(pos) sum(picked$position == pos), integer(1)) < quotas + 1L)) {
    stop("Not enough candidates to fill the starting XI and bench", call. = FALSE)
  }
  goalkeepers <- goalkeepers |>
    arrange(goals, desc(apps), player) |>
    slice_head(n = 2)
  outfield <- picked |>
    group_by(position) |>
    mutate(selection = if_else(row_number() <= quotas[position], "Starting XI", "Bench")) |>
    ungroup() |>
    select(selection, position, player, club, goals, apps)
  keepers <- goalkeepers |>
    mutate(selection = c("Starting XI", "Bench")) |>
    select(selection, position, player, club, goals, apps)
  bind_rows(keepers, outfield) |>
    arrange(match(selection, c("Starting XI", "Bench")),
            match(position, c("GOALKEEPER", "DEFENDER", "MIDFIELDER", "FORWARD")))
}

never_signed_main <- function() {
  today <- as.Date(Sys.Date())
  season_id <- Sys.getenv("WENGERBOYS_SEASON_ID", "159")
  league92 <- read_league92()
  notice <- league92_warning(league92)
  if (!is.null(notice)) warning(notice, call. = FALSE)

  bundle_path <- Sys.getenv("WENGERBOYS_BUNDLE_PATH", "")
  if (!nzchar(bundle_path)) {
    bundle_path <- tempfile(fileext = ".RDa")
    on.exit(unlink(bundle_path), add = TRUE)
    supabase_download_object(destination = bundle_path)
  }
  bundle <- load_dreamleague_bundle(bundle_path)
  ids <- new.env()
  load("data/ids.RDa", envir = ids)
  candidates <- never_signed_candidates(as.data.frame(ids$player_id), bundle$dl, league92)
  clubs <- available_goalkeeper_clubs(bundle$dl, league92, today)

  previous_plan <- future::plan()
  on.exit(future::plan(previous_plan), add = TRUE)
  future::plan(future::multisession, workers = 4)
  message("Scouting ", nrow(candidates), " players and ", nrow(clubs), " goalkeeper clubs.")
  players <- furrr::future_map(
    seq_len(nrow(candidates)),
    function(i) scout_never_signed(candidates[i, ], league92, season_id),
    .options = furrr::furrr_options(packages = c("dplyr", "stringr", "rvest", "httr", "xml2"), seed = NULL)
  ) |> bind_rows()
  goalkeepers <- furrr::future_map(
    seq_len(nrow(clubs)),
    function(i) scout_goalkeeper(clubs[i, ], season_id, today),
    .options = furrr::furrr_options(packages = c("dplyr", "stringr", "rvest", "httr", "xml2"), seed = NULL)
  ) |> bind_rows()
  report <- build_never_signed_team(players, goalkeepers)
  cat("Never-signed report:", as.character(today), "\n")
  cat("Goalkeeper goals are conceded; outfield goals are scored.\n")
  print(report, n = Inf, row.names = FALSE)
  invisible(report)
}

if (sys.nframe() == 0L) never_signed_main()
