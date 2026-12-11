source("analysis/didsbury-records-data.R")

da_roster <- function(path, year) {
  if (year >= 2023L) {
    roster <- dr_workbook(path, year)
  } else {
    x <- suppressMessages(readxl::read_excel(path, sheet = "Stats",
                                             col_names = FALSE, col_types = "text"))
    owner_col <- which(vapply(x, function(col)
      any(dr_name(col) == "TEAM OWNER", na.rm = TRUE), logical(1)))
    if (length(owner_col) != 1L) stop("Manager table not found: ", path)
    teams <- unique(dr_name(x[[owner_col + 1L]]))
    teams <- setdiff(teams[!is.na(teams) & nzchar(teams)], c("TEAM", "0"))
    start <- as.Date(sprintf("%d-07-01", year))
    end <- as.Date(sprintf("%d-06-30", year + 1L))
    current_team <- NA_character_
    rows <- list()
    for (i in seq_len(nrow(x))) {
      player <- dr_name(x[[3]][i])
      if (!is.na(player) && player %in% union(teams, "I ROBOT")) current_team <- player
      position <- dr_name(x[[2]][i])
      if (is.na(position) ||
          !position %in% c("GOALKEEPER", "DEFENDER", "MIDFIELDER", "FORWARD")) next
      club <- dr_name(x[[4]][i])
      if (is.na(player) && is.na(club)) next
      if (is.na(current_team)) stop("Player precedes team header: ", path)
      if (current_team == "I ROBOT") next
      # These three 2020-21 rows have their player and club cells reversed.
      if (year == 2020L && player %in% c("MIDDLESBROUGH", "STOKE", "LIVERPOOL") &&
          club %in% c("PADDY MCNAIR", "DANNY BAATH", "TRENT ALEXANDER ARNOLD")) {
        temporary <- player
        player <- club
        club <- temporary
      }
      if (position == "GOALKEEPER") player <- club
      bought_raw <- x[[7]][i]
      sold_raw <- x[[8]][i]
      sold_marker <- !is.na(bought_raw) && dr_name(bought_raw) == "SOLD"
      if (sold_marker) bought_raw <- NA_character_
      transfer <- !is.na(x[[5]][i]) &&
        grepl("TRANSFER|TRASNFER", x[[5]][i], ignore.case = TRUE)
      if (sold_marker && (is.na(sold_raw) || !nzchar(trimws(sold_raw))))
        stop("Sold player without sale date: ", current_team, " / ", player)
      if (transfer && (is.na(bought_raw) || !nzchar(trimws(bought_raw))))
        stop("Transfer without purchase date: ", current_team, " / ", player)
      bought <- dr_date(bought_raw, start)
      sold <- dr_date(sold_raw, end)
      # User-confirmed correction: all three pairs were transferred in 2021.
      if (year == 2021L && current_team == "ROBS ROVERS") {
        if (player %in% c("REECE JAMES", "SAMMIE SZMODICS", "PIERRE-EMERICK AUBAMEYANG") &&
            !is.na(sold) && sold == as.Date("2022-12-30")) sold <- as.Date("2021-12-30")
        if (player %in% c("JAMES MCLEAN", "MARCUSS HARNESS", "ROBERTO FIRMINIO") &&
            !is.na(bought) && bought == as.Date("2022-12-30")) bought <- as.Date("2021-12-30")
      }
      if (anyNA(c(bought, sold)) || bought < start || sold > end || bought > sold)
        stop("Invalid ownership dates: ", current_team, " / ", player)
      if (is.na(player) || is.na(club)) stop("Missing player or club: ", current_team)
      rows[[length(rows) + 1L]] <- data.frame(
        team = current_team, position, player, club, bought2 = bought, sold2 = sold)
    }
    if (!length(rows)) stop("No roster entries: ", path)
    roster <- do.call(rbind, rows)
    if (!setequal(unique(roster$team), teams)) stop("Roster and manager teams differ: ", path)
  }
  roster$club[grepl("^RETIRED", roster$club)] <- "RETIRED"
  roster$season <- sprintf("%d-%02d", year, (year + 1L) %% 100L)
  roster$year <- year
  roster
}

da_resolve_roster <- function(roster, ids, mappings) {
  roster$id <- vapply(seq_len(nrow(roster)), function(i)
    dr_resolve(roster$player[i], roster$club[i], ids, roster$position[i] == "GOALKEEPER"),
    character(1))
  retired <- roster$year == 2024L & roster$player == "MATT SMITH" & roster$club == "RETIRED"
  roster$id[retired] <- "59625"
  if ("url" %in% names(roster)) {
    for (i in which(is.na(roster$id) & !is.na(roster$url))) {
      goalkeeper <- roster$position[i] == "GOALKEEPER"
      kind <- if (goalkeeper) "teams/team.sd?team_id=" else "players/player.sd?player_id="
      prefix <- paste0("https://www.soccerbase.com/", kind)
      url <- roster$url[i]
      if (!startsWith(url, prefix) ||
          !grepl(paste0("[?&]season_id=", roster$year[i] - 1867L, "(&|$)"), url)) next
      candidate <- sub("&.*$", "", substring(url, nchar(prefix) + 1L))
      catalog <- if (goalkeeper) ids$clubs else ids$players
      name <- if (goalkeeper) dr_name(roster$club[i]) else dr_alias(roster$player[i])
      if (any(catalog$name == name & catalog$id == candidate, na.rm = TRUE))
        roster$id[i] <- candidate
    }
  }
  keys <- c("year", "position", "player", "club")
  if (anyDuplicated(mappings[keys])) stop("Duplicate historical identity mappings")
  key <- function(x) do.call(paste, c(x[keys], sep = "\r"))
  index <- match(key(roster), key(mappings))
  supplied <- !is.na(index)
  replacement <- rep(FALSE, nrow(roster))
  if ("replaces_id" %in% names(mappings))
    replacement <- !is.na(mappings$replaces_id[index]) &
      roster$id == as.character(mappings$replaces_id[index])
  conflict <- supplied & !is.na(roster$id) & roster$id != mappings$id[index]
  if (any(conflict & !replacement, na.rm = TRUE))
    stop("Historical mapping disagrees with existing player ID")
  roster$id[supplied] <- as.character(mappings$id[index[supplied]])
  missing <- is.na(roster$id)
  if (any(missing)) stop("Unresolved identities: ", paste(unique(
    paste(roster$season[missing], roster$player[missing], roster$club[missing], sep = " / ")),
    collapse = "; "))
  if (any(!grepl("^[0-9]+$", roster$id))) stop("Invalid Soccerbase identity")
  roster
}

da_cached_matches <- function(id, goalkeeper, year, cutoff, cache_dir) {
  kind <- if (goalkeeper) "team" else "player"
  suffix <- if (cutoff < as.Date(sprintf("%d-06-30", year + 1L)))
    paste0("-through-", cutoff) else ""
  path <- file.path(cache_dir, paste0(kind, "-", id, "-", year, suffix, ".html"))
  if (!file.exists(path)) {
    url <- paste0("https://www.soccerbase.com/",
      if (goalkeeper) "teams/team.sd?team_id=" else "players/player.sd?player_id=",
      id, if (goalkeeper) "&teamTabs=results" else "", "&season_id=", year - 1867L)
    Sys.sleep(0.25)
    response <- httr::RETRY("GET", url, httr::user_agent("Mozilla/5.0"),
                            httr::timeout(30), times = 3, quiet = TRUE)
    httr::stop_for_status(response)
    bytes <- httr::content(response, as = "raw")
    page <- xml2::read_html(bytes, encoding = "ISO-8859-1")
    result <- dr_parse_matches(page, id, goalkeeper, year, cutoff)
    writeBin(bytes, path)
  } else {
    page <- xml2::read_html(path, encoding = "ISO-8859-1")
    result <- dr_parse_matches(page, id, goalkeeper, year, cutoff)
  }
  if (!goalkeeper) {
    name <- dr_identity_key(dr_alias(attr(result, "page_player", exact = TRUE)))
    if (length(name) != 1L || !nzchar(name)) stop("Missing Soccerbase page identity: ", id)
  }
  result
}

da_owned_appearances <- function(roster, fetch_matches) {
  keys <- c("season", "team", "position", "id", "bought2", "sold2")
  if (anyDuplicated(roster[keys])) stop("Duplicate roster tenures")
  groups <- split(seq_len(nrow(roster)), paste(roster$season, roster$team, roster$id))
  for (group in groups) {
    group <- group[order(roster$bought2[group], roster$sold2[group])]
    if (length(group) > 1L &&
        any(roster$bought2[group[-1L]] <
              cummax(as.numeric(roster$sold2[group[-length(group)]]))))
      stop("Overlapping tenures for ", roster$player[group[1L]])
  }
  cache <- new.env(parent = emptyenv())
  output <- list()
  for (i in seq_len(nrow(roster))) {
    r <- roster[i, ]
    goalkeeper <- r$position == "GOALKEEPER"
    key <- paste(r$year, goalkeeper, r$id)
    if (!exists(key, cache, inherits = FALSE)) {
      message(r$season, " / ", r$player, " / ", r$id)
      cutoff <- if ("cutoff" %in% names(r)) r$cutoff else
        min(Sys.Date() - 1L, as.Date(sprintf("%d-06-30", r$year + 1L)))
      matches <- fetch_matches(r$id, goalkeeper, r$year, cutoff)
      assign(key, matches, cache)
    }
    matches <- get(key, cache, inherits = FALSE)
    matches <- matches[matches$Date > r$bought2 & matches$Date <= r$sold2, , drop = FALSE]
    if (!nrow(matches)) next
    matches$team <- r$team
    matches$position <- r$position
    matches$player <- r$player
    matches$url <- paste0("https://www.soccerbase.com/",
      if (goalkeeper) "teams/team.sd?team_id=" else "players/player.sd?player_id=",
      r$id, if (goalkeeper) "&teamTabs=results" else "", "&season_id=", r$year - 1867L)
    matches$league <- "didsbury"
    matches$season <- r$season
    output[[length(output) + 1L]] <- matches[names(dr_empty_daily())]
  }
  if (!length(output)) stop("No appearances found")
  do.call(rbind, output)
}

da_export <- function(daily, roster) {
  required <- names(dr_empty_daily())
  if (!all(required %in% names(daily)) || anyNA(daily[required]) ||
      any(tolower(daily$league) != "didsbury") || any(roster$year < 2020L))
    stop("Invalid Didsbury appearance input")
  daily$roster_club <- NA_character_
  daily$soccerbase_id <- NA_character_
  daily$bought2 <- as.Date(NA)
  daily$sold2 <- as.Date(NA)
  assigned <- integer(nrow(daily))
  roster$appearances <- integer(nrow(roster))
  roster$scoring_total <- numeric(nrow(roster))
  for (i in seq_len(nrow(roster))) {
    r <- roster[i, ]
    hit <- daily$season == r$season & daily$team == r$team &
      daily$position == r$position & daily$player == r$player &
      daily$Date > r$bought2 & daily$Date <= r$sold2
    daily$roster_club[hit] <- r$club
    daily$soccerbase_id[hit] <- r$id
    daily$bought2[hit] <- r$bought2
    daily$sold2[hit] <- r$sold2
    assigned[hit] <- assigned[hit] + 1L
    roster$appearances[i] <- sum(hit)
    roster$scoring_total[i] <- sum(daily$SBgoals[hit])
  }
  if (any(assigned != 1L)) stop("Every appearance must match exactly one roster tenure")
  url_id <- sub(".*(?:player_id|team_id)=([0-9]+).*", "\\1", daily$url, perl = TRUE)
  if (any(url_id != daily$soccerbase_id)) stop("Appearance URL and roster ID disagree")
  daily$App <- 1L
  daily <- daily[order(daily$season, daily$Date, daily$team, daily$position,
                        daily$player), c("season", "league", "team", "Date", "position",
                                        "player", "roster_club", "soccerbase_id", "SBgoals",
                                        "App", "bought2", "sold2", "url")]
  rownames(daily) <- NULL
  attr(daily, "tenures") <- roster
  daily
}

didsbury_appearances_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) < 2L)
    stop("Usage: Rscript analysis/didsbury-appearances.R <cache-directory> <bundle.RDa> [saved-seasons.rds ...]")
  cache_dir <- args[1L]
  if (!dir.exists(cache_dir) && !dir.create(cache_dir, recursive = TRUE))
    stop("Cannot create cache directory: ", cache_dir)
  ids <- dr_ids()
  mappings <- read.csv("analysis/didsbury-historical-ids.csv", stringsAsFactors = FALSE,
                        colClasses = c(id = "character"))
  bundle <- dr_bundle(args[2L])
  updated <- as.Date(bundle$time$update_time)
  if (length(updated) != 1L || is.na(updated) || updated > Sys.Date())
    stop("Invalid bundle update date")
  current <- as.integer(format(updated, "%Y")) -
    as.integer(as.integer(format(updated, "%m")) < 7L)
  rosters <- lapply(2020L:(current - 1L), function(year)
    da_roster(sprintf("data/old/DreamLeague%d-%02d.xlsx", year %% 100L,
                       (year + 1L) %% 100L), year))
  roster <- dr_current_roster(bundle, current)
  roster$year <- current
  roster$season <- sprintf("%d-%02d", current, (current + 1L) %% 100L)
  rosters[[length(rosters) + 1L]] <- roster
  rosters <- lapply(rosters, function(x) {
    if (!"url" %in% names(x)) x$url <- NA_character_
    x
  })
  columns <- c("team", "position", "player", "club", "bought2", "sold2", "season", "year", "url")
  roster <- do.call(rbind, lapply(rosters, function(x) x[columns]))
  roster <- da_resolve_roster(roster, ids, mappings)
  roster$cutoff <- as.Date(sprintf("%d-06-30", roster$year + 1L))
  roster$cutoff[roster$year == current] <- updated - 1L
  daily <- list()
  saved_seasons <- character()
  if (length(args) > 2L) {
    for (path in args[-c(1L, 2L)]) {
      saved <- readRDS(path)
      if (!all(c("daily", "coverage") %in% names(saved))) stop("Invalid saved seasons: ", path)
      coverage <- saved$coverage
      if (any(coverage$status != "complete") || anyNA(coverage[c("start", "end")]))
        stop("Saved seasons contain unverified periods: ", path)
      for (i in seq_len(nrow(coverage))) {
        season <- coverage$season[i]
        r <- roster[roster$season == season, ]
        if (!nrow(r) || season %in% saved_seasons) stop("Unknown or duplicate saved season: ", season)
        if (coverage$start[i] != as.Date(sprintf("%d-07-01", r$year[1L])) ||
            coverage$end[i] != r$cutoff[1L])
          stop("Saved season does not cover the full requested interval: ", season)
        rows <- saved$daily[saved$daily$season == season, names(dr_empty_daily()), drop = FALSE]
        if (!nrow(rows) || any(rows$Date < coverage$start[i] | rows$Date > coverage$end[i]))
          stop("Invalid saved appearance dates: ", season)
        daily[[length(daily) + 1L]] <- rows
        saved_seasons <- c(saved_seasons, season)
      }
    }
  }
  remaining <- roster[!roster$season %in% saved_seasons, ]
  if (nrow(remaining)) {
    fetch <- function(id, goalkeeper, year, cutoff)
      da_cached_matches(id, goalkeeper, year, cutoff, cache_dir)
    for (season in unique(remaining$season)) {
      season_roster <- remaining[remaining$season == season, ]
      rows <- da_owned_appearances(season_roster, fetch)
      daily[[length(daily) + 1L]] <- rows
      coverage <- data.frame(season, start = as.Date(sprintf("%d-07-01", season_roster$year[1L])),
                              end = season_roster$cutoff[1L], status = "complete")
      saveRDS(list(daily = rows, coverage = coverage),
              file.path(cache_dir, paste0("appearances-", season, ".rds")))
    }
  }
  result <- da_export(do.call(rbind, daily), roster)
  expected <- unique(roster$season)
  if (!setequal(unique(result$season), expected)) stop("Export is missing a requested season")
  if (any(result$SBgoals[result$position == "GOALKEEPER"] > 0) ||
      any(result$SBgoals[result$position != "GOALKEEPER"] < 0))
    stop("Invalid scoring signs")
  write.csv(result, "analysis/didsbury-appearances.csv", row.names = FALSE, na = "",
             fileEncoding = "UTF-8")
  coverage <- attr(result, "tenures")
  coverage$source <- ifelse(coverage$season %in% saved_seasons,
                             "Existing verified daily data", "Soccerbase season match pages")
  coverage <- coverage[c("season", "team", "position", "player", "club", "id",
                          "bought2", "sold2", "cutoff", "appearances", "scoring_total", "source")]
  write.csv(coverage, "analysis/didsbury-appearance-coverage.csv", row.names = FALSE,
             na = "", fileEncoding = "UTF-8")
  print(as.data.frame(table(result$season)), row.names = FALSE)
  message(nrow(result), " appearances exported; current season through ", updated - 1L,
          ". Workbook scoring discrepancies are not used to invent or discard appearances.")
  invisible(result)
}

if (sys.nframe() == 0L) didsbury_appearances_main()
