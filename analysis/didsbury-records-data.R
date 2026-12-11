# Run from the repository root. See didsbury_records_data() for the interface.
# A season is returned only after every roster entry and every scrape is checked.

dr_empty_daily <- function() {
  data.frame(team = character(), Date = as.Date(character()),
             SBgoals = numeric(), position = character(), player = character(),
             url = character(), league = character(), season = character())
}

dr_name <- function(x) toupper(trimws(as.character(x)))

dr_identity_key <- function(x) {
  x <- iconv(dr_name(x), to = "ASCII//TRANSLIT")
  x[is.na(x)] <- ""
  gsub("[^A-Z0-9]", "", x)
}

# Spellings corroborated by the archived ID lists and Soccerbase player pages.
dr_alias <- function(name) {
  aliases <- c(
    "DAN JAMES" = "DANIEL JAMES", "MANNY MONTHE" = "EMMANUEL MONTHE",
    "STRAND LARSEN" = "JORGEN STRAND LARSEN", "ELI JUNIOR KROUPI" = "JUNIOR KROUPI",
    "GABRIEL MAGHALAES" = "GABRIEL", "GABRIEL MAGAELHAES" = "GABRIEL MAGALHAES",
    "WILLUM WILLUMSON" = "WILLUM WILLUMSSON", "JAMES BERRY-MCNALLY" = "JAMES BERRY",
    "VICTOR OSIMHEN" = "VICTOR OSHIMEN", "TRENT ALEXANDER ARNOLD" = "TRENT ALEXANDER-ARNOLD",
    "YOANNE WISSA" = "YOANE WISSA", "ELLIOTT LEE" = "ELLIOT LEE",
    "CHRIS CONN-CLARK" = "CHRIS CONN-CLARKE", "ADAM PHILIPS" = "ADAM PHILLIPS",
    "BEN BRERETON DIAZ" = "BEN BRERETON", "DAVIS KEILLOR DUNN" = "DAVIS KEILLOR-DUNN",
    "JOEY TAYLOR" = "JOE TAYLOR", "KEIFFER MOORE" = "KIEFFER MOORE",
    "BUKAYA SAKA" = "BUKAYO SAKA", "HEUNG MIN SON" = "HEUNG-MIN SON",
    "SON HEUNG-MIN" = "HEUNG-MIN SON", "ALEKSANDER ISAK" = "ALEXANDER ISAK",
    "NICHOLAS JACKSON" = "NICOLAS JACKSON", "DAN UDOH" = "DANIEL UDOH",
    "BRYAN MBUEMO" = "BRYAN MBEUMO", "JEAN PHILIPPE MATETA" = "JEAN-PHILIPPE MATETA",
    "RICKY JADE-JONES" = "RICKY-JADE JONES", "MOHAMMED SALAH" = "MOHAMED SALAH",
    "MACAULEY LANGSTAFF" = "MACAULAY LANGSTAFF", "JACKIE HINSHELWOOD" = "JACK HINSHELWOOD",
    "ROMAN BURRELL" = "RUMARN BURRELL", "SHAQUILLE GWENGE" = "SHAQUILLE GWENGWE",
    "NAKHI WELLS" = "NAHKI WELLS", "VIRGIL VAN DJIK" = "VIRGIL VAN DIJK",
    "RANDOL KOLO MUANI" = "RANDAL KOLO MUANI", "MATT DENNIS" = "MATTHEW DENNIS",
    "TIMUR TUTIEROV" = "TYMUR TUTIEROV", "EMIL RIIS JAKOBSEN" = "EMIL RIIS",
    "ESTEVAO WILLIAN" = "ESTEVAO", "ILLIMAN NDIAYE" = "ILIMAN NDIAYE",
    "GEORGINO RUTTER" = "GEORGINIO RUTTER", "ALEX MAC ALLISTER" = "ALEXIS MAC ALLISTER",
    "KYLE WOOTON" = "KYLE WOOTTON", "ELLIOT NEVITT" = "ELLIOTT NEVITT",
    "BRANDON THOMAS ASANTE" = "BRANDON THOMAS-ASANTE",
    "HWANG HEE CHAN" = "HWANG HEE-CHAN", "DANIEL ORSI" = "DANILO ORSI",
    "KIERNAN DEWSBURY HALL" = "KIERNAN DEWSBURY-HALL",
    "JAMES WARD PROWSE" = "JAMES WARD-PROWSE", "CALLUM O HARE" = "CALLUM O'HARE",
    "DAN AGYEI" = "DANIEL AGYEI"
  )
  name <- dr_name(name)
  hit <- match(name, names(aliases))
  name[!is.na(hit)] <- unname(aliases[hit[!is.na(hit)]])
  name
}

dr_git_ids <- function() {
  paths <- tryCatch(system2("git", c("log", "--all", "--name-only",
    "--format=", "--", "data/legacy/ids*.RDa"), stdout = TRUE,
    stderr = FALSE), error = function(e) character())
  paths <- unique(paths[grepl("^data/legacy/ids[A-Za-z0-9._-]+\\.RDa$", paths)])
  out <- list()
  for (path in paths) {
    rev <- tryCatch(system2("git", c("log", "--all", "--diff-filter=A",
      "-1", "--format=%H", "--", path), stdout = TRUE, stderr = FALSE),
      error = function(e) character())
    if (length(rev) != 1L || !grepl("^[0-9a-f]{40}$", rev)) next
    con <- pipe(paste("git show", paste0(rev, ":", path)), "rb")
    bytes <- raw()
    repeat {
      chunk <- readBin(con, "raw", n = 16384L)
      if (!length(chunk)) break
      bytes <- c(bytes, chunk)
    }
    close(con)
    if (!length(bytes)) next
    env <- new.env()
    tryCatch({
      load(gzcon(rawConnection(bytes)), envir = env)
      out <- c(out, as.list(env))
    }, error = function(e) warning("Cannot load archived IDs from ", path, ": ",
                                  conditionMessage(e), call. = FALSE))
  }
  out
}

dr_ids <- function() {
  files <- c("data/ids.RDa", "data/legacy/team_id.RDa",
             "data/old/sbdata.RDa",
             list.files("data/legacy/playerdata", "\\.RDa$", full.names = TRUE))
  objects <- dr_git_ids()
  for (f in files[file.exists(files)]) {
    env <- new.env()
    tryCatch({
      load(f, envir = env)
      objects <- c(objects, as.list(env))
    }, error = function(e) warning("Cannot load ID data from ", f, ": ",
                                  conditionMessage(e), call. = FALSE))
  }
  players <- list()
  clubs <- list()
  for (x in objects) {
    if (!is.data.frame(x)) next
    if (all(c("player", "player_id") %in% names(x))) {
      players[[length(players) + 1L]] <- data.frame(
        name = dr_name(x$player), id = as.character(x$player_id),
        club = if ("team" %in% names(x)) dr_name(x$team) else NA_character_)
    }
    if ("team" %in% names(x)) {
      # Only standalone team tables identify the team in this column.
      if (!"player" %in% names(x)) {
        id_col <- intersect(c("team_id", "id"), names(x))
        if (length(id_col)) clubs[[length(clubs) + 1L]] <- data.frame(
          name = dr_name(x$team), id = as.character(x[[id_col[[1]]]]))
      } else if ("team_id" %in% names(x)) {
        clubs[[length(clubs) + 1L]] <- data.frame(
          name = dr_name(x$team), id = as.character(x$team_id))
      }
    }
    # 2023-24 IDs independently confirmed against the players' Soccerbase
    # season pages and the clubs recorded in the historical workbook.
    players[[length(players) + 1L]] <- data.frame(
      name = dr_alias(c("GEORGINO RUTTER", "ALEX MAC ALLISTER", "KYLE WOOTON",
               "ELLIOT NEVITT", "BRANDON THOMAS ASANTE", "HWANG HEE CHAN",
               "DANIEL ORSI", "KIERNAN DEWSBURY HALL", "JAMES WARD PROWSE",
               "CALLUM O HARE")),
      id = c("115097", "121587", "77148", "140587", "93901", "89327",
             "114256", "100994", "60449", "101597"),
      club = c("LEEDS", "LIVERPOOL", "STOCKPORT", "CREWE",
               "WEST BROMWICH ALBION", "WOLVERHAMPTON", "CRAWLEY",
               "LEICESTER", "WEST HAM", "COVENTRY"))
  }
  clean <- function(x, template) {
    if (!length(x)) return(template)
    x <- unique(do.call(rbind, x))
    x[!is.na(x$name) & nzchar(x$name) & !is.na(x$id) &
        grepl("^[0-9]+$", x$id), , drop = FALSE]
  }
  list(players = clean(players, data.frame(name = character(), id = character(),
                                            club = character())),
       clubs = clean(clubs, data.frame(name = character(), id = character())))
}

dr_resolve <- function(name, club, ids, goalkeeper = FALSE) {
  name <- dr_alias(name)
  club <- dr_name(club)
  club_aliases <- c("OXFORD UTD" = "OXFORD", "MILTON KEYNES" = "MILTON KEYNES DONS",
                    "WEST BROM" = "WEST BROMWICH ALBION",
                    "WEST BROMWICH" = "WEST BROMWICH ALBION")
  if (!is.na(club) && club %in% names(club_aliases)) club <- club_aliases[[club]]
  if (goalkeeper) {
    found <- unique(ids$clubs$id[ids$clubs$name == club])
  } else {
    candidates <- ids$players[ids$players$name == name & !is.na(ids$players$name), , drop = FALSE]
    found <- unique(candidates$id)
    if (length(found) > 1L && !is.na(club)) {
      found <- unique(candidates$id[!is.na(candidates$club) & candidates$club == club])
    }
  }
  if (length(found) == 1L) found else NA_character_
}

dr_date <- function(x, default) {
  x <- trimws(as.character(x))
  if (is.na(x) || !nzchar(x)) return(default)
  if (grepl("^[0-9]+(\\.[0-9]+)?$", x)) {
    return(as.Date(as.numeric(x), origin = "1899-12-30"))
  }
  x <- substr(x, 1, 10)
  suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
}

dr_validate_workbook_roster <- function(roster, teams, start, end) {
  teams <- setdiff(teams, "I ROBOT")
  if (!setequal(unique(roster$team), teams))
    stop("workbook roster teams differ from manager list")
  limits <- c(GOALKEEPER = 1L, DEFENDER = 2L, MIDFIELDER = 3L, FORWARD = 5L)
  for (team in teams) {
    for (position in names(limits)) {
      r <- roster[roster$team == team & roster$position == position, , drop = FALSE]
      dates <- unique(c(start + 1L, r$bought2 + 1L, r$sold2 + 1L))
      dates <- dates[dates > start & dates <= end]
      for (day in as.numeric(dates)) {
        count <- sum(day > as.numeric(r$bought2) & day <= as.numeric(r$sold2))
        if (count != limits[[position]])
          stop(if (count > limits[[position]]) "too many" else "too few",
               " simultaneously owned ", position, " entries: ", team,
               " / ", as.character(as.Date(day, origin = "1970-01-01")),
               " (expected ", limits[[position]], ", found ", count, ")")
      }
    }
  }
  invisible(roster)
}

dr_workbook <- function(path, year) {
  x <- suppressMessages(readxl::read_excel(path, sheet = "Stats",
                                           col_names = FALSE, col_types = "text"))
  if (ncol(x) < 10L) stop("Stats sheet has too few columns")
  start <- as.Date(sprintf("%d-07-01", year))
  end <- as.Date(sprintf("%d-06-30", year + 1L))
  owner_col <- which(vapply(x, function(col) any(dr_name(col) == "TEAM OWNER", na.rm = TRUE), logical(1)))
  if (length(owner_col) != 1L || owner_col + 1L > ncol(x)) stop("manager table not found")
  teams <- unique(dr_name(x[[owner_col + 1L]]))
  teams <- teams[!is.na(teams) & nzchar(teams) & teams != "TEAM"]
  # The comparison squad has a workbook header but no manager-list entry.
  # Recognize it before filtering, or its players inherit the preceding team.
  headers <- union(teams, "I ROBOT")
  positions <- c("GOALKEEPER", "DEFENDER", "MIDFIELDER", "FORWARD")
  current_team <- NA_character_
  rows <- list()
  for (i in seq_len(nrow(x))) {
    player <- dr_name(x[[3]][i])
    if (!is.na(player) && player %in% headers) current_team <- player
    pos <- dr_name(x[[2]][i])
    if (is.na(pos) || !pos %in% positions) next
    if (is.na(current_team)) stop("player precedes team header")
    if (current_team == "I ROBOT") next
    sold_raw <- x[[8]][i]
    bought_raw <- x[[7]][i]
    sold_marker <- !is.na(bought_raw) && dr_name(bought_raw) == "SOLD"
    if (sold_marker) bought_raw <- NA_character_
    if (sold_marker && (is.na(sold_raw) || !nzchar(trimws(sold_raw))))
      stop("sold player without sale date: ", current_team, " / ", player)
    sold <- dr_date(sold_raw, end)
    bought <- dr_date(bought_raw, start)
    transfer <- grepl("TRANSFER|TRASNFER", x[[5]][i], ignore.case = TRUE)
    if (is.na(transfer)) transfer <- FALSE
    # The 2026-01-06 workbook at 77ef424 records both sides of this
    # transfer as 2025-10-23; the final workbook accidentally changes the
    # Coventry purchase to the same date in 2026.
    if (year == 2025L && current_team == "ERIMUS" && pos == "GOALKEEPER" &&
        dr_name(x[[4]][i]) == "COVENTRY" && identical(bought_raw, "46318") &&
        i > 1L && dr_name(x[[2]][i - 1L]) == "GOALKEEPER" &&
        dr_name(x[[4]][i - 1L]) == "IPSWICH" &&
        identical(x[[8]][i - 1L], "45953") && transfer) {
      bought <- as.Date("2025-10-23")
    }
    # Both 753a900 (2026-02-25) and 4abd4b7 (2026-03-02) retain
    # Windass as a season-start purchase after the February transfers.
    # The final workbook erroneously copies the adjacent transfer date.
    if (year == 2025L && current_team == "DREAMERS DREGS" &&
        pos == "FORWARD" && player == "JOSH WINDASS" &&
        dr_name(x[[4]][i]) == "WREXHAM" && identical(x[[5]][i], "1") &&
        !transfer && !is.na(bought) && bought == as.Date("2026-02-19") &&
        sold == end) {
      bought <- start
    }
    # User-confirmed: CASEMIGOS sold Hendry and signed Nkunku on
    # 2023-12-21. The paired final-workbook rows incorrectly use 2024.
    if (year == 2023L && current_team == "CASEMIGOS" && pos == "FORWARD") {
      if (player == "CALLUM HENDRY" && identical(sold_raw, "45647") &&
          sold_marker && i < nrow(x) &&
          dr_name(x[[3]][i + 1L]) == "CHRISTOPHER NKUNKU" &&
          identical(x[[7]][i + 1L], "45647"))
        sold <- as.Date("2023-12-21")
      if (player == "CHRISTOPHER NKUNKU" && identical(bought_raw, "45647") &&
          transfer && i > 1L && dr_name(x[[3]][i - 1L]) == "CALLUM HENDRY" &&
          identical(x[[8]][i - 1L], "45647"))
        bought <- as.Date("2023-12-21")
    }
    if (transfer && (is.na(bought_raw) || !nzchar(trimws(bought_raw))))
      stop("transfer without purchase date: ", current_team, " / ", player)
    if (is.na(bought) || is.na(sold) || bought < start || sold > end || bought > sold)
      stop("missing or invalid transfer date: ", current_team, " / ", player)
    goals <- suppressWarnings(as.numeric(x[[6]][i]))
    if (is.na(goals)) stop("missing roster goal total: ", current_team, " / ", player)
    rows[[length(rows) + 1L]] <- data.frame(team = current_team, position = pos,
      player = if (pos == "GOALKEEPER") dr_name(x[[4]][i]) else player,
      club = dr_name(x[[4]][i]), bought2 = bought, sold2 = sold,
      expected = if (pos == "GOALKEEPER") -abs(goals) else goals)
  }
  if (!length(rows)) stop("no roster entries")
  roster <- do.call(rbind, rows)
  if (anyNA(roster$player) || anyNA(roster$club)) stop("roster has missing names or clubs")
  dr_validate_workbook_roster(roster, teams, start, end)
  roster
}

dr_bundle <- function(path = Sys.getenv("WENGERBOYS_BUNDLE_PATH", ""),
                      url = Sys.getenv("DIDSBURY_BUNDLE_URL", "")) {
  env <- new.env()
  if (nzchar(path)) {
    load(path, envir = env)
  } else {
    if (!nzchar(url)) {
      workflow_dir <- if (dir.exists("R/workflow")) "R/workflow" else "R"
      source(file.path(workflow_dir, "supabase-storage.R"), local = TRUE)
      config <- supabase_storage_config()
      url <- supabase_object_url(config, "dreamleague/data.RDa")
      response <- tryCatch(httr::GET(url, httr::add_headers(.headers = supabase_storage_headers(config)),
                                     httr::timeout(60)),
                           error = function(e) stop("live bundle request failed", call. = FALSE))
    } else {
      response <- tryCatch(httr::GET(url, httr::timeout(60)),
                           error = function(e) stop("live bundle request failed", call. = FALSE))
    }
    if (httr::http_error(response)) stop("bundle download failed (HTTP ", httr::status_code(response), ")")
    bytes <- httr::content(response, as = "raw")
    load(gzcon(rawConnection(bytes)), envir = env)
  }
  if (!all(c("dl", "daily", "time") %in% ls(env))) stop("bundle missing dl, daily or time")
  as.list(env)
}

dr_current_roster <- function(bundle, year) {
  x <- as.data.frame(bundle$dl)
  needed <- c("league", "team", "position", "player", "club", "bought2", "sold2", "SBgoals", "SBapp", "url")
  if (!all(needed %in% names(x))) stop("bundle roster missing required fields")
  x <- x[!is.na(x$league) & tolower(x$league) == "didsbury", , drop = FALSE]
  if (!nrow(x)) stop("bundle has no Didsbury roster")
  start <- as.Date(sprintf("%d-07-01", year))
  end <- as.Date(sprintf("%d-06-30", year + 1L))
  x$position <- dr_name(x$position)
  x$team <- dr_name(x$team)
  x$club <- dr_name(x$club)
  x$player <- dr_name(x$player)
  x$player[x$position == "GOALKEEPER"] <- x$club[x$position == "GOALKEEPER"]
  x$bought2 <- as.Date(x$bought2)
  x$sold2 <- as.Date(x$sold2)
  x$expected <- suppressWarnings(as.numeric(x$SBgoals))
  x$expected_apps <- suppressWarnings(as.numeric(x$SBapp))
  if (anyNA(x[, c("team", "position", "player", "club", "bought2", "sold2", "expected", "expected_apps", "url")]) ||
      any(!x$position %in% c("GOALKEEPER", "DEFENDER", "MIDFIELDER", "FORWARD")) ||
      any(x$bought2 < start | x$sold2 > end | x$bought2 > x$sold2))
    stop("bundle roster has incomplete or invalid data")
  x
}

dr_bundle_daily_totals <- function(bundle, roster, cutoff) {
  daily <- as.data.frame(bundle$daily)
  needed <- c("league", "team", "position", "player", "club", "Date", "SBgoals",
              "bought2", "sold2")
  if (!all(needed %in% names(daily))) stop("bundle daily data missing required fields")
  daily <- daily[!is.na(daily$league) & tolower(daily$league) == "didsbury", , drop = FALSE]
  daily$Date <- as.Date(daily$Date)
  daily$bought2 <- as.Date(daily$bought2)
  daily$sold2 <- as.Date(daily$sold2)
  if (anyNA(daily[, c("Date", "bought2", "sold2")]))
    stop("bundle daily data has missing dates")
  # Older pipeline joins goalkeeper matches by club, creating rows outside
  # a team's tenure. Apply the ownership rule before reconciling the rows.
  daily <- daily[daily$Date <= cutoff & daily$Date > daily$bought2 &
                   daily$Date <= daily$sold2, , drop = FALSE]
  for (col in c("team", "position", "player", "club")) daily[[col]] <- dr_name(daily[[col]])
  daily$player[daily$position == "GOALKEEPER"] <- daily$club[daily$position == "GOALKEEPER"]
  daily$SBgoals <- suppressWarnings(as.numeric(daily$SBgoals))
  if (anyNA(daily[, c("team", "position", "player", "Date", "SBgoals")]))
    stop("bundle daily data is incomplete")
  apps <- goals <- numeric(nrow(roster))
  for (j in seq_len(nrow(daily))) {
    d <- daily[j, ]
    hit <- which(roster$team == d$team & roster$position == d$position &
                   roster$player == d$player & d$Date > roster$bought2 &
                   d$Date <= roster$sold2)
    if (length(hit) != 1L) stop("bundle daily row does not match exactly one roster tenure")
    apps[hit] <- apps[hit] + 1
    goals[hit] <- goals[hit] + d$SBgoals
  }
  roster$expected_apps <- apps
  roster$expected <- goals
  attr(roster, "verification_daily") <- daily[c("team", "Date", "SBgoals", "position", "player")]
  roster
}

dr_historical_snapshot <- function(roster, year, ids = NULL) {
  if (year == 2025L) {
    # This Git blob was committed on 2026-08-04 by the season_id=158
    # scouting run. It contains whole-season player totals, not tenures or
    # goalkeeper club appearances.
    con <- pipe("git cat-file blob 2afdaa6b786d9ab064aebeb45fdb514366c8c1e5", "rb")
    on.exit(close(con))
    bytes <- raw()
    repeat {
      chunk <- readBin(con, "raw", n = 16384L)
      if (!length(chunk)) break
      bytes <- c(bytes, chunk)
    }
    if (!length(bytes)) stop("2025-26 scouting snapshot unavailable in Git history")
    env <- new.env()
    load(gzcon(rawConnection(bytes)), envir = env)
    if (!exists("player_id2", envir = env, inherits = FALSE))
      stop("2025-26 scouting snapshot is incomplete")
    saved <- as.data.frame(env$player_id2)
    if (!all(c("player_id", "position", "SBapp", "SBgoals") %in% names(saved)) ||
        anyDuplicated(saved$player_id))
      stop("2025-26 scouting snapshot has ambiguous player totals")
    if (is.null(ids)) ids <- dr_ids()
    player_id <- vapply(seq_len(nrow(roster)), function(i)
      dr_resolve(roster$player[i], roster$club[i], ids, roster$position[i] == "GOALKEEPER"),
      character(1))
    goalkeeper <- roster$position == "GOALKEEPER"
    matched <- match(player_id, as.character(saved$player_id))
    valid <- !is.na(matched) & !is.na(saved$SBapp[matched]) & !is.na(saved$SBgoals[matched]) &
      !is.na(saved$position[matched]) & nzchar(saved$position[matched])
    full <- roster$bought2 == as.Date("2025-07-01") &
      roster$sold2 == as.Date("2026-06-30")
    roster$expected_apps <- NA_real_
    roster$expected_season_apps <- NA_real_
    roster$expected_season_goals <- NA_real_
    season_eligible <- !goalkeeper & valid
    roster$expected_season_apps[season_eligible] <- as.numeric(saved$SBapp[matched[season_eligible]])
    roster$expected_season_goals[season_eligible] <- as.numeric(saved$SBgoals[matched[season_eligible]])
    eligible <- !goalkeeper & valid & full
    roster$expected_apps[eligible] <- as.numeric(saved$SBapp[matched[eligible]])
    attr(roster, "verification_blocker") <- sprintf(
      paste0("2025-26 verification incomplete: %d goalkeeper tenures lack club appearance counts; ",
             "%d outfield tenures lack archived player totals; ",
             "remaining archived totals require Soccerbase reconciliation"),
      sum(goalkeeper), sum(!goalkeeper & !valid))
    return(roster)
  }
  if (year != 2024L) stop("no independently archived season-end appearance snapshot")
  ref <- "ca0b1e370032b96d7b76783ca801cd8748d5df56"
  con <- pipe(paste0("git show ", ref, ":dreamleague/data.RDa"), "rb")
  on.exit(close(con))
  bytes <- raw()
  repeat {
    chunk <- readBin(con, "raw", n = 16384L)
    if (!length(chunk)) break
    bytes <- c(bytes, chunk)
  }
  if (!length(bytes)) stop("historical appearance snapshot unavailable in Git history")
  env <- new.env()
  load(gzcon(rawConnection(bytes)), envir = env)
  if (!all(c("dl", "time") %in% ls(env))) stop("historical snapshot is incomplete")
  if (as.Date(env$time$update_time) != as.Date("2025-06-04"))
    stop("historical snapshot has an unexpected update date")
  saved <- as.data.frame(env$dl)
  required <- c("league", "team", "position", "player", "club", "bought2", "sold2", "SBapp")
  if (!all(required %in% names(saved))) stop("historical snapshot lacks appearance data")
  saved <- saved[!is.na(saved$league) & tolower(saved$league) == "didsbury", , drop = FALSE]
  for (col in c("team", "position", "player", "club")) saved[[col]] <- dr_name(saved[[col]])
  saved$player[saved$position == "GOALKEEPER"] <- saved$club[saved$position == "GOALKEEPER"]
  for (col in c("bought2", "sold2")) saved[[col]] <- as.Date(saved[[col]])
  keys <- c("team", "position", "club", "bought2", "sold2")
  if (anyNA(saved[keys]) || anyDuplicated(saved[keys]) || anyDuplicated(roster[keys]))
    stop("historical snapshot has ambiguous roster tenures")
  saved_key <- do.call(paste, c(saved[keys], sep = "\r"))
  roster_key <- do.call(paste, c(roster[keys], sep = "\r"))
  index <- match(roster_key, saved_key)
  if (anyNA(index) || nrow(saved) != nrow(roster) ||
      any(dr_alias(saved$player[index]) != dr_alias(roster$player)))
    stop("historical snapshot and workbook rosters disagree")
  roster$expected_apps <- suppressWarnings(as.numeric(saved$SBapp[index]))
  if (anyNA(roster$expected_apps)) stop("historical snapshot has missing appearance counts")
  roster
}

dr_fetch_matches <- function(id, goalkeeper, year, cutoff) {
  season_id <- year - 1867L
  kind <- if (goalkeeper) "teams/team.sd?team_id=" else "players/player.sd?player_id="
  url <- paste0("https://www.soccerbase.com/", kind, id,
                if (goalkeeper) "&teamTabs=results" else "", "&season_id=", season_id)
  Sys.sleep(0.2)
  response <- httr::GET(url, httr::user_agent("Mozilla/5.0"), httr::timeout(30))
  if (httr::http_error(response)) stop("Soccerbase HTTP ", httr::status_code(response))
  page <- xml2::read_html(httr::content(response, as = "text", encoding = "UTF-8"))
  dr_parse_matches(page, id, goalkeeper, year, cutoff)
}

dr_parse_matches <- function(page, id, goalkeeper, year, cutoff) {
  season_id <- year - 1867L
  title <- rvest::html_text2(rvest::html_element(page, "title"))
  if (!goalkeeper && !grepl(paste0("Season ", year, "/", year + 1L), title, fixed = TRUE))
    stop("Soccerbase did not confirm requested season")
  table <- rvest::html_element(page, if (goalkeeper) "table#tgc" else "table#tpg")
  if (inherits(table, "xml_missing")) stop("Soccerbase results table missing")
  rows <- rvest::html_elements(table, "tr.match")
  if (!length(rows)) {
    heading <- rvest::html_text2(rvest::html_element(table, "h2"))
    if (goalkeeper || !grepl(paste0(" in ", year, "/", year + 1L), heading, fixed = TRUE))
      stop("Soccerbase returned no match rows; completeness unverified")
    out <- data.frame(Date = as.Date(character()), SBgoals = numeric(),
                      legacy_aet_goal = numeric(), legacy_aet_away = character())
    attr(out, "page_player") <- sub(" \\|.*$", "", title)
    return(out)
  }
  comps <- c("English premier", "English Premier", "Premier League", "EFL Cup",
    "English League Cup", "Europa League", "Community Shield", "Champions League",
    "European Cup", "FA Cup", "English FA Cup", "Europa Conference League",
    "Football League Championship", "Football League Championship Play-Off",
    "Championship Play-Off", "Football League One", "Football League One Play-Off",
    "League One Play-Off", "Football League Two", "Football League Two Play-Off",
    "League Two Play-Off", "Fairs Cup", "UEFA Cup", "Euro Cup Winners Cup",
    "European Super Cup", "Capital One Cup", "Carling Cup", "Premiership",
    "English Div 1 (old)", "Charity Shield")
  result <- list()
  seen <- character()
  for (row in rows) {
    game_id <- xml2::xml_attr(row, "id")
    date_link <- rvest::html_attr(rvest::html_element(row, "td.dateTime a"), "href")
    date_text <- regmatches(date_link, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", date_link))
    date <- if (length(date_text) && nzchar(date_text)) as.Date(date_text) else as.Date(NA)
    comp <- rvest::html_text2(rvest::html_element(row, "td.tournament"))
    scores <- rvest::html_text2(rvest::html_elements(row, "td.score em"))
    clubs <- rvest::html_attr(rvest::html_elements(row, "td.team a"), "href")
    club_ids <- sub(".*team_id=([0-9]+).*", "\\1", clubs)
    if (is.na(game_id) || !nzchar(game_id) || game_id %in% seen || is.na(date) ||
        is.na(comp) || !nzchar(comp) || length(club_ids) != 2L ||
        any(!grepl("^[0-9]+$", club_ids))) stop("malformed Soccerbase match row")
    if (goalkeeper && (!all(grepl(paste0("season_id=", season_id, "(&|$)"), clubs)) ||
                       sum(club_ids == id) != 1L))
      stop("Soccerbase team links do not confirm requested club and season")
    seen <- c(seen, game_id)
    if (date > cutoff) next
    if (!any(vapply(comps, function(z) grepl(z, comp, fixed = TRUE), logical(1)))) next
    if (date < as.Date(sprintf("%d-07-01", year)))
      stop("Soccerbase scoring match outside requested season")
    if (length(scores) != 2L || any(!grepl("^[0-9]+$", scores)))
      stop("unplayed or malformed match before cutoff")
    if (goalkeeper) {
      goals <- -as.numeric(scores[if (club_ids[[1]] == id) 2L else 1L])
      aet <- rvest::html_text2(rvest::html_elements(row, "span.dEtUnderline"))
      # The old pipeline sometimes used the away club's own score for D*
      # matches when Soccerbase abbreviated its name.
      legacy_aet_goal <- if (club_ids[[2]] == id && any(aet == "D*"))
        -as.numeric(scores[[2]]) else NA_real_
      legacy_aet_away <- dr_name(rvest::html_text2(rvest::html_element(row, "td.awayTeam a")))
    } else {
      cells <- rvest::html_elements(row, "td")
      if (length(cells) < 7L) stop("missing player goals cell")
      value <- trimws(rvest::html_text2(cells[[7]]))
      if (nzchar(value) && !grepl("^[0-9]+$", value)) stop("invalid player goal count")
      if (!nzchar(value) && length(rvest::html_elements(cells[[7]], "img.goals")))
        stop("player goals icon has no readable count")
      goals <- if (nzchar(value)) as.numeric(value) else 0
      legacy_aet_goal <- NA_real_
      legacy_aet_away <- NA_character_
    }
    result[[length(result) + 1L]] <- data.frame(Date = date, SBgoals = goals,
                                                 legacy_aet_goal = legacy_aet_goal,
                                                 legacy_aet_away = legacy_aet_away)
  }
  out <- if (length(result)) do.call(rbind, result) else
    data.frame(Date = as.Date(character()), SBgoals = numeric(),
               legacy_aet_goal = numeric(), legacy_aet_away = character())
  if (!goalkeeper) attr(out, "page_player") <- sub(" \\|.*$", "", title)
  out
}

dr_match_counts <- function(roster, ids) {
  if (is.null(roster) || !nrow(roster))
    return(list(player_matched = NA_integer_, player_total = NA_integer_,
                goalkeeper_matched = NA_integer_, goalkeeper_total = NA_integer_))
  count <- function(goalkeeper) {
    x <- roster[(roster$position == "GOALKEEPER") == goalkeeper, , drop = FALSE]
    if (!nrow(x)) return(c(matched = 0L, total = 0L))
    names <- if (goalkeeper) dr_name(x$club) else dr_alias(x$player)
    names[is.na(names) | !nzchar(names)] <- paste0("<missing-", which(is.na(names) | !nzchar(names)), ">")
    resolved <- vapply(seq_len(nrow(x)), function(i)
      dr_resolve(x$player[i], x$club[i], ids, goalkeeper), character(1))
    if (!goalkeeper && "team" %in% names(x)) {
      retired <- !is.na(x$team) & x$team == "MICHU IN DE GEA BAR" &
        x$player == "MATT SMITH" & x$club == "RETIRED"
      resolved[retired & is.na(resolved)] <- "59625"
    }
    if ("url" %in% names(x)) {
      for (i in which(is.na(resolved) & !is.na(x$url))) {
        pattern <- if (goalkeeper) "team_id=([0-9]+)" else "player_id=([0-9]+)"
        found <- regmatches(x$url[i], regexec(pattern, x$url[i]))[[1]]
        if (length(found) != 2L) next
        catalog <- if (goalkeeper) ids$clubs else ids$players
        name <- if (goalkeeper) dr_name(x$club[i]) else dr_alias(x$player[i])
        if (any(catalog$name == name & catalog$id == found[2], na.rm = TRUE))
          resolved[i] <- found[2]
      }
    }
    matched <- vapply(split(seq_along(names), names), function(i)
      !anyNA(resolved[i]) && length(unique(resolved[i])) == 1L, logical(1))
    c(matched = sum(matched), total = length(matched))
  }
  p <- count(FALSE)
  g <- count(TRUE)
  list(player_matched = unname(p["matched"]), player_total = unname(p["total"]),
       goalkeeper_matched = unname(g["matched"]), goalkeeper_total = unname(g["total"]))
}

# Used only to report identity coverage when a malformed historical workbook
# cannot be converted into a date-valid roster.
dr_workbook_identities <- function(path) {
  x <- suppressMessages(readxl::read_excel(path, sheet = "Stats",
                                           col_names = FALSE, col_types = "text"))
  if (ncol(x) < 4L) stop("Stats sheet has too few columns")
  pos <- dr_name(x[[2]])
  keep <- !is.na(pos) & pos %in% c("GOALKEEPER", "DEFENDER", "MIDFIELDER", "FORWARD")
  data.frame(position = pos[keep], player = dr_name(x[[3]][keep]),
             club = dr_name(x[[4]][keep]))
}

# Verify each relevant entity's requested season page and every match row.
# A failed page never becomes a zero: days on which that entity was owned
# are removed, and the longest remaining contiguous interval is reported.
dr_matched_period <- function(roster, ids, year, cutoff) {
  season_start <- as.Date(sprintf("%d-07-01", year))
  dates <- seq(season_start, cutoff, by = "day")
  roster$id <- vapply(seq_len(nrow(roster)), function(i)
    dr_resolve(roster$player[i], roster$club[i], ids, roster$position[i] == "GOALKEEPER"),
    character(1))
  key <- paste(roster$team, roster$position, roster$id, roster$bought2, roster$sold2)
  if (anyDuplicated(key)) stop("duplicate roster tenure")
  groups <- split(which(!is.na(roster$id)), paste(roster$team[!is.na(roster$id)],
    roster$position[!is.na(roster$id)], roster$id[!is.na(roster$id)]))
  for (group in groups) {
    if (length(group) < 2L) next
    group <- group[order(roster$bought2[group], roster$sold2[group])]
    if (any(roster$bought2[group[-1L]] < cummax(as.numeric(roster$sold2[group[-length(group)]]))))
      stop("overlapping roster tenures")
  }
  relevant <- which(roster$bought2 < cutoff & roster$sold2 >= season_start)
  cache <- new.env(parent = emptyenv())
  errors <- character()
  for (i in relevant) {
    r <- roster[i, ]
    if (is.na(r$id)) next
    goalkeeper <- r$position == "GOALKEEPER"
    key <- paste(if (goalkeeper) "t" else "p", r$id)
    if (exists(key, cache, inherits = FALSE)) next
    answer <- NULL
    for (attempt in seq_len(3L)) {
      answer <- tryCatch(dr_fetch_matches(r$id, goalkeeper, year, cutoff),
                         error = function(e) conditionMessage(e))
      if (!is.character(answer) ||
          !grepl("HTTP 5[0-9][0-9]|Timeout|timed out|Could not resolve|connection", answer, ignore.case = TRUE))
        break
      Sys.sleep(attempt)
    }
    if (!is.character(answer) && !goalkeeper) {
      page <- attr(answer, "page_player", exact = TRUE)
      known <- c(ids$players$name[ids$players$id == r$id], dr_alias(r$player))
      page_key <- if (is.null(page)) "" else dr_identity_key(dr_alias(page))
      if (length(page_key) != 1L || !nzchar(page_key) ||
          !page_key %in% dr_identity_key(dr_alias(known)))
        answer <- paste("Soccerbase page identity not confirmed for", r$player,
                        "(", r$id, "; page:", page, ")")
    }
    assign(key, answer, envir = cache)
  }
  valid <- rep(TRUE, length(dates))
  for (i in relevant) {
    r <- roster[i, ]
    key <- paste(if (r$position == "GOALKEEPER") "t" else "p", r$id)
    failure <- if (is.na(r$id)) "unmatched ID" else get(key, envir = cache, inherits = FALSE)
    if (is.character(failure)) {
      valid[dates > r$bought2 & dates <= r$sold2] <- FALSE
      errors <- c(errors, paste(r$team, r$player, failure, sep = " / "))
    }
  }
  runs <- rle(valid)
  ends <- cumsum(runs$lengths)
  candidates <- which(runs$values)
  if (!length(candidates)) stop("no contiguous interval has all owned entities verified: ",
                                paste(unique(errors), collapse = "; "))
  candidates <- candidates[order(-runs$lengths[candidates], ends[candidates])]
  for (run in candidates) {
    first <- ends[run] - runs$lengths[run] + 1L
    begin <- dates[first]
    end <- dates[ends[run]]
    daily <- list()
    disagreements <- character()
    for (i in relevant) {
      r <- roster[i, ]
      if (r$bought2 >= end || r$sold2 < begin || is.na(r$id)) next
      goalkeeper <- r$position == "GOALKEEPER"
      key <- paste(if (goalkeeper) "t" else "p", r$id)
      games <- get(key, envir = cache, inherits = FALSE)
      if (is.character(games)) stop("internal error: failed page intersects coverage")
      owned <- games[games$Date > r$bought2 & games$Date <= r$sold2, , drop = FALSE]
      if (r$sold2 <= cutoff && sum(owned$SBgoals) != r$expected)
        disagreements <- c(disagreements, paste0(r$team, " / ", r$player,
          " (Soccerbase ", sum(owned$SBgoals), ", workbook ", r$expected, ")"))
      matches <- owned[owned$Date >= begin & owned$Date <= end, , drop = FALSE]
      if (!nrow(matches)) next
      matches$team <- r$team
      matches$position <- r$position
      matches$player <- r$player
      matches$url <- paste0("https://www.soccerbase.com/",
        if (goalkeeper) "teams/team.sd?team_id=" else "players/player.sd?player_id=",
        r$id, if (goalkeeper) "&teamTabs=results" else "", "&season_id=", year - 1867L)
      matches$league <- "didsbury"
      matches$season <- sprintf("%d-%02d", year, (year + 1L) %% 100L)
      daily[[length(daily) + 1L]] <- matches[names(dr_empty_daily())]
    }
    if (length(daily)) return(list(
      daily = do.call(rbind, daily), start = begin, end = end,
      errors = unique(errors), disagreements = unique(disagreements)))
  }
  stop("no verified interval contains a match; unavailable: ", paste(unique(errors), collapse = "; "))
}

dr_reconstruct <- function(roster, ids, year, cutoff) {
  reference_daily <- attr(roster, "verification_daily", exact = TRUE)
  verification_blocker <- attr(roster, "verification_blocker", exact = TRUE)
  roster$id <- vapply(seq_len(nrow(roster)), function(i)
    dr_resolve(roster$player[i], roster$club[i], ids, roster$position[i] == "GOALKEEPER"),
    character(1))
  # The 2023-24 workbook identifies this retired player as Salford's Matt
  # Smith; Soccerbase records that player's career ending in April 2024.
  retired <- year == 2024L & roster$player == "MATT SMITH" &
    roster$club == "RETIRED" & roster$team == "MICHU IN DE GEA BAR"
  roster$id[retired & is.na(roster$id)] <- "59625"
  if ("url" %in% names(roster)) {
    expected_type <- ifelse(roster$position == "GOALKEEPER", "team", "player")
    pattern <- paste0("^https://www[.]soccerbase[.]com/(teams/team|players/player)[.]sd[?]",
                      "(team_id|player_id)=([0-9]+)(&[^#]*)?$")
    match_url <- regexec(pattern, roster$url)
    parts <- regmatches(roster$url, match_url)
    for (i in seq_len(nrow(roster))) {
      p <- parts[[i]]
      if (length(p) != 5L || p[2] != ifelse(expected_type[i] == "team", "teams/team", "players/player") ||
          p[3] != paste0(expected_type[i], "_id") ||
          !grepl(paste0("season_id=", year - 1867L, "(&|$)"), roster$url[i]))
        stop("invalid Soccerbase URL in bundle")
      candidate <- p[4]
      if (is.na(roster$id[i])) {
        catalog <- if (expected_type[i] == "team") ids$clubs else ids$players
        name <- if (expected_type[i] == "team") dr_name(roster$club[i]) else dr_alias(roster$player[i])
        if (any(catalog$name == name & catalog$id == candidate, na.rm = TRUE))
          roster$id[i] <- candidate
      }
      if (!is.na(roster$id[i]) && roster$id[i] != candidate)
        stop("bundle URL disagrees with independently matched ID: ", roster$player[i])
    }
  }
  missing <- which(is.na(roster$id))
  if (length(missing)) stop("unmatched or ambiguous IDs (", length(missing), "): ",
    paste(unique(paste(roster$player[missing], roster$club[missing], sep = " / ")), collapse = "; "))
  if (!"expected_apps" %in% names(roster)) roster$expected_apps <- NA_real_
  if (!"expected_season_apps" %in% names(roster)) roster$expected_season_apps <- NA_real_
  if (!"expected_season_goals" %in% names(roster)) roster$expected_season_goals <- NA_real_
  if (any(is.na(roster$expected_apps) & is.na(roster$expected_season_apps))) {
    if (!is.null(verification_blocker)) stop(verification_blocker)
    stop("independently verified appearance totals unavailable for ",
         sum(is.na(roster$expected_apps) & is.na(roster$expected_season_apps)),
         " roster tenures")
  }
  counts <- c(roster$expected_apps, roster$expected_season_apps)
  counts <- counts[!is.na(counts)]
  if (any(counts < 0 | counts != floor(counts)))
    stop("invalid independently verified appearance totals")
  key <- paste(roster$team, roster$position, roster$id, roster$bought2, roster$sold2)
  if (anyDuplicated(key)) stop("duplicate roster tenure")
  groups <- split(seq_len(nrow(roster)), paste(roster$team, roster$position, roster$id))
  for (group in groups) {
    if (length(group) < 2L) next
    group <- group[order(roster$bought2[group], roster$sold2[group])]
    if (any(roster$bought2[group[-1L]] < cummax(as.numeric(roster$sold2[group[-length(group)]]))))
      stop("overlapping roster tenures")
  }
  cache <- new.env(parent = emptyenv())
  daily <- list()
  comparison <- list()
  corrections <- 0L
  for (i in seq_len(nrow(roster))) {
    r <- roster[i, ]
    goalkeeper <- r$position == "GOALKEEPER"
    key <- paste(if (goalkeeper) "t" else "p", r$id)
    if (!exists(key, cache, inherits = FALSE))
      assign(key, dr_fetch_matches(r$id, goalkeeper, year, cutoff), envir = cache)
    matches <- get(key, cache, inherits = FALSE)
    if (!is.na(r$expected_season_apps) && nrow(matches) != r$expected_season_apps)
      stop("scraped season appearance count differs from archive: ", r$player,
           " (", nrow(matches), " vs ", r$expected_season_apps, ")")
    if (!is.na(r$expected_season_goals) && sum(matches$SBgoals) != r$expected_season_goals)
      stop("scraped season goals differ from archive: ", r$player,
           " (", sum(matches$SBgoals), " vs ", r$expected_season_goals, ")")
    matches <- matches[matches$Date > r$bought2 & matches$Date <= r$sold2, , drop = FALSE]
    if (!is.na(r$expected_apps) && nrow(matches) != r$expected_apps)
      stop("scraped appearance count differs from verification: ", r$team, " / ", r$player,
           " (", nrow(matches), " vs ", r$expected_apps, ")")
    if (is.null(reference_daily) && sum(matches$SBgoals) != r$expected)
      stop("scraped total differs from roster: ", r$team, " / ", r$player,
           " (", sum(matches$SBgoals), " vs ", r$expected, ")")
    if (nrow(matches)) {
      matches$team <- r$team
      matches$position <- r$position
      matches$player <- r$player
      matches$url <- paste0("https://www.soccerbase.com/",
        if (goalkeeper) "teams/team.sd?team_id=" else "players/player.sd?player_id=",
        r$id, if (goalkeeper) "&teamTabs=results" else "", "&season_id=", year - 1867L)
      matches$league <- "didsbury"
      matches$season <- sprintf("%d-%02d", year, (year + 1L) %% 100L)
      daily[[length(daily) + 1L]] <- matches[names(dr_empty_daily())]
      if (!is.null(reference_daily)) {
        ref <- reference_daily[reference_daily$team == r$team &
          reference_daily$position == r$position & reference_daily$player == r$player &
          reference_daily$Date > r$bought2 & reference_daily$Date <= r$sold2, , drop = FALSE]
        if (nrow(ref) != nrow(matches)) stop("bundle daily appearance mismatch: ", r$player)
        adjusted <- matches$SBgoals
        for (day in unique(matches$Date)) {
          day <- as.Date(day, origin = "1970-01-01")
          actual <- which(matches$Date == day)
          stored <- which(ref$Date == day)
          if (length(actual) != length(stored)) stop("bundle daily date mismatch: ", r$player)
          if (identical(sort(matches$SBgoals[actual]), sort(ref$SBgoals[stored]))) next
          if (!goalkeeper || length(actual) != 1L ||
              !all(c("legacy_aet_goal", "legacy_aet_away") %in% names(matches)) ||
              is.na(matches$legacy_aet_goal[actual]) ||
              is.na(matches$legacy_aet_away[actual]) || matches$legacy_aet_away[actual] == r$club ||
              matches$legacy_aet_goal[actual] != ref$SBgoals[stored])
            stop("bundle daily score mismatch: ", r$player, " / ", as.character(day))
          adjusted[actual] <- matches$legacy_aet_goal[actual]
          corrections <- corrections + 1L
        }
        compared <- matches[c("team", "Date", "SBgoals", "position", "player")]
        compared$SBgoals <- adjusted
        comparison[[length(comparison) + 1L]] <- compared
      }
    }
  }
  result <- if (length(daily)) do.call(rbind, daily) else dr_empty_daily()
  if (!is.null(reference_daily)) {
    cols <- c("team", "Date", "SBgoals", "position", "player")
    signature <- function(x) {
      if (!nrow(x)) return(character())
      sort(do.call(paste, c(x[cols], sep = "\r")))
    }
    reconciled <- if (length(comparison)) do.call(rbind, comparison) else result
    if (!identical(signature(reconciled), signature(reference_daily)))
      stop("scraped daily rows differ from the live bundle")
  }
  attr(result, "bundle_aet_corrections") <- corrections
  result
}

# Seasons are start years. Excluded seasons have NA coverage dates: no part is
# claimed as verified. Historical totals are checked against the final workbook;
# current totals against live bundle daily rows through the preceding full day.
# 2024-25 uses the 2025-06-04 Git snapshot's appearance counts. 2023-24 and
# 2025-26 use structurally validated Soccerbase pages for every owned entity in the covered
# interval; workbook disagreements and unavailable pages are reported.
# A "complete" status means the stated interval, not necessarily the season.
# Identity counts are distinct normalized outfield names and goalkeeper clubs.
# For any year,
# verified_appearances can provide season, team, position, player, bought2,
# sold2 and SBapp, one independent count per roster tenure. No files are written.
didsbury_records_data <- function(seasons = NULL, cutoff = Sys.Date(),
                                  bundle_path = Sys.getenv("WENGERBOYS_BUNDLE_PATH", ""),
                                  bundle_url = Sys.getenv("DIDSBURY_BUNDLE_URL", ""),
                                  verified_appearances = NULL) {
  cutoff <- as.Date(cutoff)
  if (length(cutoff) != 1L || is.na(cutoff) || cutoff > Sys.Date())
    stop("cutoff must be one date no later than today")
  current <- as.integer(format(Sys.Date(), "%Y")) -
    as.integer(as.integer(format(Sys.Date(), "%m")) < 7L)
  if (is.null(seasons)) seasons <- seq.int(2019L, current)
  if (!length(seasons) || anyNA(seasons) || any(seasons != as.integer(seasons)) ||
      any(seasons < 1900L | seasons > current) || anyDuplicated(seasons))
    stop("seasons must be unique valid start years")
  ids <- dr_ids()
  daily <- list()
  coverage <- list()
  for (year in seasons) {
    label <- sprintf("%d-%02d", year, (year + 1L) %% 100L)
    start <- as.Date(sprintf("%d-07-01", year))
    season_end <- as.Date(sprintf("%d-06-30", year + 1L))
    end <- min(season_end, cutoff)
    roster <- NULL
    note <- ""
    matched_period <- year %in% c(2023L, 2025L) && year != current &&
      is.null(verified_appearances)
    reason <- tryCatch({
      if (end < start) stop("cutoff precedes season")
      if (year == current) {
        bundle <- dr_bundle(bundle_path, bundle_url)
        updated <- as.Date(bundle$time$update_time)
        if (length(updated) != 1L || is.na(updated) || updated > Sys.Date() ||
            updated < start)
          stop("bundle update date cannot verify the requested cutoff")
        end <- min(end, updated - 1)
        if (end < start) stop("bundle contains no complete day in this season")
        roster <- dr_bundle_daily_totals(bundle, dr_current_roster(bundle, year), end)
      } else {
        if (!matched_period && end < season_end)
          stop("historical workbook totals only verify the complete season")
        path <- sprintf("data/old/DreamLeague%d-%02d.%s", year %% 100L,
                        (year + 1L) %% 100L, if (year == 2019L) "xls" else "xlsx")
        if (!file.exists(path)) stop("historical Didsbury workbook missing")
        roster <- dr_workbook(path, year)
        if (matched_period) {
          period <- dr_matched_period(roster, ids, year, end)
          start <- period$start
          end <- period$end
          note <- paste0("Soccerbase match pages validated",
            if (start > as.Date(sprintf("%d-07-01", year)) || end < season_end)
              "; partial season" else "",
            if (length(period$errors))
              paste0("; unavailable entities: ", paste(period$errors, collapse = "; ")) else "",
            if (length(period$disagreements))
              paste0("; workbook goal-total disagreements: ",
                     paste(period$disagreements, collapse = "; ")) else "")
          result <- period$daily
        } else if (is.null(verified_appearances)) {
          roster <- dr_historical_snapshot(roster, year, ids)
        } else {
          if (year == 2025L) roster <- dr_historical_snapshot(roster, year, ids)
          checks <- as.data.frame(verified_appearances)
          cols <- c("season", "team", "position", "player", "bought2", "sold2", "SBapp")
          if (!all(cols %in% names(checks))) stop("appearance verification columns missing")
          checks <- checks[!is.na(checks$season) & checks$season == label, cols, drop = FALSE]
          for (col in c("team", "position", "player")) checks[[col]] <- dr_name(checks[[col]])
          for (col in c("bought2", "sold2")) checks[[col]] <- as.Date(checks[[col]])
          keys <- c("team", "position", "player", "bought2", "sold2")
          if (anyDuplicated(checks[keys])) stop("duplicate appearance verification tenure")
          roster_key <- do.call(paste, c(roster[keys], sep = "\r"))
          check_key <- do.call(paste, c(checks[keys], sep = "\r"))
          index <- match(roster_key, check_key)
          if (!"expected_apps" %in% names(roster)) roster$expected_apps <- NA_real_
          provided <- !is.na(index)
          roster$expected_apps[provided] <- suppressWarnings(as.numeric(checks$SBapp[index[provided]]))
          if ("expected_season_apps" %in% names(roster)) {
            # Independently supplied tenure counts supersede a stale or
            # incomplete whole-season scouting total for that tenure.
            roster$expected_season_apps[provided] <- NA_real_
            roster$expected_season_goals[provided] <- NA_real_
            attr(roster, "verification_blocker") <- NULL
          }
        }
      }
      if (!matched_period)
        result <- dr_reconstruct(roster, ids, year, end)
      corrections <- attr(result, "bundle_aet_corrections", exact = TRUE)
      if (!is.null(corrections) && corrections > 0L)
        note <- paste(corrections, "verified extra-time goalkeeper score correction(s)")
      daily[[length(daily) + 1L]] <- result
      NA_character_
    }, error = function(e) conditionMessage(e))
    included <- is.na(reason)
    if (is.null(roster) && year != current) {
      path <- sprintf("data/old/DreamLeague%d-%02d.%s", year %% 100L,
                      (year + 1L) %% 100L, if (year == 2019L) "xls" else "xlsx")
      if (file.exists(path)) roster <- tryCatch(dr_workbook_identities(path), error = function(e) NULL)
    }
    counts <- dr_match_counts(roster, ids)
    coverage[[length(coverage) + 1L]] <- data.frame(
      season = label, start = if (included) start else as.Date(NA),
      end = if (included) end else as.Date(NA),
      status = if (included) "complete" else "excluded",
      reason = if (included) note else reason,
      player_matched = counts$player_matched, player_total = counts$player_total,
      goalkeeper_matched = counts$goalkeeper_matched, goalkeeper_total = counts$goalkeeper_total,
      covered_days = if (included) as.integer(end - start) + 1L else 0L,
      season_days = as.integer(season_end - as.Date(sprintf("%d-07-01", year))) + 1L)
  }
  list(daily = if (length(daily)) do.call(rbind, daily) else dr_empty_daily(),
       coverage = do.call(rbind, coverage))
}
