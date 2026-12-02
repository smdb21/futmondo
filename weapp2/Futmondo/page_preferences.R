# Account-wide navigation preferences. See docs/page_preferences.md.
fm_navigation_pages <- function(is_admin = FALSE) {
  pages <- data.frame(
    tab = c("today", "league_transfers", "yourteam", "lineup", "players_in_championship", "rivals",
      "classification", "plots", "round_mvps", "notifications", "games", "picks", "duels", "stats_round", "admin"),
    label = c("Today's market", "League transfers", "My team", "Lineup", "Players", "Rivals",
      "Classification", "Trends", "Round awards", "Notifications", "Games", "Pick of the Round", "Squad Duels", "Stats Round", "Admin"),
    icon = c("bolt", "right-left", "users", "futbol", "table", "users-viewfinder", "trophy",
      "chart-column", "medal", "bell", "gamepad", "star", "people-arrows", "list-ol", "gears"),
    detail = c("Current market listings", "Completed signings and sales", "Squad and offers", "Formation and fixtures",
      "Compare league players", "Squads and finances", "Standings by round",
      "League trends and transfers", "Best XI and MVPs", "League activity", "Compete with league members", "Pick players for this round", "Compare full squads by player points", "Pick players for the round’s scoring category", "League administration"))
  pages <- pages[pages$tab != "lineup", , drop = FALSE]
  pages$label[pages$tab == "classification"] <- "Lineup & standings"
  pages$detail[pages$tab == "classification"] <- "Your lineups and league standings"
  pages$parent <- ifelse(pages$tab %in% c("picks","duels","stats_round"), "games", "login")
  pages
}

fm_saved_pages <- function(is_admin = FALSE) {
  pages <- fm_navigation_pages(is_admin)
  setdiff(pages$tab, pages$parent)
}

fm_page_store <- function(user_id, page = NULL, visited_at = NULL, owner = "") {
  if (!is.character(user_id) || length(user_id) != 1L || is.na(user_id) ||
      !grepl("^[A-Za-z0-9_-]{1,256}$", user_id, perl = TRUE))
    return(promises::promise_reject(simpleError("Invalid preference account")))
  if (!nzchar(get_sb_url()) || !nzchar(get_sb_key()))
    return(promises::promise_reject(simpleError("Page preference storage is not configured")))
  reading <- is.null(page)
  if (!reading && !page %in% fm_saved_pages(TRUE))
    return(promises::promise_reject(simpleError("Invalid preference page")))
  query <- if (reading) list(user_id = paste0("eq.", user_id), select = "page,visited_at", limit = "1") else
    list(on_conflict = "user_id")
  url <- httr::modify_url(paste0(sub("/$", "", get_sb_url()), "/rest/v1/user_page_preferences"), query = query)
  headers <- c(apikey = get_sb_key(), Authorization = paste("Bearer", get_sb_key()),
    `Content-Type` = "application/json", Prefer = "resolution=merge-duplicates,return=minimal")
  body <- if (reading) NULL else jsonlite::toJSON(list(user_id = user_id, page = page,
    visited_at = visited_at), auto_unbox = TRUE)
  # One asynchronous, bounded read supplies the Home shortcut.
  request <- if (reading) fm_async_read_http(url, "GET", body, headers,
    owner = owner, timeout = 8, priority = "interactive") else
    fm_async_http(url, "POST", body, headers, owner = owner, timeout = 8)
  parsed <- promises::then(request, function(response) {
    if (!reading) return(TRUE)
    tryCatch({
      text <- rawToChar(response$content)
      rows <- jsonlite::fromJSON(text, simplifyVector = FALSE)
      if (!grepl("^[[:space:]]*\\[", text) || !is.list(rows) || length(rows) > 1L ||
          (length(rows) && (!is.null(names(rows)) || !is.list(rows[[1L]]) ||
            !is.character(rows[[1L]]$page) || length(rows[[1L]]$page) != 1L || is.na(rows[[1L]]$page))))
        stop("Invalid page preference response")
      if (length(rows)) rows[[1L]] else NULL
    }, error = function(error) stop(resource_failure(resource = "user_page_preferences", category = "parser")))
  })
  promises::then(parsed, identity, function(error) {
    promises::promise_reject(resource_log_failure(error, "user_page_preferences"))
  })
}

fm_page_preferences <- function(session, login_token, page, is_admin,
                                store = fm_page_store) {
  last_page <- shiny::reactiveVal(NULL)
  issue <- shiny::reactiveVal(NULL)
  generation <- 0L
  closed <- FALSE
  state <- NULL
  current <- function(s) !closed && identical(s$generation, generation)
  report <- function(s, value) if (current(s)) issue(value)
  save <- function(s) {
    if (s$inflight || is.null(s$pending)) return(invisible(NULL))
    value <- s$pending
    s$pending <- NULL
    s$inflight <- TRUE
    failed <- function(error) {
      s$inflight <- FALSE
      if (is.null(s$pending)) s$pending <- value
      report(s, "save")
      NULL
    }
    promises::then(store(s$user_id, value$page, value$visited_at,
      owner = paste0(session$token, ":page-save")), function(ok) {
        s$inflight <- FALSE
        if (!isTRUE(ok)) return(failed(NULL))
        s$saved <- value$page
        report(s, NULL)
        save(s)
      }, failed)
    invisible(NULL)
  }
  restore <- function(s) {
    s$loading <- TRUE
    promises::then(store(s$user_id, owner = session$token), function(row) {
      if (!current(s)) return(NULL)
      s$loading <- FALSE
      if (s$navigated) return(NULL)
      report(s, NULL)
      saved <- if (is.list(row)) row$page else NULL
      if (identical(saved, "lineup")) saved <- "classification"
      s$saved <- saved
      if (is.character(saved) && length(saved) == 1L && !is.na(saved) &&
          saved %in% fm_saved_pages(shiny::isolate(is_admin()))) last_page(saved)
      NULL
    }, function(error) {
      if (!current(s)) return(NULL)
      s$loading <- FALSE
      if (!s$navigated) report(s, "load")
      NULL
    })
    invisible(NULL)
  }
  shiny::observeEvent(login_token(), {
    token <- login_token()
    user_id <- if (valid_login(token)) as.character(token[["userid"]]) else NULL
    if (!is.null(state) && identical(state$user_id, user_id)) return()
    generation <<- generation + 1L
    state <<- NULL
    last_page(NULL)
    issue(NULL)
    if (is.null(user_id)) return()
    s <- new.env(parent = emptyenv())
    s$user_id <- user_id; s$generation <- generation
    s$initial_input <- shiny::isolate(page())
    s$saved <- NULL; s$pending <- NULL; s$inflight <- FALSE
    s$navigated <- FALSE; s$loading <- FALSE
    state <<- s
    restore(s)
  }, ignoreNULL = FALSE, priority = 100)
  shiny::observeEvent(page(), {
    s <- state
    if (is.null(s) || !valid_login(shiny::isolate(login_token()))) return()
    value <- page()
    if (identical(value, "lineup")) value <- "classification"
    if (!value %in% fm_saved_pages(shiny::isolate(is_admin()))) return()
    if (s$loading && !s$navigated && identical(value, s$initial_input)) return()
    s$navigated <- TRUE
    last_page(value)
    if (identical(value, s$saved) && is.null(s$pending) && !s$inflight) return()
    s$pending <- list(page = value,
      visited_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"))
    save(s)
  }, ignoreInit = TRUE)
  shiny::observeEvent(session$input$retry_page_preference, {
    s <- state
    if (is.null(s)) return()
    if (identical(issue(), "load")) restore(s) else save(s)
  })
  session$onSessionEnded(function() { closed <<- TRUE; generation <<- generation + 1L })
  session$output$page_preference_status <- shiny::renderUI({
    problem <- issue()
    if (is.null(problem)) return(NULL)
    fm_info(error=TRUE, class = "startup-feedback",
      fm_msg(if (identical(problem, "load")) "home.saved_page_failed" else "home.last_page_failed"),
      shiny::actionButton("retry_page_preference", fm_msg("ui.retry")))
  })
  list(last_page = last_page)
}
