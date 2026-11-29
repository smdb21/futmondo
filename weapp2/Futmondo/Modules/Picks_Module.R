# League-scoped Pick of the Round. The browser supplies selections only.
pick_ids <- function(x) as.character(unlist(x, use.names = FALSE))
pick_field <- function(rows, key) vapply(rows, function(r) as.character(r[[key]]), character(1))
pick_stamp <- function(x) format(fm_time(x), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")
pick_count_valid <- function(n) length(n) == 1L && is.numeric(n) && is.finite(n) &&
  n >= 1 && n <= .Machine$integer.max && n == floor(n)

pick_rpc <- function(name, args, owner) {
  key <- get_sb_key()
  if (!nzchar(key) || !nzchar(get_sb_url()) || isTRUE(getOption("futmondo.offline")))
    return(promises::promise_reject(simpleError("Game storage unavailable")))
  request <- fm_async_http(paste0(get_sb_url(), "/rest/v1/rpc/", name), "POST",
    jsonlite::toJSON(args, auto_unbox = TRUE, null = "null"),
    c(apikey = key, Authorization = paste("Bearer", key), `Content-Type` = "application/json"),
    owner = owner, timeout = 8)
  promises::then(request, function(resp) {
    value <- jsonlite::fromJSON(rawToChar(resp$content), simplifyVector = FALSE)
    if (!is.list(value) || is.null(names(value))) stop("Invalid game response")
    value
  })
}

pick_catalog <- function(state, directory) {
  rows <- state$data
  if (!identical(state$status, "ok") || !is.null(state$error) || !is.data.frame(rows) ||
      !isTRUE(attr(rows, "complete")) || !all(c("id","name","teamId") %in% names(rows))) return(NULL)
  rows <- as.data.frame(rows)
  rows$club <- as.character(rows$teamId)
  rows$id <- as.character(rows$id)
  rows$name <- as.character(rows$name)
  if (anyNA(rows$id) || any(!nzchar(rows$id)) || anyDuplicated(rows$id) ||
      anyNA(rows$name) || any(!nzchar(rows$name))) return(NULL)
  if (anyNA(rows$club) || any(!nzchar(rows$club))) return(NULL)
  clubs <- directory$data
  if (!identical(directory$status, "ok") || !is.null(directory$error) ||
      !is.data.frame(clubs) || !nrow(clubs) || identical(attr(clubs, "complete"), FALSE) ||
      !all(c("teamId","team") %in% names(clubs))) return(NULL)
  ids <- as.character(clubs$teamId)
  labels <- trimws(as.character(clubs$team))
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
      anyNA(labels) || any(!nzchar(labels)) || any(labels == ids)) return(NULL)
  # The player feed can retain players whose club is outside the championship.
  index <- match(rows$club, ids)
  rows <- rows[!is.na(index), , drop = FALSE]
  rows$club_label <- labels[index[!is.na(index)]]
  if (!nrow(rows)) return(NULL)
  roles <- as.character(rows$role %||% rep(NA_character_, nrow(rows)))
  unique_roles <- unique(roles)
  positions <- analytics_player_positions(data.frame(role=unique_roles), multiposition=FALSE)
  codes <- vapply(positions, function(x) if (length(x)) x[[1]] else NA_character_, character(1))
  data.frame(id=rows$id, name=rows$name, club=rows$club, club_label=rows$club_label,
    position=unname(codes[match(roles, unique_roles)]))
}

pick_positions_valid <- function(pool, ids) {
  positions <- vapply(pool[ids], function(p) fm_scalar(p$position, ""), character(1))
  all(positions %in% c("GK","DEF","MID","FWD")) && !anyDuplicated(positions)
}

pick_report <- function(state, calendar) {
  rounds <- state$rounds
  members <- state$members
  accounts <- pick_field(members, "account")
  labels <- setNames(pick_field(members, "label"), accounts)
  season <- setNames(numeric(length(accounts)), accounts)
  pending <- setNames(logical(length(accounts)), accounts)
  known_totals <- setNames(integer(length(accounts)), accounts)
  scores <- dplyr::bind_rows(state$scores)
  entries <- state$entries
  details <- list()
  finished <- calendar$round_id[calendar$is_finished %in% TRUE]
  for (r in rounds) {
    if (is.null(r$required)) next
    id <- r$round_id
    played <- Filter(function(e) identical(e$round, id), entries)
    if (!length(played)) next
    observed <- if (nrow(scores)) scores[scores$round == id, , drop = FALSE] else scores
    lines <- lapply(played, function(e) {
      ids <- pick_ids(e$players)
      indices <- match(ids, observed$id)
      points <- if (is.null(observed$points)) rep(NA_real_, length(ids)) else observed$points[indices]
      total <- if (all(is.finite(points))) sum(points) else NA_real_
      final <- id %in% finished && is.finite(total) && !any(observed$status[indices] %in% "provisional")
      if (is.finite(total)) {
        season[e$account] <<- season[e$account] + total
        known_totals[e$account] <<- known_totals[e$account] + 1L
      }
      pending[e$account] <<- pending[e$account] || !final
      list(account = e$account, label = labels[[e$account]], players = ids, points = points,
        total = total, final = final)
    })
    totals <- vapply(lines, `[[`, numeric(1), "total")
    lines <- lines[order(totals, decreasing = TRUE, na.last = TRUE)]
    final <- all(vapply(lines, `[[`, logical(1), "final"))
    winners <- if (final) pick_field(Filter(function(line) line$total == max(totals), lines), "label") else character()
    details[[id]] <- list(lines = lines, final = final, winners = winners)
  }
  season[pending & known_totals == 0L] <- NA_real_
  table <- data.frame(Rank = rank(-season, ties.method = "min", na.last = "keep"), Manager = unname(labels),
    Points = unname(season), Status = ifelse(pending, "Provisional", ""), row.names = NULL)
  list(rounds = details, standings = table[order(table$Rank, table$Manager), , drop = FALSE])
}

pick_section_tile <- function(ns, section, glyph, label, disabled = FALSE) {
  tags$button(type = "button", class = "fm-home-tile", disabled = if (disabled) "disabled",
    `data-input` = ns("open_section"), `data-section` = section,
    onclick = "Shiny.setInputValue(this.dataset.input,this.dataset.section,{priority:'event'})",
    tags$span(class = "fm-home-icon", `aria-hidden` = "true", icon(glyph)),
    tags$span(class = "fm-home-tile-copy", tags$strong(fm_msg(label))))
}

picks_UI <- function(id) {
  ns <- NS(id)
  tags$div(`data-fm-game` = "picks", singleton(tags$head(includeScript("www/pick-exclusions.js"))),
    tags$h2(fm_msg("picks.title")), uiOutput(ns("notice")),
    conditionalPanel("!output.section || output.section === 'menu'", ns = ns,
      tags$nav(class = "fm-home-grid", `aria-label` = fm_message_text("picks.title"),
        `data-fm-aria-label` = "picks.title",
        pick_section_tile(ns, "standings", "trophy", "picks.season_standings"),
        pick_section_tile(ns, "entry", "star", "picks.make_picks"),
        pick_section_tile(ns, "results", "users", "picks.other_picks"),
        uiOutput(ns("config_tile"), class = "fm-game-config-tile"),
        pick_section_tile(ns, "instructions", "book-open", "picks.instructions"))),
    conditionalPanel("output.section && output.section !== 'menu'", ns = ns,
      actionButton(ns("back"), fm_msg("picks.game_menu"), icon = icon("arrow-left")),
      conditionalPanel("['entry', 'results', 'config'].includes(output.section)", ns = ns, uiOutput(ns("choose"))),
      conditionalPanel("output.section === 'entry'", ns = ns,
        tags$h3(fm_msg("picks.make_picks")), uiOutput(ns("entry"))),
      conditionalPanel("output.section === 'results'", ns = ns,
        tags$h3(fm_msg("picks.other_picks")), uiOutput(ns("results"))),
      conditionalPanel("output.section === 'standings'", ns = ns,
        tags$h3(fm_msg("picks.season_standings")), uiOutput(ns("standings"))),
      conditionalPanel("output.section === 'instructions'", ns = ns,
        tags$h3(fm_msg("picks.instructions")),
        tags$ol(tags$li(fm_msg("picks.instructions_choose")), tags$li(fm_msg("picks.instructions_save")),
          tags$li(fm_msg("picks.instructions_reveal")), tags$li(fm_msg("picks.instructions_score")))),
      conditionalPanel("output.section === 'config'", ns = ns,
        tags$h3(fm_msg("picks.configuration")), uiOutput(ns("settings")), uiOutput(ns("draft")))),
    actionButton(ns("retry"), fm_msg("picks.reload_game")))
}

picks_Server <- function(id, login, league, team, team_name, page, calendar, refresh, store = pick_rpc) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    context <- reactive({
      auth <- login()
      if (!valid_login(auth)) return(NULL)
      league_context_revision()
      ctx <- resource_context(auth, league(), team())
      ctx[c("account_id","championship_id","season","competition_id","scoring_version")]
    })
    view <- reactiveVal(NULL)
    summary <- reactiveVal(NULL)
    scoring <- reactiveVal(list())
    message <- reactiveVal("")
    visited <- reactiveVal(NULL)
    busy <- reactiveVal(FALSE)
    reload <- reactiveVal(0L)
    chosen <- reactiveVal(NULL)
    active <- reactive(identical(page(), "picks"))
    selected_section <- reactiveVal("menu")
    admin <- reactive(isTRUE(view()$admin) && !is.null(visited()) && identical(context(), visited()))
    section <- reactive({
      value <- selected_section()
      if (!active() || (value == "config" && !admin())) "menu" else value
    })
    observeEvent(active(), { if (!active()) selected_section("menu") }, ignoreNULL = FALSE)
    observeEvent(input$open_section, {
      value <- input$open_section
      req(active(), value %in% c("standings", "entry", "results", "config", "instructions"), value != "config" || admin())
      selected_section(value)
    })
    observeEvent(input$back, selected_section("menu"))
    output$section <- renderText(section())
    outputOptions(output, "section", suspendWhenHidden = FALSE)
    output$config_tile <- renderUI(pick_section_tile(ns, "config", if (admin()) "gear" else "lock",
      "picks.configuration", disabled = !admin()))
    owner <- paste0(session$token, ":picks")
    serial <- 0L
    closed <- FALSE
    session$onSessionEnded(function() { closed <<- TRUE })
    matches <- function(ctx) !closed && identical(isolate(context()), ctx)
    bump <- function() reload(isolate(reload()) + 1L)
    args <- function(ctx) list(p_actor = ctx$account_id, p_league = ctx$championship_id, p_season = ctx$season)
    visit <- function(ctx) {
      promises::then(store("pick_change", c(args(ctx), list(p_action = "visit",
        p_data = list(label = fm_scalar(team_name(), ctx$account_id)))), owner), function(v) {
        if (matches(ctx)) {
          if (isTRUE(v$ok)) visited(ctx) else message(v$error %||% "Membership could not be verified.")
        }
        NULL
      }, function(e) { if (matches(ctx)) message("Game membership could not be loaded. Reload to retry."); NULL })
    }
    observeEvent(context(), {
      ctx <- context()
      selected_section("menu")
      visited(NULL); view(NULL); summary(NULL); scoring(list()); chosen(NULL); busy(FALSE); message("")
      if (!is.null(ctx)) visit(ctx)
    }, ignoreNULL = FALSE)
    refresh_game <- function() {
      if (is.null(isolate(visited()))) visit(req(isolate(context()))) else bump()
    }
    observeEvent(input$retry, refresh_game())
    read_game <- function() {
      ctx <- visited()
      target <- chosen()
      home <- identical(page(), "games")
      reload()
      if (is.null(ctx) || !identical(ctx, context()) || (!home && !active())) return()
      if (!is.null(refresh)) refresh()
      serial <<- serial + 1L
      seq <- serial
      current <- function() matches(ctx) && seq == serial && (if (home) identical(isolate(page()), "games") else isTRUE(isolate(active())))
      promises::then(store("pick_read", c(args(ctx), list(p_round = if (home) NULL else target,
        p_home = home)), owner), function(v) {
        if (!current()) return(NULL)
        if (!is.null(v$error)) { view(NULL); summary(NULL); message(v$error); return(NULL) }
        if (home) summary(v) else {
          scoring(v[c("scores","entries")])
          view(v[setdiff(names(v), c("scores","entries"))])
        }
        message("")
        NULL
      }, function(e) {
        if (current()) { view(NULL); summary(NULL); message("Game data could not be loaded. Reload to retry.") }
        NULL
      })
    }
    observe(read_game())
    # Adopt score corrections while the revealed round is on screen.
    observe({
      req(active(), isTRUE(view()$locked))
      calendar()
      isolate(bump())
    })

    # Wake once at the nearest published deadline, including when viewing an older round.
    observe({
      home <- identical(page(), "games")
      if (!home && !active()) return()
      s <- if (home) summary() else view()
      open <- if (home) list(s) else s$rounds
      dates <- vapply(Filter(function(r) !is.null(r$required) && !isTRUE(r$locked), open),
        `[[`, character(1), "deadline")
      if (!length(dates)) return()
      seconds <- min(as.numeric(fm_time(dates))) - as.numeric(Sys.time())
      if (seconds <= 0) {
        bump()
        # Database time decides the lock, even when app and database clocks differ.
        invalidateLater(5000L, session)
      } else invalidateLater(min(.Machine$integer.max, ceiling(seconds * 1000) + 1), session)
    })
    output$notice <- renderUI({
      status <- message()
      if (inherits(status, "shiny.tag") || nzchar(status)) tags$p(role = "status", fm_known_message(status))
    })
    home_text <- reactive({
      s <- summary()
      if (!identical(context(), visited()) || is.null(s)) return(fm_known_message(if (is.character(message()) && nzchar(message())) message() else "Loading round…"))
      if (is.null(s$required)) return(fm_msg("picks.no_published_round"))
      tagList(fm_msg("picks.home", round=s$number, count=s$required, date=fm_date_arg(s$deadline)), " · ",
        fm_known_message(if (!is.null(s$own)) "Entry saved" else if (isTRUE(s$locked)) "No pick" else "Choose players"))
    })
    current <- reactive({ req(active(), identical(context(), visited())); req(view()) })
    future_rounds <- resource_display_source(session, function() {
      req(active(), isTRUE(current()$admin))
      rows <- calendar()
      if (!is.data.frame(rows) || !all(c("round_id","round_number","first_kickoff") %in% names(rows))) return(data.frame())
      good <- fm_time(rows$first_kickoff) > Sys.time() & is.finite(rows$round_number) &
        !rows$is_finished %in% TRUE & !rows$round_id %in% rows$round_id[rows$partially_played %in% TRUE]
      data.frame(round_id=rows$round_id[which(good)], round_number=rows$round_number[which(good)],
        first_kickoff=rows$first_kickoff[which(good)])
    })
    output$choose <- renderUI({
      s <- current()
      configuring <- section() == "config" && admin()
      rounds <- if (configuring) s$rounds else Filter(function(r) !is.null(r$required), s$rounds)
      all <- setNames(pick_field(rounds, "round_id"), paste("Round", pick_field(rounds, "number"))[seq_along(rounds)])
      if (configuring) {
        rows <- future_rounds()
        if (nrow(rows)) all <- c(all, setNames(rows$round_id, paste("Round", rows$round_number)))
      }
      all <- all[!duplicated(all)]
      if (!length(all)) return(tags$p(fm_msg("picks.no_published_round_yet")))
      preferred <- intersect(c(chosen(), s$round_id, unname(all)), unname(all))[1]
      selectInput(ns("round"), fm_known_message("Round"), all, selected = preferred)
    })
    observeEvent(input$round, {
      if (active() && !identical(chosen(), input$round)) chosen(input$round)
    })
    target <- reactive({ req(input$round, identical(input$round, chosen())); input$round })
    rule <- reactive({
      id <- target()
      found <- Filter(function(r) identical(r$round_id, id), current()$rounds)
      if (length(found)) found[[1]] else NULL
    })
    # Stamp each action with the displayed league, round and saved revisions.
    stamp <- function(action) {
      s <- current(); ctx <- context()
      round <- chosen() %||% ""
      config <- Filter(function(r) identical(r$round_id,round), s$rounds)
      revision <- if (length(config)) config[[1]]$revision else 0L
      paste(ctx$account_id, ctx$championship_id, ctx$season, round, s$default_count, isTRUE(s$default_positions),
        revision, s$own$revision %||% 0L, action, sep = "/")
    }
    pick_button <- function(action, label, disabled = FALSE) tags$button(type = "button",
      class = "btn btn-default", disabled = if (disabled) "disabled", `data-input` = ns("command"),
      `data-action` = action, `data-stamp` = stamp(action), onclick =
        "Shiny.setInputValue(this.dataset.input,{action:this.dataset.action,stamp:this.dataset.stamp},{priority:'event'})", fm_known_message(label))
    output$entry <- renderUI({
      s <- current()
      if (!identical(s$round_id, target()) || is.null(s$required)) return(NULL)
      info <- tagList(tags$p(fm_msg("picks.cutoff", count=s$required, date=fm_date_arg(s$deadline))),
        if (isTRUE(s$distinct_positions)) tags$p(fm_msg("picks.position_rule")))
      if (isTRUE(s$locked)) return(tagList(info, tags$p(fm_msg("picks.entries_closed"))))
      pool <- s$pool
      labels <- vapply(pool, function(p) paste(c(p$name, p$club_label,
        if (isTRUE(s$distinct_positions)) p$position), collapse = " · "), character(1))
      tagList(info, selectizeInput(ns("players"), fm_msg("picks.your_players"), setNames(names(pool), labels),
        selected = pick_ids(s$own$players), multiple = TRUE, options = list(maxItems = s$required)),
        if (!is.null(s$own)) tags$p(fm_msg("picks.saved_entry"), paste(labels[pick_ids(s$own$players)], collapse = ", ")),
        uiOutput(ns("submit")))
    })
    output$submit <- renderUI({
      s <- current(); n <- length(unique(input$players))
      req(s$required)
      valid <- !isTRUE(s$distinct_positions) || pick_positions_valid(s$pool, input$players)
      tagList(tags$p(fm_msg("picks.progress", count=n, required=s$required)),
        if (!valid) tags$p(role="status", fm_msg("picks.position_conflict")),
        pick_button("entry", "Save entry", n != s$required || !valid || busy()))
    })
    report <- reactive({ pick_report(c(current(), scoring()), calendar()) })
    output$results <- renderUI({
      s <- current()
      req(identical(s$round_id, target()), s$required)
      if (!isTRUE(s$locked)) return(tags$p(fm_msg("picks.private_until", date = fm_date_arg(s$deadline))))
      detail <- report()$rounds[[target()]]
      played <- pick_field(detail$lines, "account")
      missed <- Filter(function(m) !(m$account %in% played) && fm_time(m$joined) <= fm_time(s$deadline), s$members)
      tagList(tags$h3(fm_msg("picks.round_results")), if (!length(played)) tags$p(fm_msg("picks.no_entries")),
        lapply(detail$lines, function(line) {
          labels <- vapply(line$players, function(id) s$pool[[id]]$name, character(1))
          tags$p(tags$strong(line$label), " · ", if (is.finite(line$total)) line$total else "Pending",
            tags$br(), paste(labels, ifelse(is.finite(line$points), line$points, "Pending"), collapse = ", "))
        }), lapply(missed, function(m) tags$p(m$label, " · ", fm_known_message("No pick"))),
        if (isTRUE(detail$final)) {
          result <- fm_msg("picks.result", round=s$number, winners=paste(detail$winners, collapse=" & "),
            points=detail$lines[[1]]$total)
          tagList(tags$p(result), tags$button(type="button", class="btn btn-default",
            onclick="const result=this.previousElementSibling.textContent; (navigator.clipboard?navigator.clipboard.writeText(result):Promise.reject()).catch(()=>window.prompt(this.textContent,result))",
            fm_known_message("Copy result")))
        } else if (length(played)) tags$p(fm_msg("picks.provisional_results_winner_pending")))
    })

    output$standings <- renderUI({
      table <- report()$standings
      tags$div(class="table-responsive", tags$table(class="table table-condensed",
        tags$thead(tags$tr(lapply(names(table), function(n) tags$th(scope="col",fm_known_message(n))))),
        tags$tbody(lapply(seq_len(nrow(table)), function(i) tags$tr(
          tags$td(if (is.finite(table$Rank[i])) table$Rank[i] else "—"), tags$td(table$Manager[i]),
          tags$td(if (is.finite(table$Points[i])) table$Points[i] else fm_known_message("Pending")),
          tags$td(fm_known_message(table$Status[i])))))))
    })
    output$settings <- renderUI({
      s <- current()
      if (!isTRUE(s$admin)) return(NULL)
      members <- Filter(function(m) isTRUE(m$active), s$members)
      labels <- vapply(members, function(m) paste0(m$label, if (m$admin) " (admin)"), character(1))
      tags$details(tags$summary(fm_msg("picks.league_settings_and_admins")),
        numericInput(ns("default_count"), fm_msg("picks.default_players_per_manager"), s$default_count, min = 1, step = 1),
        checkboxInput(ns("default_positions"), fm_msg("picks.position_setting"), isTRUE(s$default_positions)),
        uiOutput(ns("save_default")),
        selectInput(ns("member"), fm_msg("picks.league_member"), setNames(pick_field(members,"account"),labels)),
        pick_button("grant","Appoint admin"), pick_button("revoke","Remove admin role"))
    })
    output$save_default <- renderUI({
      valid_count <- pick_count_valid(input$default_count)
      too_many <- isTRUE(input$default_positions) && valid_count && input$default_count > 4L
      tagList(if (too_many) tags$p(fm_msg("picks.position_limit")),
        pick_button("default", "Save league default", !valid_count || too_many || busy()))
    })
    editing_draft <- reactive(section() == "config" && admin() && is.null(rule()$required))
    catalog_read <- factual_read_adapter(session, "get_championship_players", login, league, team,
      is_active = editing_draft, state_only = TRUE)
    directory_read <- factual_read_adapter(session, "get_real_clubs", login, league, team,
      is_active = editing_draft, state_only = TRUE)
    catalog_state <- reactive({ req(editing_draft()); catalog_read(login = login(), championship_id = league()) })
    directory_state <- reactive({ req(editing_draft()); directory_read(login = login(), championship_id = league()) })
    catalog <- resource_display_source(session, function() pick_catalog(catalog_state(), directory_state()))
    previous <- reactive({
      rows <- future_rounds()
      number <- rows$round_number[match(target(),rows$round_id)]
      prior <- Filter(function(r) isTRUE(r$number < number) && !is.null(r$required), current()$rounds)
      if (length(prior)) tail(prior, 1)[[1]]
    })
    output$draft <- renderUI({
      s <- current()
      if (!isTRUE(s$admin) || !is.null(rule()$required)) return(NULL)
      dates <- future_rounds()
      if (!target() %in% dates$round_id) return(tags$p(fm_msg("picks.waiting_for_a_verified_future_first_kickoff")))
      all <- catalog()
      if (is.null(all)) return(tags$p(fm_msg("picks.waiting_for_clubs_and_players")))
      cfg <- rule()
      clubs <- unique(all[,c("club","club_label")])
      selected_clubs <- intersect(pick_ids(cfg$clubs), clubs$club)
      player_labels <- setNames(all$id, paste(all$name, all$club_label, sep = " · "))
      tagList(tags$h3(fm_msg("picks.round_setup")),
        if (!is.null(previous())) actionButton(ns("copy"), fm_msg("picks.copy_last_round")),
        selectizeInput(ns("clubs"), fm_msg("picks.eligible_clubs"), choices = setNames(clubs$club, clubs$club_label),
          multiple = TRUE, selected = selected_clubs),
        selectizeInput(ns("exclude"), fm_msg("picks.exclude_players"), multiple = TRUE,
          choices = split(player_labels, all$club),
          selected = intersect(pick_ids(cfg$exclusions), all$id[all$club %in% selected_clubs]),
          options = list(clubsInput = ns("clubs"), onInitialize = I("function() { fmPickExclusions(this); }"))),
        checkboxInput(ns("override_on"), fm_msg("picks.override_the_league_pick_count_for_this_round"), !is.null(cfg$count_override)),
        conditionalPanel("input.override_on", ns = ns,
          numericInput(ns("override"), fm_msg("picks.players_per_manager_this_round"), cfg$count_override %||% s$default_count, min = 1, step = 1)),
        uiOutput(ns("preview")))
    })
    observeEvent(input$copy, {
      prev <- req(previous()); all <- req(catalog())
      clubs <- pick_ids(prev$clubs); exclusions <- pick_ids(prev$exclusions)
      available <- all$id[all$club %in% clubs]
      gone <- c(setdiff(clubs, all$club), setdiff(exclusions, available))
      message(if (length(gone)) fm_msg("picks.unavailable", items=paste(gone, collapse=", ")) else "")
      updateSelectizeInput(session, "clubs", selected = intersect(clubs,all$club))
      updateSelectizeInput(session, "exclude", selected = intersect(exclusions, available))
      updateCheckboxInput(session, "override_on", value = !is.null(prev$count_override))
      updateNumericInput(session, "override", value = prev$count_override %||% current()$default_count)
    })
    club_players <- reactive({
      all <- req(catalog())
      all[all$club %in% input$clubs, , drop = FALSE]
    })
    excluded_players <- reactive(intersect(as.character(input$exclude), club_players()$id))
    eligible <- reactive({
      rows <- club_players()
      rows[!rows$id %in% excluded_players(), , drop = FALSE]
    })
    count <- reactive(if (isTRUE(input$override_on)) input$override else current()$default_count)
    output$preview <- renderUI({
      rows <- eligible(); n <- count()
      valid <- pick_count_valid(n)
      position_rule <- isTRUE(current()$default_positions)
      missing <- is.na(rows$position)
      covered <- length(unique(rows$position[!missing]))
      positions_ok <- !position_rule || (!any(missing) && valid && covered >= n)
      clubs <- unique(club_players()[, c("club","club_label")])
      tagList(tags$p(if (valid) fm_msg(if (isTRUE(input$override_on)) "picks.count_override" else "picks.count_default", count=n)
        else fm_msg("picks.enter_a_positive_whole_number")),
        if (position_rule) tags$p(fm_msg("picks.position_coverage", count=covered)),
        if (position_rule && any(missing)) tags$p(fm_msg("picks.unverified_roles",
          players=paste(rows$name[missing], collapse=", "))),
        if (position_rule && valid && covered<n) tags$p(fm_msg("picks.position_shortfall")),
        tags$details(tags$summary(fm_msg("picks.eligible", count=nrow(rows))),
          lapply(seq_len(nrow(clubs)), function(i) {
            players <- rows[rows$club == clubs$club[i], , drop=FALSE]
            names <- if (position_rule) ifelse(is.na(players$position), players$name,
              paste(players$name, players$position, sep=" · ")) else players$name
            tags$p(tags$strong(paste0(clubs$club_label[i], " (", length(names), ") ")), paste(names, collapse = ", "))
          })),
        if (valid && nrow(rows)<n) tags$p(fm_msg("picks.shortfall", count=n-nrow(rows))),
        tags$p(fm_msg("picks.publishing_freezes_the_pool_pick_count_and_first_kickoff_deadline")),
        pick_button("draft","Save draft", !valid || busy()), pick_button("publish","Publish round",
          !valid || nrow(rows)<n || !positions_ok || busy()))
    })
    observeEvent(input$command, {
      cmd <- input$command; action <- cmd$action; ctx <- req(visited())
      req(active(), identical(ctx,context()), !busy(), is.character(action), identical(cmd$stamp, stamp(action)))
      s <- current()
      req(if (identical(action, "entry")) section() == "entry" else section() == "config" && admin())
      payload <- switch(action,
        default = { req(pick_count_valid(input$default_count)); list(count=input$default_count,previous=s$default_count,
          distinct_positions=isTRUE(input$default_positions),previous_positions=isTRUE(s$default_positions)) },
        grant = , revoke = list(account=req(input$member),admin=identical(action,"grant")),
        entry = {
          req(identical(s$round_id,target()), !isTRUE(s$locked), length(unique(input$players))==s$required,
            !isTRUE(s$distinct_positions) || pick_positions_valid(s$pool,input$players))
          list(round_id=target(), players=I(input$players), revision=s$own$revision %||% 0L)
        },
        draft = , publish = {
          req(isTRUE(s$admin), is.null(rule()$required),pick_count_valid(count()))
          dates <- future_rounds()
          row <- dates[dates$round_id==target(), , drop=FALSE]
          req(nrow(row)==1L)
          kickoff <- fm_time(row$first_kickoff)
          fixtures <- lineup_fixture_view(calendar(), list(id=target()), ctx)
          if (!isTRUE(fixtures$complete) || isTRUE(fixtures$stale) ||
              !isTRUE(kickoff > Sys.time()) || !isTRUE(min(fm_time(fixtures$rows$kickoff)) == kickoff)) {
            message("A complete, current fixture schedule is required to save the round."); return()
          }
          rows <- eligible(); state <- catalog_state()
          if (action=="publish" && (nrow(rows)<count() || identical(state$freshness,"stale") ||
              identical(directory_state()$freshness,"stale"))) {
            message("Publication needs a current catalog with enough eligible players."); return()
          }
          fields <- c("name","club","club_label")
          if (isTRUE(s$default_positions)) fields <- c(fields, "position")
          pool <- setNames(lapply(seq_len(nrow(rows)), function(i) as.list(rows[i,fields,drop=FALSE])), rows$id)
          list(round_id=target(), number=row$round_number, deadline=pick_stamp(kickoff),
            competition_id=ctx$competition_id, scoring_version=ctx$scoring_version,
            clubs=I(intersect(as.character(input$clubs), catalog()$club)), exclusions=I(excluded_players()),
            override=if(isTRUE(input$override_on)) count(), expected=count(), expected_positions=isTRUE(s$default_positions),
            revision=rule()$revision %||% 0L, source_at=pick_stamp(state$observed_at),
            pool=if(action=="publish") pool)
        })
      req(!is.null(payload))
      op <- if (action %in% c("grant","revoke")) "role" else action
      busy(TRUE); message("Saving…")
      promises::then(store("pick_change", c(args(ctx),list(p_action=op,p_data=payload)),owner), function(v) {
        if (matches(ctx)) {
          busy(FALSE)
          if (isTRUE(v$ok)) { showNotification(fm_known_message("Saved"), type="message"); bump() } else message(v$error %||% "Save was not confirmed. Reload the game.")
        }
        NULL
      }, function(e) {
        if (matches(ctx)) { busy(FALSE); message("Save could not be confirmed. Reload to check the stored value.") }
        NULL
      })
    })
    list(home = home_text, refresh = refresh_game)
  })
}
