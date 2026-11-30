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
  logos <- as.character(clubs$logo[match(rows$club, ids)] %||% rep(NA_character_, nrow(rows)))
  missing <- is.na(logos) | !nzchar(logos)
  if ("logo" %in% names(rows)) logos[missing] <- as.character(rows$logo[missing])
  data.frame(id=rows$id, name=rows$name, club=rows$club, club_label=rows$club_label,
    position=unname(codes[match(roles, unique_roles)]), logo=logos)
}

# One club record per selector. Player rows carry only a club ID and primary role.
pick_display <- function(rows) {
  clubs <- rows[!duplicated(rows$club), c("club", "club_label", "logo"), drop=FALSE]
  keys <- vapply(clubs$club_label, get_team_image_name, character(1), USE.NAMES=FALSE)
  logos <- ifelse(is.na(clubs$logo) | !nzchar(clubs$logo), keys, clubs$logo)
  crests <- vapply(logos, lineup_fixture_crest_url, character(1), USE.NAMES=FALSE)
  list(clubs=setNames(lapply(seq_len(nrow(clubs)), function(i)
    list(name=clubs$club_label[i], key=keys[i], crest=crests[i])), clubs$club),
    players=setNames(lapply(seq_len(nrow(rows)), function(i)
      c(rows$club[i], if (rows$position[i] %in% c("GK","DEF","MID","FWD")) rows$position[i] else "unknown")), rows$id))
}

pick_select_options <- function(display) {
  list(pickClubs=display$clubs, pickPlayers=display$players, maxOptions=50L,
    render=I("fmPickRender()"))
}

pick_player_tags <- function(rows, display, points=NULL) {
  if (!nrow(rows)) return(NULL)
  esc <- htmltools::htmlEscape
  roles <- ifelse(rows$position %in% c("GK","DEF","MID","FWD"), tolower(rows$position), "unknown")
  keys <- paste0("picks.role_", roles)
  codes <- unique(keys)
  labels <- vapply(codes, fm_message_text, character(1))
  crest <- vapply(display$clubs, `[[`, character(1), "crest")[rows$club]
  htmltools::HTML(paste0('<span class="fm-pick-player"><img loading="lazy" width="20" height="20" alt="',
    esc(rows$club_label, attribute=TRUE), '" src="', esc(unname(crest), attribute=TRUE), '"><span>',
    esc(rows$name), '</span><small data-fm-msg="', keys, '">', labels[keys], '</small>',
    if (!is.null(points)) ifelse(is.finite(points), paste0('<b>', points, '</b>'),
      paste0('<b data-fm-msg="picks.pending">', fm_message_text("picks.pending"), '</b>')) else '',
    '</span>', collapse=" "))
}

pick_roles <- c("GK", "DEF", "MID", "FWD")

pick_round_mode <- function(round, default_distinct=FALSE) {
  if (!is.null(round$position_mode)) return(round$position_mode)
  distinct <- if (is.null(round$required)) default_distinct else round$distinct_positions
  if (isTRUE(distinct)) "distinct" else "any"
}

pick_role_option <- function(role, selected=FALSE) {
  key <- paste0("filter.", tolower(role))
  tags$option(value=role, selected=if (selected) NA, `data-fm-msg`=key, fm_message_text(key))
}

pick_map_input <- function(ns, rows, display, saved, limit, mode, draft_key) {
  tags$div(class="fm-pick-layout",
        tags$details(class="fm-pick-geography", open=NA,
          tags$summary(fm_msg("picks.club_map")), tags$div(class="fm-pick-map"),
          tags$div(class="fm-pick-cluster", role="group", hidden=NA)),
        tags$div(class="fm-pick-controls",
          tags$div(class="fm-pick-filters",
            tags$label(fm_msg("filter.club"), tags$select(class="fm-pick-club form-control",
              tags$option(value="", `data-fm-msg`="picks.all_clubs", fm_message_text("picks.all_clubs")))),
            tags$label(fm_msg("filter.position"), tags$select(class="fm-pick-role form-control",
              disabled=if (mode %in% pick_roles) NA,
              if (mode %in% pick_roles) pick_role_option(mode, TRUE) else tagList(
                tags$option(value="", `data-fm-msg`="filter.positions_all", fm_message_text("filter.positions_all")),
                lapply(pick_roles, pick_role_option))))),
          selectizeInput(ns("players"), fm_msg("picks.your_players"),
            setNames(rows$id, rows$name), selected=saved, multiple=TRUE,
            options=c(pick_select_options(display), list(maxItems=limit,
              mode="multi", plugins=list("remove_button"), pickSaved=as.list(saved),
              placeholder=fm_message_text("picks.find_player"), draftKey=draft_key, onInitialize=I("function() { fmPickMap(this); }")))),
          tags$p(class="fm-pick-empty", hidden=NA, role="status", fm_msg("picks.no_matching")),
          uiOutput(ns("submit"))))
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

fm_game_navigation_assets <- function() {
  singleton(tags$head(includeScript("www/game-navigation.js")))
}

fm_game_back_button <- function(ns) {
  actionButton(ns("back"), fm_msg("picks.game_menu"),
    icon=icon("arrow-left", `aria-hidden`="true"), class="fm-game-back")
}

game_tile_label <- function(glyph, label) {
  tagList(tags$span(class = "fm-home-icon", `aria-hidden` = "true", icon(glyph)),
    tags$span(class = "fm-home-tile-copy", tags$strong(fm_msg(label))))
}

pick_section_tile <- function(ns, section, glyph, label, disabled = FALSE) {
  tags$button(type = "button", class = "fm-home-tile", disabled = if (disabled) "disabled",
    `data-input` = ns("open_section"), `data-section` = section,
    onclick = "Shiny.setInputValue(this.dataset.input,this.dataset.section,{priority:'event'})",
    game_tile_label(glyph, label))
}

pick_member_choices <- function(members) {
  ids <- pick_field(members, "account")
  labels <- pick_field(members, "label")
  same <- duplicated(labels) | duplicated(labels, fromLast=TRUE)
  labels[same] <- paste0(labels[same], " (", ids[same], ")")
  setNames(ids, labels)
}

pick_future_calendar <- function(rows, ctx, display_last_confirmed=FALSE) {
  empty <- data.frame(id=character(), number=integer(), kickoff=character())
  result <- list(rows=empty, complete=FALSE)
  evidence <- attr(rows, "fixture_calendar")
  fields <- c("account_id","championship_id","competition_id","season")
  if (!is.data.frame(rows) || !nrow(rows) || !all(c("round_id","round_number","is_finished","first_kickoff") %in% names(rows)) ||
      !identical(evidence$status, "ok") || !all(vapply(fields,function(k)
        identical(evidence$scope[[k]], ctx[[k]]),logical(1)))) return(result)
  now <- Sys.time()
  expires <- as.numeric(fm_time(evidence$valid_until))
  fresh <- isTRUE(expires > as.numeric(now)) && !nzchar(fm_scalar(evidence$refresh_error,""))
  if (!fresh) {
    if (!display_last_confirmed) return(result)
    observed <- fm_time(evidence$observed_at)
    if (!all(vapply(fields,function(k) fm_context_known(ctx[[k]]),logical(1))) ||
        !isTRUE(is.finite(observed) & observed <= now) || !isTRUE(is.finite(expires) & expires >= as.numeric(observed))) return(result)
    result$confirmed_at <- observed
  } else if (display_last_confirmed) result$valid_until <- expires
  coverage <- evidence$matches$rounds
  pending <- !rows$is_finished %in% TRUE & !(rows$partially_played %||% rep(FALSE,nrow(rows))) %in% TRUE
  kickoff <- fm_time(rows$first_kickoff)
  verified <- rows$round_id %in% coverage$round_id[coverage$complete %in% TRUE] &
    !is.na(kickoff) & is.finite(rows$round_number)
  use <- which(pending & verified & kickoff > now)
  result$rows <- data.frame(id=rows$round_id[use], number=rows$round_number[use], kickoff=rows$first_kickoff[use])
  result$complete <- fresh && isTRUE(attr(rows,"catalog_complete")) && all(verified[pending])
  result
}

stat_next_fixture <- function(rows, preferred=NULL) {
  if (!nrow(rows)) return(rows)
  # An advanced match from another round can precede the round open in Pick of the Round.
  selected <- if (is.null(preferred)) which.min(fm_time(rows$kickoff)) else which(rows$id==preferred$id)
  rows[head(selected,1L),,drop=FALSE]
}

fm_game_summary_row <- function(key,value,...) {
  tags$div(class="fm-game-summary-row",tags$dt(fm_msg(key,...)),tags$dd(value))
}

fm_game_countdown <- function(deadline,now) {
  deadline <- fm_time(deadline)
  tags$span(class="fm-browser-countdown",`data-deadline`=as.numeric(deadline),
    `data-server-now`=as.numeric(now),format_round_countdown(deadline,now))
}

fm_game_summary <- function(...,status=NULL,round=NULL,complete=FALSE,show_round=TRUE,message=NULL,now=Sys.time(),round_note=NULL) {
  tags$section(class="well well-sm fm-game-summary",`aria-label`=fm_message_text("games.summary"),
    `data-fm-aria-label`="games.summary",
    if (!is.null(message)) message else tags$dl(
      if (!is.null(status)) fm_game_summary_row("table.status",status),
      if (!is.null(round)) tagList(
        fm_game_summary_row("games.next_round",tagList(fm_msg("picks.starts",round=round$number,date=fm_date_arg(round$kickoff)),round_note)),
        fm_game_summary_row("duel.until_round",fm_game_countdown(round$kickoff,now),round=round$number))
      else if (show_round) fm_game_summary_row("games.next_round",
        fm_msg(if (isTRUE(complete)) "picks.no_upcoming" else "picks.unconfirmed")),
      ...))
}

fm_game_picks_row <- function(saved,required,action) {
  fm_game_summary_row("games.your_picks",tagList(fm_msg("stat.progress",n=saved,total=required)," · ",action))
}

pick_manager_name <- function(members, account) {
  choices <- pick_member_choices(members)
  manager <- names(choices)[match(account %||% "",choices)]
  if (!length(manager) || is.na(manager)) fm_msg("picks.admin_unknown") else manager
}

pick_manager_UI <- function(members, account) {
  tags$p(fm_msg("picks.round_admin")," · ",pick_manager_name(members,account))
}

pick_upcoming_UI <- function(state, complete) {
  r <- state$upcoming
  if (is.null(r)) return(fm_game_summary(complete=complete))
  open <- !is.null(r$required)
  fm_game_summary(round=r,status=fm_msg(if (open) "games.picks_open" else "picks.not_open"),
    if (open) fm_game_picks_row(if (isTRUE(r$saved)) r$required else 0L,r$required,
      if (isTRUE(r$saved)) fm_msg("picks.entry_saved") else if (r$required==1L) fm_msg("picks.need_one")
      else fm_msg("picks.need",count=r$required)),
    fm_game_summary_row("games.participation",
      if (identical(as.integer(r$entries),1L)) fm_msg("picks.one_saved") else fm_msg("picks.saved_count",count=r$entries)),
    fm_game_summary_row("picks.round_admin",pick_manager_name(state$members,r$manager)))
}

picks_UI <- function(id, setup_only=FALSE) {
  ns <- NS(id)
  tags$div(`data-fm-game` = "picks", class = if (!setup_only) "fm-game-page",
    `data-fm-section-output` = if (!setup_only) ns("section"),
    if (!setup_only) fm_game_navigation_assets(),
    singleton(tags$head(includeScript("www/pick-exclusions.js"))),
    htmltools::htmlDependency("fm-pick-picker", "1.0.0", src=normalizePath("www/pick-picker"),
      script="pick-picker.js", stylesheet="pick-picker.css"),
    tags$h2(fm_msg("picks.title")), uiOutput(ns("notice")),
    if (!setup_only) tags$div(class = "fm-game-menu",
      uiOutput(ns("upcoming")),
      tags$nav(class = "fm-home-grid", `aria-label` = fm_message_text("picks.title"),
        `data-fm-aria-label` = "picks.title",
        pick_section_tile(ns, "standings", "trophy", "picks.season_standings"),
        pick_section_tile(ns, "entry", "star", "picks.make_picks"),
        pick_section_tile(ns, "results", "users", "picks.other_picks"),
        uiOutput(ns("config_tile"), class = "fm-game-config-tile"),
        pick_section_tile(ns, "instructions", "book-open", "picks.instructions"))),
    conditionalPanel("output.section && output.section !== 'menu'", ns = ns,
      class = if (!setup_only) "fm-game-detail",
      if (!setup_only) fm_game_back_button(ns),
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

picks_Server <- function(id, login, league, team, team_name, page, calendar, refresh, store = pick_rpc, remote_context = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    context <- reactive({
      auth <- login()
      if (!valid_login(auth)) return(NULL)
      if (is.function(remote_context)) {
        admin_ctx <- remote_context()
        if (!is_authorized_admin(auth) || is.null(admin_ctx)) return(NULL)
        return(c(list(account_id=auth[["userid"]]), admin_ctx))
      }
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
    admin <- reactive((isTRUE(view()$admin) || length(view()$assigned_rounds)>0L) && !is.null(visited()) && identical(context(), visited()))
    section <- reactive({
      value <- selected_section()
      if (is.function(remote_context) && active()) return("config")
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
    args <- function(ctx) list(p_actor = ctx$account_id, p_league = ctx$championship_id, p_season = ctx$season, p_super = is_authorized_admin(login()))
    member_label <- reactive(tryCatch(fm_scalar(team_name(),""),shiny.silent.error=function(e) ""))
    visit <- function(ctx) {
      label <- req(member_label())

      promises::then(store("pick_change", c(args(ctx), list(p_action = "visit",
        p_data = list(label = label))), owner), function(v) {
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
      if (!is.null(ctx) && is.function(remote_context)) visited(ctx)
    }, ignoreNULL = FALSE)
    if (!is.function(remote_context)) {
      observeEvent(list(context(),member_label()),{
        ctx <- req(context())
        visit(ctx)
        invisible(NULL)
      })
      # A first login may precede the worker's durable membership confirmation.
      # Recheck on its existing poll only while this specific verification is pending.
      observeEvent({
        ctx <- req(context())
        req(identical(message(),"League membership is awaiting verification."),is.null(visited()))
        fm_worker_account_state(ctx$account_id)$status_revision()
      }, {
        visit(req(context()))
        invisible(NULL)
      },ignoreInit=TRUE)
    }
    refresh_game <- function() {
      if (is.null(isolate(visited()))) visit(req(isolate(context()))) else bump()
    }
    observeEvent(input$retry, refresh_game())
    # Remote setup reads only shared, persisted game inputs, under the actual super admin.
    source_reload <- reactiveVal(0L)
    if (is.function(remote_context)) observeEvent(input$retry,source_reload(isolate(source_reload())+1L))
    remote_snapshot <- function(handler, needed) {
      value <- reactiveVal(NULL)
      generation <- 0L
      enabled <- resource_display_source(session,function() !is.null(context()) && isTRUE(needed()))
      observe({
        ctx <- context()
        source_reload()
        value(NULL)
        generation <<- generation + 1L
        request <- generation
        if (!is.function(remote_context) || is.null(ctx) || !isTRUE(enabled())) return()
        params <- list(p_league=ctx$championship_id,p_season=ctx$season,p_competition=ctx$competition_id,
          p_scoring=ctx$scoring_version,p_handler=handler)
        read <- promises::then(store("pick_setup_snapshot",params,owner), function(v) {
          if (matches(ctx) && request==generation && !is.null(v$manifest)) {
            item <- fm_worker_restore(v,v$manifest$account_id)
            value(list(data=item$data,context=item$manifest$context,status=item$manifest$status,
              observed_at=item$manifest$observed_at,freshness=if (fm_time(item$manifest$valid_until)>Sys.time()) "fresh" else "stale"))
          }
          NULL
        })
        promises::catch(read,function(e) { if (matches(ctx) && request==generation) message("Game data could not be loaded. Reload to retry."); NULL })
        invisible(NULL)
      })
      value
    }
    if (is.function(remote_context)) {
      remote_calendar <- remote_snapshot("get_finished_rounds",active)
      calendar <- reactive(remote_calendar()$data)
    }
    calendar_scope <- reactive(if (is.function(remote_context)) remote_calendar()$context else context())
    schedule <- resource_display_source(session,function() {
      req(active())
      rows <- tryCatch(calendar(),shiny.silent.error=function(e) NULL)
      pick_future_calendar(rows,calendar_scope())
    })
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
        p_home = home,p_calendar = if (home) list() else schedule()$rows)), owner), function(v) {
        if (!current()) return(NULL)
        if (!is.null(v$error)) { view(NULL); summary(NULL); message(v$error); return(NULL) }
        if (home) summary(v) else {
          scoring(v[c("scores","entries")])
          v$loaded_round <- target %||% v$round_id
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
      if (!home && !is.null(s$upcoming$kickoff)) dates <- c(dates,s$upcoming$kickoff)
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
      if (active() && !is.function(remote_context) && is.null(view())) return(NULL)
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
    output$upcoming <- renderUI({
      req(active(),!is.function(remote_context))
      if (is.null(view())) {
        status <- message()
        return(fm_game_summary(message=if (inherits(status,"shiny.tag") || nzchar(status)) fm_known_message(status) else fm_msg("ui.loading")))
      }
      pick_upcoming_UI(current(), schedule()$complete)
    })
    future_rounds <- resource_display_source(session, function() {
      req(active(), admin())
      rows <- calendar()
      if (!is.data.frame(rows) || !all(c("round_id","round_number","first_kickoff") %in% names(rows))) return(data.frame())
      good <- fm_time(rows$first_kickoff) > Sys.time() & is.finite(rows$round_number) &
        !rows$is_finished %in% TRUE & !rows$round_id %in% rows$round_id[rows$partially_played %in% TRUE]
      if (!isTRUE(current()$admin)) good <- good & rows$round_id %in% pick_ids(current()$assigned_rounds)
      data.frame(round_id=rows$round_id[which(good)], round_number=rows$round_number[which(good)],
        first_kickoff=rows$first_kickoff[which(good)])
    })
    round_choices <- resource_display_source(session, function() {
      s <- current()
      configuring <- section() == "config" && admin()
      rounds <- if (configuring) s$rounds else Filter(function(r) !is.null(r$required), s$rounds)
      if (configuring && !isTRUE(s$admin)) rounds <- Filter(function(r) r$round_id %in% pick_ids(s$assigned_rounds),rounds)
      all <- setNames(pick_field(rounds, "round_id"), paste("Round", pick_field(rounds, "number"))[seq_along(rounds)])
      if (configuring) {
        rows <- future_rounds()
        if (nrow(rows)) all <- c(all, setNames(rows$round_id, paste("Round", rows$round_number)))
      }
      all[!duplicated(all)]
    })
    output$choose <- renderUI({
      all <- round_choices()
      if (!length(all)) return(tags$p(fm_msg("picks.no_published_round_yet")))
      preferred <- isolate(intersect(c(chosen(), current()$round_id, unname(all)), unname(all))[1])
      selectInput(ns("round"), fm_known_message("Round"), all, selected = preferred)
    })
    observeEvent(input$round, {
      if (active() && !identical(chosen(), input$round)) chosen(input$round)
    })
    target <- reactive({ req(input$round, identical(input$round, chosen())); input$round })
    rule <- reactive({
      id <- target()
      req(identical(current()$loaded_round, id))
      found <- Filter(function(r) identical(r$round_id, id), current()$rounds)
      if (length(found)) found[[1]] else NULL
    })
    league_settings <- resource_display_source(session,function() {
      s <- current()
      s[c("admin","members","default_count","default_positions","game_policy","fixed_manager","policy_revision")]
    })
    # Stamp each action with the displayed league, round and saved revisions.
    stamp <- function(action) {
      ctx <- context()
      if (action %in% c("policy","default")) {
        cfg <- league_settings()
        return(paste(ctx$account_id,ctx$championship_id,ctx$season,cfg$default_count,
          isTRUE(cfg$default_positions),cfg$policy_revision %||% 0L,action,sep="/"))
      }
      s <- current()
      round <- chosen() %||% ""
      config <- Filter(function(r) identical(r$round_id,round), s$rounds)
      revision <- if (length(config)) config[[1]]$revision else 0L
      paste(ctx$account_id, ctx$championship_id, ctx$season, round, s$default_count, isTRUE(s$default_positions),
        s$policy_revision %||% 0L, revision, s$own$revision %||% 0L, action, sep = "/")
    }
    pick_button <- function(action, label, disabled = FALSE) tags$button(type = "button",
      class = "btn btn-default", disabled = if (disabled) "disabled", `data-input` = ns("command"),
      `data-action` = action, `data-stamp` = stamp(action), onclick =
        "Shiny.setInputValue(this.dataset.input,{action:this.dataset.action,stamp:this.dataset.stamp},{priority:'event'})", fm_known_message(label))
    published_rows <- reactive({
      s <- current()
      req(section() %in% c("entry", "results"), identical(s$round_id, target()), s$required)
      pool <- s$pool
      field <- function(key) vapply(pool, function(p) fm_scalar(p[[key]], ""), character(1))
      rows <- data.frame(id=names(pool), name=field("name"), club=field("club"),
        club_label=field("club_label"), position=field("position"), logo=field("logo"))
      if (needs_legacy_catalog()) {
        saved <- catalog_read(login=login(), championship_id=league())$data
        if (is.data.frame(saved) && all(c("id","role") %in% names(saved))) {
          missing <- !nzchar(rows$position)
          roles <- as.character(saved$role[match(rows$id[missing], as.character(saved$id))])
          unique_roles <- unique(roles)
          codes <- analytics_player_positions(data.frame(role=unique_roles))
          rows$position[missing] <- vapply(codes, function(x) fm_scalar(x, ""), character(1))[match(roles, unique_roles)]
          if (all(c("teamId","logo") %in% names(saved))) {
            logos <- saved[!is.na(saved$logo) & nzchar(as.character(saved$logo)), , drop=FALSE]
            i <- match(rows$club, as.character(logos$teamId))
            absent <- !nzchar(rows$logo)
            rows$logo[absent] <- as.character(logos$logo[i[absent]])
          }
        }
      }
      rows
    })
    published_display <- reactive(pick_display(published_rows()))
    named_players <- function(ids, points=NULL) {
      rows <- published_rows()
      pick_player_tags(rows[match(ids, rows$id), , drop=FALSE], published_display(), points)
    }
    output$entry <- renderUI({
      s <- current()
      req(section() == "entry")
      if (!identical(s$round_id, target()) || is.null(s$required)) return(NULL)
      mode <- pick_round_mode(rule())
      info <- tagList(tags$p(fm_msg("picks.cutoff", count=s$required, date=fm_date_arg(s$deadline))),
        if (mode %in% pick_roles) tags$p(fm_msg("picks.fixed_role",
          role=list(type="message", key=paste0("filter.", tolower(mode))))))
      saved <- pick_ids(s$own$players)
      if (isTRUE(s$locked)) return(tagList(info, tags$p(fm_msg("picks.entries_closed")),
        if (length(saved)) tags$div(fm_msg("picks.saved_entry"), named_players(saved))))
      rows <- published_rows()
      tagList(info, pick_map_input(ns, rows, published_display(), saved, s$required, mode, stamp("entry")))
    })
    output$submit <- renderUI({
      s <- current(); req(section()=="entry", identical(s$round_id,target()), s$required, !isTRUE(s$locked))
      ids <- pick_ids(input$players); saved <- pick_ids(s$own$players)
      n <- length(ids)
      valid <- !isTRUE(s$distinct_positions) || pick_positions_valid(s$pool, ids)
      dirty <- !setequal(ids, saved)
      roles <- vapply(s$pool[ids], function(p) fm_scalar(p$position, ""), character(1))
      tagList(tags$div(class="fm-pick-status", role="status",
        tags$strong(fm_msg("picks.progress", count=n, required=s$required)),
        tags$span(class=if (dirty) "fm-pick-dirty" else if (length(saved)) "fm-pick-saved",
          fm_msg(if (dirty) "picks.unsaved" else if (length(saved)) "picks.saved_entry" else "picks.no_entry"))),
        if (isTRUE(s$distinct_positions)) tagList(tags$p(class="fm-pick-rule", fm_msg("picks.position_rule")),
          tags$div(class="fm-pick-slots", lapply(c("GK","DEF","MID","FWD"), function(role) {
            filled <- role %in% roles
            tags$span(class=if (filled) "filled", tags$span(`aria-hidden`="true", if (filled) "✓" else "○"),
              fm_msg(paste0("picks.role_",tolower(role))), tags$span(class="sr-only",
                fm_msg(if (filled) "picks.filled" else "picks.open_slot")))
          }))),
        if (!valid) tags$p(role="status", fm_msg("picks.position_conflict")),
        if (dirty && length(saved)) tags$details(tags$summary(fm_msg("picks.saved_entry")), named_players(saved)),
        pick_button("entry", "Save entry", !dirty || n != s$required || !valid || busy()))
    })
    report <- reactive({ pick_report(c(current(), scoring()), calendar()) })
    output$results <- renderUI({
      s <- current()
      req(identical(s$round_id, target()), s$required)
      if (!isTRUE(s$locked)) return(tags$p(fm_msg("picks.private_until", date = fm_date_arg(s$deadline))))
      detail <- report()$rounds[[target()]]
      played <- pick_field(detail$lines, "account")
      missed <- Filter(function(m) !(m$account %in% played) && fm_time(m$joined) <= fm_time(s$deadline), s$members)
      tagList(tags$h3(fm_msg("picks.round_results")), pick_manager_UI(s$members,rule()$manager), if (!length(played)) tags$p(fm_msg("picks.no_entries")),
        lapply(detail$lines, function(line) {
          tags$p(tags$strong(line$label), " · ", if (is.finite(line$total)) line$total else "Pending",
            tags$br(), named_players(line$players, line$points))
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
    first_unstarted <- reactive({
      upcoming <- schedule()$rows
      remaining <- upcoming$number[!upcoming$id %in% pick_field(current()$rounds,"round_id")]
      if (length(remaining)) min(remaining)
    })
    output$settings <- renderUI({
      s <- league_settings()
      if (!isTRUE(s$admin)) return(NULL)
      members <- Filter(function(m) isTRUE(m$active), s$members)
      tags$details(tags$summary(fm_msg("picks.league_settings_and_admins")),
        conditionalPanel("!input.default_positions", ns=ns,
          numericInput(ns("default_count"), fm_msg("picks.default_players_per_manager"), s$default_count, min=1, step=1)),
        checkboxInput(ns("default_positions"), fm_msg("picks.position_setting"), isTRUE(s$default_positions)),
        uiOutput(ns("save_default")),
        radioButtons(ns("policy"),fm_msg("picks.round_admin"),choiceValues=c("owner","fixed","rotate"),
          choiceNames=lapply(c("owner","fixed","rotate"),function(mode) fm_msg(paste0("picks.policy_",mode))),
          selected=s$game_policy %||% "owner"),
        conditionalPanel("input.policy === 'fixed'",ns=ns,
          selectInput(ns("member"),fm_msg("picks.league_member"),pick_member_choices(members),selected=s$fixed_manager)),
        pick_button("policy","Save administrator setting"))
    })
    default_count <- reactive(if (isTRUE(input$default_positions)) 4L else input$default_count)
    output$save_default <- renderUI({
      tagList(if (isTRUE(input$default_positions)) tags$p(fm_msg("picks.four_roles")),
        pick_button("default", "Save league default", !pick_count_valid(default_count()) || busy()))
    })
    may_edit <- reactive(isTRUE(current()$admin) || target() %in% pick_ids(current()$assigned_rounds))
    editing_draft <- reactive(section() == "config" && admin() && may_edit() && is.null(rule()$required))
    needs_legacy_catalog <- reactive({
      s <- current()
      section() %in% c("entry","results") && identical(s$round_id, target()) &&
        length(s$pool) > 0L && any(vapply(s$pool, function(p) is.null(p$position) || is.null(p$logo), logical(1)))
    })
    catalog_read <- factual_read_adapter(session, "get_championship_players", login, league, team,
      is_active = function() editing_draft() || needs_legacy_catalog(), state_only = TRUE)
    directory_read <- factual_read_adapter(session, "get_real_clubs", login, league, team,
      is_active = editing_draft, state_only = TRUE)
    catalog_state <- reactive({ req(editing_draft()); catalog_read(login = login(), championship_id = league()) })
    directory_state <- reactive({ req(editing_draft()); directory_read(login = login(), championship_id = league()) })
    if (is.function(remote_context)) {
      catalog_state <- remote_snapshot("get_championship_players",editing_draft)
      directory_state <- remote_snapshot("get_real_clubs",editing_draft)
    }
    catalog <- resource_display_source(session, function() pick_catalog(catalog_state(), directory_state()))
    catalog_display <- reactive(pick_display(req(catalog())))
    previous <- reactive({
      rows <- future_rounds()
      number <- rows$round_number[match(target(),rows$round_id)]
      prior <- Filter(function(r) isTRUE(r$number < number) && !is.null(r$required), current()$rounds)
      if (length(prior)) tail(prior, 1)[[1]]
    })
    output$draft <- renderUI({
      s <- current()
      if (!may_edit() || !is.null(rule()$required)) return(NULL)
      dates <- future_rounds()
      if (!target() %in% dates$round_id) return(tags$p(fm_msg("picks.waiting_for_a_verified_future_first_kickoff")))
      all <- catalog()
      if (is.null(all)) return(tags$p(fm_msg("picks.waiting_for_clubs_and_players")))
      cfg <- rule()
      mode <- pick_round_mode(cfg, s$default_positions)
      clubs <- unique(all[,c("club","club_label")])
      selected_clubs <- intersect(pick_ids(cfg$clubs), clubs$club)
      player_labels <- setNames(all$id, all$name)
      tagList(tags$h3(fm_msg("picks.round_setup")),
        if (!is.null(previous())) actionButton(ns("copy"), fm_msg("picks.copy_last_round")),
        radioButtons(ns("round_scope"), fm_msg("picks.round_positions"), inline=TRUE,
          choiceValues=c("any","single"), choiceNames=list(fm_msg("picks.any_position"), fm_msg("picks.one_position")),
          selected=if (mode %in% pick_roles) "single" else "any"),
        conditionalPanel("input.round_scope === 'single'", ns=ns,
          tags$label(fm_msg("filter.position"), tags$select(id=ns("round_position"), class="form-control",
            lapply(pick_roles, function(role) pick_role_option(role, identical(role, mode)))))),
        conditionalPanel("input.round_scope === 'any'", ns=ns,
          checkboxInput(ns("round_distinct"), fm_msg("picks.one_each"), mode == "distinct")),
        selectizeInput(ns("clubs"), fm_msg("picks.eligible_clubs"), choices = setNames(clubs$club, clubs$club_label),
          multiple = TRUE, selected = selected_clubs),
        selectizeInput(ns("exclude"), fm_msg("picks.exclude_players"), multiple = TRUE,
          choices = split(player_labels, all$club),
          selected = intersect(pick_ids(cfg$exclusions), all$id[all$club %in% selected_clubs]),
          options = c(pick_select_options(catalog_display()), list(clubsInput = ns("clubs"),
            scopeInput=ns("round_scope"), roleInput=ns("round_position"),
            onInitialize = I("function() { fmPickExclusions(this); }")))),
        conditionalPanel("input.round_scope === 'single' || !input.round_distinct", ns=ns,
          checkboxInput(ns("override_on"), fm_msg("picks.override_the_league_pick_count_for_this_round"), !is.null(cfg$count_override)),
          conditionalPanel("input.override_on", ns = ns,
            numericInput(ns("override"), fm_msg("picks.players_per_manager_this_round"), cfg$count_override %||% s$default_count, min = 1, step = 1))),
        uiOutput(ns("preview")))
    })
    observeEvent(input$copy, {
      prev <- req(previous()); all <- req(catalog())
      clubs <- pick_ids(prev$clubs); exclusions <- pick_ids(prev$exclusions)
      mode <- pick_round_mode(prev)
      single <- mode %in% pick_roles
      available <- all$id[all$club %in% clubs & (!single | all$position %in% mode)]
      updateRadioButtons(session, "round_scope", selected=if (single) "single" else "any")
      if (single) updateSelectInput(session, "round_position", selected=mode)
      updateCheckboxInput(session, "round_distinct", value=mode == "distinct")
      gone <- c(setdiff(clubs, all$club), setdiff(exclusions, available))
      message(if (length(gone)) fm_msg("picks.unavailable", items=paste(gone, collapse=", ")) else "")
      updateSelectizeInput(session, "clubs", selected = intersect(clubs,all$club))
      updateSelectizeInput(session, "exclude", selected = intersect(exclusions, available))
      updateCheckboxInput(session, "override_on", value = !is.null(prev$count_override))
      updateNumericInput(session, "override", value = prev$count_override %||% current()$default_count)
    })
    round_mode <- reactive({
      scope <- req(input$round_scope)
      if (scope == "single") {
        req(input$round_position %in% pick_roles)
        input$round_position
      } else if (isTRUE(input$round_distinct)) "distinct" else "any"
    })
    club_players <- reactive({
      all <- req(catalog())
      mode <- round_mode()
      all[all$club %in% input$clubs & (!mode %in% pick_roles | all$position %in% mode), , drop = FALSE]
    })
    excluded_players <- reactive(intersect(as.character(input$exclude), club_players()$id))
    eligible <- reactive({
      rows <- club_players()
      rows[!rows$id %in% excluded_players(), , drop = FALSE]
    })
    count <- reactive(if (round_mode() == "distinct") 4L else if (isTRUE(input$override_on)) input$override else current()$default_count)
    output$preview <- renderUI({
      rows <- eligible(); n <- count()
      valid <- pick_count_valid(n)
      position_rule <- round_mode() == "distinct"
      missing <- is.na(rows$position)
      covered <- length(unique(rows$position[!missing]))
      positions_ok <- !position_rule || (!any(missing) && valid && covered >= n)
      display <- catalog_display()
      clubs <- unique(club_players()[, c("club","club_label")])
      tagList(tags$p(if (position_rule) fm_msg("picks.four_roles") else if (valid) fm_msg(if (isTRUE(input$override_on)) "picks.count_override" else "picks.count_default", count=n)
        else fm_msg("picks.enter_a_positive_whole_number")),
        if (position_rule) tags$p(fm_msg("picks.position_coverage", count=covered)),
        if (position_rule && any(missing)) tags$p(fm_msg("picks.unverified_pool"), pick_player_tags(rows[missing, , drop=FALSE], display)),
        if (position_rule && valid && covered<n) tags$p(fm_msg("picks.four_shortfall")),
        tags$details(tags$summary(fm_msg("picks.eligible", count=nrow(rows))),
          lapply(seq_len(nrow(clubs)), function(i) {
            players <- rows[rows$club == clubs$club[i], , drop=FALSE]
            tags$p(tags$strong(paste0(clubs$club_label[i], " (", nrow(players), ") ")),
              pick_player_tags(players, display))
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
        default = { req(isTRUE(s$admin), pick_count_valid(default_count())); list(count=default_count(),previous=s$default_count,
          distinct_positions=isTRUE(input$default_positions),previous_positions=isTRUE(s$default_positions)) },
        policy = {
          req(isTRUE(s$admin), input$policy %in% c("owner","fixed","rotate"))
          list(mode=input$policy,account=if(input$policy=="fixed") req(input$member),
            first=if(input$policy=="rotate") first_unstarted(),revision=s$policy_revision)
        },
        entry = {
          req(identical(s$round_id,target()), !isTRUE(s$locked), length(unique(input$players))==s$required,
            all(input$players %in% names(s$pool)),
            !isTRUE(s$distinct_positions) || pick_positions_valid(s$pool,input$players))
          list(round_id=target(), players=I(input$players), revision=s$own$revision %||% 0L)
        },
        draft = , publish = {
          req(may_edit(), is.null(rule()$required),pick_count_valid(count()))
          dates <- future_rounds()
          row <- dates[dates$round_id==target(), , drop=FALSE]
          req(nrow(row)==1L)
          kickoff <- fm_time(row$first_kickoff)
          fixtures <- lineup_fixture_view(calendar(), list(id=target()), calendar_scope())
          if (!isTRUE(fixtures$complete) || isTRUE(fixtures$stale) ||
              !isTRUE(kickoff > Sys.time()) || !isTRUE(min(fm_time(fixtures$rows$kickoff)) == kickoff)) {
            message("A complete, current fixture schedule is required to save the round."); return()
          }
          rows <- eligible(); state <- catalog_state()
          if (action=="publish" && (nrow(rows)<count() || identical(state$freshness,"stale") ||
              identical(directory_state()$freshness,"stale"))) {
            message("Publication needs a current catalog with enough eligible players."); return()
          }
          pool <- if (action=="publish") {
            fields <- c("name","club","club_label","position","logo")
            setNames(lapply(seq_len(nrow(rows)), function(i) as.list(rows[i,fields,drop=FALSE])), rows$id)
          }
          list(round_id=target(), number=row$round_number, first=first_unstarted(), deadline=pick_stamp(kickoff),
            competition_id=ctx$competition_id, scoring_version=ctx$scoring_version,
            clubs=I(intersect(as.character(input$clubs), catalog()$club)), exclusions=I(excluded_players()),
            override=if(round_mode() != "distinct" && isTRUE(input$override_on)) count(), expected=count(),
            position_mode=round_mode(), expected_positions=round_mode()=="distinct",
            revision=rule()$revision %||% 0L, source_at=pick_stamp(state$observed_at),
            pool=pool)
        })
      req(!is.null(payload))
      busy(TRUE); message("Saving…")
      promises::then(store("pick_change", c(args(ctx),list(p_action=action,p_data=payload)),owner), function(v) {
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
    list(home = home_text, refresh = refresh_game, context = context, enrolled = visited)
  })
}
