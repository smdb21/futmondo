# Futmondo uses the direct object for players, rounds and league members.
notification_has_player_details <- function(rows) {
  tolower(rows$type) %in% "market" &
    rows$action %in% c("acceptBid", "rejectBid", "placeBid", "clause") &
    !is.na(rows$player_id) & nzchar(trimws(rows$player_id))
}

# Shared account-local labels; original timestamps remain available to the view.
notification_datetime_labels <- function(values, timezone=fm_display_timezone()) {
  if (!inherits(values, "POSIXt")) {
    values <- as.character(values)
    # Reject malformed timestamps before the shared parser's date-only fallback.
    iso <- "^[0-9]{4}-(0[1-9]|1[0-2])-(0[1-9]|[12][0-9]|3[01])T([01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9]([.][0-9]+)?(Z|[+-]([01][0-9]|2[0-3]):?[0-5][0-9])$"
    values[is.na(values) | !grepl(iso, values)] <- NA_character_
  }
  stamps <- fm_time(values)
  labels <- fm_format_datetime(stamps, timezone)
  labels[is.na(stamps)] <- "Date unavailable"
  unname(labels)
}

# The official browser selects text.notification.<type>.<action> and supplies
# the actor, direct object, championship and optional offer amount separately.
notification_message_UI <- function(row) {
  group <- fm_scalar(row$type, "")
  if (tolower(group) %in% c("round", "rounds")) group <- "points"
  action <- fm_scalar(row$action, "")
  key <- paste("official", group, action, sep = ".")
  entry <- fm_catalogue[[key]]
  if (is.null(entry)) {
    original <- fm_scalar(row$message, "")
    if (nzchar(original) && !identical(original, paste(row$type, action)))
      return(shiny::tagList(original, shiny::tags$small(fm_msg("notification.source_unknown"))))
    return(fm_msg("notification.event", type = group, action = action))
  }
  actor <- fm_scalar(row$subject)
  direct <- fm_scalar(row$player_name)
  league <- fm_scalar(row$league_name)
  if (key == "official.market.rejectBid" && !is.finite(fm_number(row$notification_money)))
    return(fm_msg("offer.rejected_old", buyer = actor, player = direct, league = league))
  values <- list(admin = actor, seller = actor, buyer = actor, user = direct,
    player = direct, roundNumber = direct, championship = league, community = league,
    money = fm_money_arg(fm_number(row$notification_money)))
  fields <- unique(substring(regmatches(entry$en, gregexpr("\\{\\w+\\}", entry$en))[[1]], 2))
  fields <- sub("}$", "", fields)
  args <- setNames(lapply(fields, function(field) values[[field]] %||% NA_character_), fields)
  message <- do.call(fm_msg, c(list(key), args))
  if (identical(entry$en, entry[["es-ES"]])) {
    message$attribs$lang <- "es"
    return(shiny::tagList(message, " · ", fm_msg("notification.original_es")))
  }
  message
}

notifications_UI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(shiny::column(12, shiny::h2(fm_msg("ui.notifications")),
      fm_info(fm_msg("ui.official_ligaradar_events_and_their_last_refresh")))),
    shiny::fluidRow(shinydashboardPlus::box(
      title = fm_msg("ui.filters"), width = 12, status = "primary", solidHeader = TRUE,
      collapsible = TRUE, collapsed = TRUE,
      shiny::fluidRow(
        shiny::column(3, shiny::selectInput(ns("read_filter"), fm_msg("ui.read_status"), c("Unread"="unread","All"="all"))),
        shiny::column(3, shiny::selectInput(ns("source_filter"), fm_msg("ui.source"), c("LigaRadar"="Futmondo"))),
        shiny::column(3, `data-fm-event-options` = "", shiny::selectInput(ns("event_filter"), fm_msg("ui.event"), c("All"))),
        shiny::column(3, shiny::checkboxInput(ns("current_league"), fm_msg("ui.current_league_only"), TRUE),
          shiny::actionButton(ns("refresh"), fm_msg("ui.refresh")))))),
    shiny::uiOutput(ns("status")), shiny::uiOutput(ns("items")))
}

notifications_Server <- function(id, is_module_active, login_token, championship_id,
                                  user_team_id, user_teams_RV, refresh_trigger = NULL, on_market_event=NULL, startup_ready=function()TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    tick <- shiny::reactiveVal(0L)
    refresh_key <- function() paste(if (is.function(refresh_trigger)) refresh_trigger() else 0L, tick())
    bind_factual_reads("get_notifications", session, login_token, is_active=is_module_active, refresh_trigger=refresh_key)
    catalog_read <- factual_read_adapter(session, "get_championship_players", login_token,
      is_active=is_module_active, refresh_trigger=refresh_key, state_only=TRUE)
    leagues_read <- factual_read_adapter(session, "get_active_championships", login_token,
      is_active=is_module_active, refresh_trigger=refresh_key, state_only=TRUE)
    bind_factual_reads("get_notification_unread",session,login_token,
      is_active=function()valid_login(login_token())&&isTRUE(startup_ready()),refresh_trigger=refresh_key)
    count <- shiny::reactive({
      if (!valid_login(login_token())||!isTRUE(startup_ready())) return(NA_integer_)
      tick(); if (is.function(refresh_trigger)) refresh_trigger()
      shiny::invalidateLater(60000, session)
      get_notification_unread(login_token())
    })
    official <- shiny::reactiveVal(NULL)
    last_success <- shiny::reactiveVal(NULL)
    stale <- shiny::reactiveVal(FALSE)
    pending <- shiny::reactiveVal(TRUE)
    selection <- shiny::reactiveVal(NULL)
    generation <- 0L
    request_context <- shiny::reactive({
      auth<-login_token();if(!valid_login(auth))return(NULL)
      league_context_revision();ctx<-resource_context(auth,championship_id(),user_team_id())
      list(user=ctx$account_id,league=ctx$championship_id,team=ctx$user_team_id,competition=ctx$competition_id,season=ctx$season,scoring=ctx$scoring_version)
    })
    target <- shiny::reactive({
      item <- selection()
      if (isTRUE(is_module_active()) && !is.null(item) && identical(item$origin, request_context())) item
    })
    detail_team <- shiny::reactive({
      item <- target()
      if (is.null(item)) return(NULL)
      if (identical(item$league, item$origin$league)) return(item$origin$team)
      state <- leagues_read(login=login_token())
      leagues <- state$data$championships
      ids <- vapply(leagues, function(x) fm_scalar(x$id %||% x$`_id`, ""), character(1))
      i <- match(item$league, ids)
      if (is.na(i)) return(if (identical(state$status, "loading")) NULL else "")
      team <- leagues[[i]]$userteam
      fm_scalar(team$id %||% team$`_id`, "")
    })
    catalog <- function(league) catalog_read(login=login_token(), championship_id=league)$data
    selected <- shiny::reactive({
      item <- target()
      if (is.null(item) || !nzchar(fm_scalar(detail_team(), ""))) return(NULL)
      player_card_from_reference(item$id, item$name, catalog(item$league))
    })
    if (exists("selected_player_Server", mode="function")) {
      # Player links route through a dedicated module, preserving existing behavior.
      selected_player_Server("player", selected_player = selected, login_token = login_token,
        championship_id = shiny::reactive(target()$league),
        user_team_id = detail_team,
        refresh_trigger=refresh_trigger,
        on_bid_updated=function(...) {
          clear_api_cache(login_token()[["userid"]])
          if(is.function(on_market_event)) on_market_event(...)
        })
    }
    shiny::observe({
      if (!is.null(selection()) && is.null(target())) {
        selection(NULL)
        shiny::removeModal(session)
      }
    })
    output$player_details <- shiny::renderUI({
      shiny::req(target())
      team <- detail_team()
      if (is.null(team)) return(shiny::p(fm_msg("ui.loading_player_details")))
      if (!nzchar(team)) return(shiny::p(fm_msg("ui.player_details_are_unavailable_for_this_notification")))
      selected_player_UI(session$ns("player"), toolbar=NULL)
    })
    shiny::observeEvent(login_token(), {
      official(NULL); last_success(NULL);pending(TRUE);stale(FALSE)
    }, ignoreNULL = FALSE)
    refresh <- function() {
      auth <- login_token(); shiny::req(valid_login(auth))
      waiting<-FALSE
      result <- tryCatch(get_notifications(auth),error=function(e){waiting<<-inherits(e,"fm-loading");NULL})
      pending(waiting)
      if(waiting)return(invisible(NULL))
      if (!is.null(result)) {
        record_round_publication_signal(session$rootScope(),auth[["userid"]],championship_id(),result)
        official(result); last_success(attr(result,"observed_at") %||% Sys.time())
        stale(identical(attr(result,"fetch_status"),"stale"))
      } else stale(TRUE)
    }
    shiny::observe({
      shiny::req(is_module_active(), valid_login(login_token()), championship_id())
      tick(); if (!is.null(refresh_trigger)) refresh_trigger()
      refresh()
    })
    shiny::observeEvent(input$refresh, { invalidate_resources(resource_context(login_token()),pattern="notification"); tick(tick()+1L) })
    combined <- shiny::reactive({
      d <- official()
      if (is.null(d)) return(normalize_notifications(list()))
      d[order(d$created_at,decreasing=TRUE),,drop=FALSE]
    })
    shiny::observe({
      d <- combined()
      actions <- sort(unique(d$action))
      labels <- vapply(actions, function(code) {
        key <- paste0("event.", code)
        if (is.null(fm_catalogue[[key]])) fm_message_text("event.other", list(code = code)) else fm_message_text(key)
      }, character(1))
      shiny::updateSelectInput(session, "event_filter", choices = c("All", stats::setNames(actions, labels)))
    })
    filtered <- shiny::reactive({
      d <- combined()
      if (isTRUE(input$current_league)) d <- d[d$championship_id==championship_id(),,drop=FALSE]
      if (identical(input$read_filter,"unread")) d <- d[!d$is_read,,drop=FALSE]
      if (!is.null(input$source_filter) && input$source_filter!="All") d<-d[d$source==input$source_filter,,drop=FALSE]
      if (!is.null(input$event_filter) && input$event_filter!="All") d<-d[d$action==input$event_filter,,drop=FALSE]
      d
    })
    output$status <- shiny::renderUI({
      if (!valid_login(login_token())) return(shiny::p(fm_msg("ui.log_in_to_see_notifications")))
      if(pending())return(NULL)
      if (is.null(last_success())) return(fm_info(fm_msg("ui.notifications_unavailable_refresh_to_retry"),error=TRUE))
      fm_info(fm_msg(if (stale()) "notification.last" else "notification.updated", date = fm_date_arg(last_success())), error=stale())
    })
    output$items <- shiny::renderUI({
      d <- filtered()
      if (!nrow(d)) return(shiny::p(fm_msg("ui.no_notifications_match_these_filters")))
      date_labels <- notification_datetime_labels(d$created_at)
      player_event <- notification_has_player_details(d) & !is.na(d$championship_id) & nzchar(d$championship_id)
      logos <- clubs <- rep("", nrow(d))
      for (league in unique(d$championship_id[player_event])) {
        rows <- which(player_event & d$championship_id == league)
        players <- catalog(league)
        matches <- match(d$player_id[rows], as.character(players$id))
        if (!is.null(players$team)) clubs[rows] <- as.character(players$team[matches])
        if (!is.null(players$logo)) logos[rows] <- as.character(players$logo[matches])
      }
      shiny::tagList(lapply(seq_len(nrow(d)), function(i) {
        r <- d[i,,drop=FALSE]
        event_js <- function(key, value) paste0("Shiny.setInputValue(",
          jsonlite::toJSON(session$ns(key),auto_unbox=TRUE),",",
          jsonlite::toJSON(as.character(value),auto_unbox=TRUE),",{priority:'event'});")
        shiny::div(class=paste("fm-notification",if(!r$is_read) "fm-notification-unread"),
          shiny::div(class="fm-notification-meta",r$league_name," · ",
            shiny::tags$time(datetime=if(date_labels[i]!="Date unavailable")r$created_at else NULL, fm_msg("format.value_date", date = fm_date_arg(if (date_labels[i] == "Date unavailable") NA_character_ else r$created_at)))),
          shiny::strong(notification_message_UI(r)), shiny::p(
            if (player_event[i]) {
              club <- fm_scalar(clubs[i], "")
              logo <- fm_scalar(logos[i], "")
              if (!nzchar(logo)) logo <- get_team_image_name(club)
              url <- lineup_fixture_crest_url(logo)
              if (nzchar(url)) shiny::tags$img(src=url, alt=club, width=22, height=22,
                class="fm-team-crest", loading="lazy", decoding="async", onerror="this.hidden=true;")
            }, r$player_name),
          if(player_event[i]) shiny::tags$button(class="btn btn-default",type="button",
            onclick=event_js("open_player",r$id),fm_msg("ui.player_details")),
          if(!r$is_read) shiny::tags$button(class="btn btn-default",type="button",
            onclick=event_js("mark_read",r$id),fm_msg("ui.mark_read")))
      }))
    })
    shiny::observeEvent(input$mark_read, {
      d <- filtered(); r <- d[d$id==input$mark_read,,drop=FALSE]; shiny::req(nrow(r)==1)
      ok <- mark_notification_read(login_token(),r$id)
      if(isTRUE(ok)) { invalidate_resources(resource_context(login_token()),pattern="notification"); tick(tick()+1L) } else shiny::showNotification(fm_msg("ui.could_not_mark_this_notification_read_retry"),type="error")
    })
    shiny::observeEvent(input$open_player, {
      d <- filtered()
      row <- d[d$id %in% input$open_player, , drop=FALSE]
      shiny::req(is_module_active(), nrow(row) == 1L, notification_has_player_details(row),
        nzchar(fm_scalar(row$championship_id, "")), request_context())
      generation <<- generation + 1L
      selection(list(id=row$player_id, name=row$player_name, league=row$championship_id,
        origin=request_context()))
      shiny::showModal(shiny::modalDialog(
        player_card_toolbar(fm_language_selector()), shiny::uiOutput(session$ns("player_details")),
        shiny::tags$script(shiny::HTML(sprintf(
          "$('#shiny-modal').on('hidden.bs.modal',function(e){if(e.target===this)Shiny.setInputValue('%s',%d,{priority:'event'});});",
          session$ns("card_closed"), generation))),
        size="l", easyClose=TRUE, footer=shiny::modalButton(fm_msg("ui.close"))), session=session)
    })
    shiny::observeEvent(input$card_closed, {
      if (isTRUE(input$card_closed == generation)) selection(NULL)
    })
    list(unread=count)
  })
}
