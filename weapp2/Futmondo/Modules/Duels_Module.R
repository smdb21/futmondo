# League team IDs identify participants, including managers without LigaRadar accounts.
duel_order <- function(squad, scores) {
  ids <- names(squad)
  pts <- vapply(ids, function(id) fm_number(scores[[id]]$points), numeric(1))
  status <- vapply(ids, function(id) fm_scalar(scores[[id]]$status, ""), character(1))
  rows <- data.frame(id=as.character(ids), name=as.character(unlist(squad, use.names=FALSE)),
    points=unname(pts), pending=status == "provisional" | (!is.finite(pts) & status != "unscored"),
    stringsAsFactors=FALSE, row.names=NULL)
  rows[order(-rows$points, rows$name, rows$id, na.last=TRUE), , drop=FALSE]
}

duel_result <- function(round, left, right) {
  squads <- round$squads
  a <- duel_order(squads[[left]], round$scores)
  b <- duel_order(squads[[right]], round$scores)
  ready <- all(c(left,right) %in% names(squads))
  final <- ready && isTRUE(round$finished) && !any(a$pending) && !any(b$pending)
  i <- seq_len(max(nrow(a),nrow(b)))
  x <- a$points[i]
  y <- b$points[i]
  comparable <- is.finite(x) & is.finite(y)
  diff <- ifelse(comparable, x-y, NA_real_)
  totals <- if (final) c(sum(diff>0,na.rm=TRUE),sum(diff<0,na.rm=TRUE)) + sum(diff==0,na.rm=TRUE)/2 else c(NA_real_,NA_real_)
  list(left=a,right=b,diff=diff,total=totals,ready=ready,final=final)
}

duel_number <- function(value) {
  if (is.finite(value)) fm_msg("duel.number",n=fm_number_arg(value)) else fm_msg("duel.pending")
}

duel_rows_ui <- function(r, ids) {
  d <- duel_result(r,ids[1],ids[2])
  labels <- unname(unlist(r$teams[ids]))
  side <- function(rows,i) {
    if (i>nrow(rows)) return(tags$span(fm_msg("duel.no_opponent")))
    tags$span(tags$strong(rows$name[i]), " ", if (is.finite(rows$points[i])) duel_number(rows$points[i])
      else fm_msg(if(rows$pending[i]) "duel.pending" else "duel.unranked"))
  }
  limit <- max(c(1,abs(d$diff)),na.rm=TRUE)
  div(class="fm-duel",
    div(class="fm-duel-sides",tags$h3(labels[1]),tags$h3(labels[2])),
    if (!d$ready) tags$p(fm_msg(if(fm_time(r$kickoff)>Sys.time()) "duel.before" else "duel.recover",time=fm_date_arg(r$kickoff)))
    else tagList(if(!d$final) tags$p(fm_msg("duel.wait_points")),
      lapply(seq_along(d$diff), function(i) {
        margin <- if(d$final) d$diff[i] else NA_real_
        pct <- if(is.finite(margin)) 50+45*margin/limit else 50
        result <- if(!is.finite(margin)) "void" else if(margin==0) "tie" else if(margin>0) "left" else "right"
        div(class="fm-duel-row",
          div(class="fm-duel-sides",side(d$left,i),side(d$right,i)),
          div(class=paste("fm-duel-bar",result),`aria-hidden`="true",
            tags$i(style=sprintf("width:%.3f%%",pct)),tags$i()),
          tags$small(if(result %in% c("left","right")) fm_msg("duel.wins",name=labels[if(result=="left")1 else 2])
            else if(result=="tie") fm_msg("duel.tie") else fm_msg(if(d$final) "duel.no_award" else "duel.pending")))
      })),
    div(class="fm-duel-total",fm_msg("duel.total")," · ",duel_number(d$total[1])," – ",duel_number(d$total[2])))
}

# A league row exists only after configuration. The left embed preserves a league
# with no open draws and excludes squads, player scores and completed rounds.
duel_summary_store <- function(scope, owner) {
  if (isTRUE(getOption("futmondo.offline")) || !nzchar(get_sb_key()) || !nzchar(get_sb_url()))
    return(promises::promise_reject(simpleError("Game storage unavailable")))
  query <- list(league=paste0("eq.",scope$p_league), limit="1",
    select="enabled,rounds:duel_rounds(round_id,number,kickoff,teams,pairs)",
    rounds.season=paste0("eq.",scope$p_season), rounds.finished="eq.false", rounds.order="kickoff.asc")
  url <- httr::modify_url(paste0(get_sb_url(),"/rest/v1/duel_leagues"),query=query)
  headers <- c(apikey=get_sb_key(),Authorization=paste("Bearer",get_sb_key()))
  promises::then(fm_async_read_http(url,headers=headers,owner=owner),function(response) {
    duel_summary_decode(rawToChar(response$content))
  })
}

duel_summary_decode <- function(body) {
  if (!startsWith(trimws(body),"[")) stop("Invalid game summary")
  rows <- jsonlite::fromJSON(body,simplifyVector=FALSE)
  if (!length(rows)) return(list(status="never",rounds=list()))
  row <- rows[[1L]]
  if (length(rows)!=1L || !is.logical(row$enabled) || length(row$enabled)!=1L || !is.list(row$rounds))
    stop("Invalid game summary")
  for (round in row$rounds) {
    if (!nzchar(fm_scalar(round$round_id,"")) || !is.finite(fm_number(round$number)) ||
        !is.finite(as.numeric(fm_time(fm_scalar(round$kickoff,"")))) || !is.list(round$pairs) ||
        !all(vapply(round$pairs,function(pair) {
          ids <- pick_ids(pair)
          length(ids)==2L && !anyDuplicated(ids) && all(ids %in% names(round$teams)) &&
            all(vapply(round$teams[ids],function(label) nzchar(fm_scalar(label,"")),logical(1)))
        },logical(1)))) stop("Invalid saved draw")
  }
  list(status=if (row$enabled) "enabled" else "disabled",rounds=row$rounds)
}

duel_summary_view <- function(saved, team, schedule, now=Sys.time()) {
  draws <- Filter(function(r) length(r$pairs)>0L, saved$rounds)
  times <- vapply(draws,function(r) as.numeric(fm_time(r$kickoff)),numeric(1))
  started <- which(times<=as.numeric(now))
  published <- function(draw) {
    rivals <- unlist(lapply(draw$pairs,function(pair) {
      ids <- pick_ids(pair)
      if (team %in% ids) setdiff(ids,team)
    }),use.names=FALSE)
    list(number=draw$number,kickoff=fm_time(draw$kickoff),published=TRUE,
      rivals=unname(unlist(draw$teams[rivals],use.names=FALSE)))
  }
  view <- list(status=saved$status)
  if (length(started)) {
    assigned <- started[vapply(draws[started],function(r) team %in% pick_ids(r$pairs),logical(1))]
    if (length(assigned)) started <- assigned
    view$current <- published(draws[[started[which.max(times[started])]]])
  }
  future <- which(times>as.numeric(now))
  if (length(future)) view$upcoming <- published(draws[[future[which.min(times[future])]]])
  if (saved$status!="enabled") return(view)

  scheduled <- schedule$rows
  skip <- vapply(saved$rounds,function(r) r$round_id,character(1))
  scheduled <- scheduled[!scheduled$id %in% skip & fm_time(scheduled$kickoff)>now,,drop=FALSE]
  view$complete <- isTRUE(schedule$complete)
  if (nrow(scheduled)) {
    row <- scheduled[which.min(fm_time(scheduled$kickoff)),,drop=FALSE]
    kickoff <- fm_time(row$kickoff)
    if (is.null(view$upcoming) || kickoff<view$upcoming$kickoff)
      view$upcoming <- list(number=row$number,kickoff=kickoff,opens=kickoff-86400,published=FALSE)
  }
  view
}

duel_summary_ui <- function(view, now=Sys.time()) {
  if (is.null(view)) return(fm_game_summary(message=fm_msg("ui.loading")))
  if (view$status=="error") return(fm_game_summary(message=fm_msg("duel.read_error")))
  opponents <- function(draw) switch(as.character(length(draw$rivals)),
    "0"=fm_msg("duel.no_match"),
    "1"=fm_msg("duel.against_one",team=draw$rivals[1]),
    "2"=fm_msg("duel.against_two",first=draw$rivals[1],second=draw$rivals[2]))
  upcoming <- view$upcoming
  fm_game_summary(status=fm_msg(switch(view$status,enabled="stat.active",disabled="duel.deactivated",never="duel.never_enabled")),
    round=upcoming,show_round=view$status=="enabled",complete=view$complete,now=now,
    if (!is.null(upcoming)) {
      if (upcoming$published) fm_game_summary_row("games.draw",tagList(
        fm_msg("duel.draw_available",round=upcoming$number)," ",opponents(upcoming)))
      else if (upcoming$opens>now) fm_game_summary_row("duel.until_draw",fm_game_countdown(upcoming$opens,now),round=upcoming$number)
      else fm_game_summary_row("games.draw",fm_msg("duel.draw_pending",round=upcoming$number))
    },
    if (!is.null(view$current)) fm_game_summary_row("lineup.current",tagList(
      fm_msg("duel.live_round",round=view$current$number)," ",opponents(view$current))))

}

duels_UI <- function(id) {
  ns <- NS(id)
  section_tile <- function(value, glyph, label) {
    tags$label(class="fm-home-tile", `data-section`=value,
      tags$input(type="radio", name=ns("mode"), value=value,
        checked=if (value=="mine") "checked", class="sr-only"),
      game_tile_label(glyph, label))
  }
  tags$div(class="fm-game-page", `data-fm-game`="duels", `data-fm-section-output`=ns("open_section"),
    fm_game_navigation_assets(),
    tags$div(class="fm-game-menu",
      uiOutput(ns("summary")),
      tags$div(id=ns("mode"), class="shiny-input-radiogroup", role="radiogroup",
        `aria-label`=fm_message_text("duel.title"), `data-fm-aria-label`="duel.title",
        `data-open`=ns("open_tile"),
        # Selecting the already checked radio still opens its section from the phone menu.
        onclick="const section = this.closest('.fm-game-page').dataset.fmSection || 'menu';
          if (event.target.type === 'radio' && section === 'menu') {
            Shiny.setInputValue(this.dataset.open, event.target.value, {priority: 'event'});
          }",
        onkeydown="if (event.target.type === 'radio' && (event.key === 'Enter' || event.key === ' ')) {
          event.preventDefault();
          if (!event.repeat) event.target.click();
        }",
        tags$div(class="shiny-options-group fm-home-grid fm-duel-sections",
          section_tile("mine","people-arrows","duel.mine"),
          section_tile("league","users","duel.league"),
          section_tile("standings","trophy","picks.season_standings"),
          conditionalPanel("output.can_manage === 'TRUE'", ns=ns, class="fm-game-config-tile",
            section_tile("admin","gear","picks.configuration"))))),
    tags$div(class="fm-game-detail",
      fm_game_back_button(ns),
      conditionalPanel("output.section === 'admin'", ns=ns, class="fm-duel-settings",
        uiOutput(ns("setting"))),
      conditionalPanel("output.section !== 'admin'", ns=ns,
        uiOutput(ns("rounds")), uiOutput(ns("opponents")), uiOutput(ns("detail")))))
}

# The activation button can use the exact snapshots already hydrated by the factual reader.
# A cold session still saves activation immediately. The independent worker reads PostgreSQL.
duel_activation_facts <- function(ctx) {
  if (!all(vapply(ctx[c("competition_id","season","scoring_version")],fm_context_known,logical(1)))) return(NULL)
  saved <- function(handler) {
    d <- fm_worker_descriptor(handler,list(championship_id=ctx$championship_id),ctx)
    fm_worker_get(ctx$account_id,d$resource_key)$data
  }
  rows <- saved("get_finished_rounds")
  teams <- saved("get_teams")
  if (!isTRUE(attr(rows,"complete")) || !identical(attr(rows,"catalog_status"),"ok") ||
      !is.data.frame(teams) || !all(c("teamid","teamname") %in% names(teams)) ||
      !isTRUE(attr(teams,"worker_acquisition_status") %in% c("ok","empty")) ||
      anyNA(teams$teamid) || anyNA(teams$teamname) || any(!nzchar(teams$teamid)) ||
      any(!nzchar(teams$teamname)) || anyDuplicated(teams$teamid)) return(NULL)
  fixtures <- attr(rows,"fixture_calendar")
  if (!identical(fixtures$status,"ok") || nzchar(fm_scalar(fixtures$refresh_error,"")) ||
      !all(vapply(c("account_id","championship_id","competition_id","season"),
        function(k) identical(ctx[[k]],fixtures$scope[[k]]),logical(1)))) return(NULL)
  deadlines <- c(attr(rows,"valid_until"),fixtures$valid_until,attr(teams,"valid_until"))
  if(length(deadlines)!=3L || !all(is.finite(deadlines)) || min(deadlines)<=as.numeric(Sys.time())) return(NULL)
  kick <- fm_time(rows$first_kickoff)
  coverage <- fixtures$matches$rounds
  ids <- which(rows$round_id %in% coverage$round_id[coverage$complete %in% TRUE] &
    rows$is_finished %in% FALSE & !(rows$partially_played %in% TRUE) & kick>Sys.time() & kick<=Sys.time()+86400)
  if(!length(ids)) return(NULL)
  c(as.list(ctx[c("competition_id","season","scoring_version")]),list(valid_until=pick_stamp(min(deadlines)),
    observed_at=pick_stamp(attr(rows,"observed_at")),teams=as.list(setNames(as.character(teams$teamname),teams$teamid)),
    rounds=lapply(ids,function(i) list(id=rows$round_id[i],number=rows$round_number[i],kickoff=pick_stamp(kick[i])))))
}

duels_Server <- function(id,login,league,team,page,membership,store=pick_rpc,calendar=function() NULL,
                         summary_store=duel_summary_store) {
  moduleServer(id,function(input,output,session) {
    ns <- session$ns
    state <- reactiveVal(NULL)
    chosen <- reactiveVal(NULL)
    rev <- reactiveVal(0L)
    busy <- reactiveVal(FALSE)
    failure <- reactiveVal(FALSE)
    bump <- function() rev(isolate(rev())+1L)
    mode <- reactiveVal("mine")
    section_open <- reactiveVal(FALSE)
    allowed_mode <- function(value) length(value)==1L && is.character(value) &&
      (value %in% c("mine","league","standings") || (identical(value,"admin") && can_manage()))
    observeEvent(input$mode,{ if (allowed_mode(input$mode)) mode(input$mode) })
    observeEvent(input$open_tile,{
      req(identical(page(),"duels"), allowed_mode(input$open_tile))
      mode(input$open_tile)
      section_open(TRUE)
    })
    observeEvent(input$back, section_open(FALSE))
    observeEvent(page(),{
      if(identical(page(),"duels")) {
        mode("mine")
        section_open(FALSE)
        updateRadioButtons(session,"mode",selected="mine")
      }
    },priority=110)
    ctx <- reactive({
      if (!valid_login(login()) || !identical(page(),"duels")) return(NULL)
      league_context_revision()
      scope <- resource_context(login(),league(),team())
      list(p_actor=scope$account_id,p_league=scope$championship_id,p_season=scope$season)
    })
    summary_access <- reactiveVal(NULL)
    summary_data <- reactiveVal(NULL)
    summary_revision <- reactiveVal(0L)
    observeEvent(ctx(),{ summary_access(NULL); summary_data(NULL); chosen(NULL); state(NULL); busy(FALSE); failure(FALSE) },ignoreNULL=FALSE,priority=50)
    standings_view <- reactiveVal(FALSE)
    # Admin uses the permissions and settings in either saved projection.
    observe({
      if (mode()!="admin") standings_view(mode()=="standings")
    },priority=100)
    serial <- 0L
    observe({
      scope <- req(ctx())
      membership()
      revision <- rev()
      standings <- standings_view()
      round <- if(!standings) chosen()
      serial <<- serial+1L
      ticket <- serial
      state(NULL)
      failure(FALSE)
      current <- function() !session$isClosed() && identical(ticket,serial) && identical(isolate(ctx()),scope)
      ok <- function(value) {
        if(current()) {
          state(value)
          failure(!is.null(value$error))
          if (is.null(value$error)) summary_access(list(scope=scope,revision=revision,enabled=value$enabled))
          else { summary_access(NULL); summary_data(NULL) }
        }
        NULL
      }
      promises::then(store("duel_read",c(scope,list(p_round=round,p_standings=standings)),session$token),
        ok,function(e) ok(list(error=TRUE)))
    })
    summary_serial <- 0L
    observe({
      access <- req(summary_access())
      summary_revision()
      summary_serial <<- summary_serial+1L
      ticket <- summary_serial
      save <- function(value) {
        if (!session$isClosed() && ticket==summary_serial && identical(isolate(summary_access()),access) &&
            identical(isolate(ctx()),access$scope)) {
          value$checked <- Sys.time()
          summary_data(value)
        }
        NULL
      }
      promises::then(summary_store(access$scope,session$token),save,function(e) save(list(status="error")))
    })
    summary_view <- reactive({
      if (failure()) return(list(status="error"))
      saved <- summary_data()
      if (is.null(saved) || saved$status=="error") return(saved)
      now <- Sys.time()
      duel_summary_view(saved,team(),
        pick_future_calendar(tryCatch(calendar(),shiny.silent.error=function(e) NULL),
          resource_context(login(),league(),team())),now)
    })
    output$summary <- renderUI({ req(ctx()); duel_summary_ui(summary_view()) })
    # While on the game page, follow the factual worker around publication.
    # Countdown ticks use the browser clock and never request a database read.
    observe({
      req(ctx(),summary_access())
      view <- req(summary_view())
      checked <- as.numeric(summary_data()$checked)
      due <- if (!is.null(view$current)) checked+300 else Inf
      upcoming <- view$upcoming
      if (!is.null(upcoming)) {
        publication <- if (upcoming$published) checked+300
          else if (as.numeric(upcoming$opens)>checked) as.numeric(upcoming$opens) else checked+60
        due <- min(due,publication,as.numeric(upcoming$kickoff))
      }
      if (!is.finite(due)) return()
      remaining <- due-as.numeric(Sys.time())
      if (remaining>0) invalidateLater(min(.Machine$integer.max,ceiling(remaining*1000)),session)
      else summary_revision(isolate(summary_revision())+1L)
    })
    observeEvent(input$round,{
      s <- state()
      req(page()=="duels",mode() %in% c("mine","league"),length(s$details),input$round %in% pick_field(s$rounds,"id"))
      if (!identical(input$round,s$details[[1]]$id)) chosen(input$round)
    })
    can_manage <- reactive(identical(page(),"duels") && isTRUE(state()$admin))
    output$section <- renderText(mode())
    outputOptions(output,"section",suspendWhenHidden=FALSE)
    output$open_section <- renderText(if (section_open()) mode() else "menu")
    outputOptions(output,"open_section",suspendWhenHidden=FALSE)
    observeEvent(state(), {
      if (mode()=="admin" && !can_manage() && !failure()) {
        mode("mine")
        section_open(FALSE)
        updateRadioButtons(session,"mode",selected="mine")
      }
    })
    output$can_manage <- renderText(can_manage())
    outputOptions(output,"can_manage",suspendWhenHidden=FALSE)
    output$setting <- renderUI({
      req(mode()=="admin")
      if (failure()) return(fm_msg("duel.read_error"))
      req(can_manage())
      s <- state()
      actionButton(ns("toggle"),fm_msg(if(s$enabled)"duel.disable" else "duel.enable"),
        disabled=if(busy()) "disabled")
    })
    observeEvent(input$toggle,{
      s <- req(state())
      req(mode()=="admin",can_manage(),!busy())
      scope <- ctx()
      busy(TRUE)
      done <- function(v) {
        if(identical(isolate(ctx()),scope)) {
          busy(FALSE)
          if(!isTRUE(v$ok)) showNotification(fm_msg("duel.save_error"),type="error")
          bump()
        }
        NULL
      }
      promises::then(store("duel_enable",c(scope[c("p_actor","p_league")],list(p_enabled=!s$enabled,
        p_verified=if(!s$enabled) duel_activation_facts(resource_context(login(),league(),team())))),session$token),
        done,function(e) done(list()))
    })
    round <- reactive({ s <- req(state()); req(length(s$details)); s$details[[1]] })
    output$rounds <- renderUI({
      s <- state()
      if (!mode() %in% c("mine","league") || !length(s$rounds)) return(NULL)
      choices <- setNames(pick_field(s$rounds,"id"),pick_field(s$rounds,"number"))
      selectInput(ns("round"),fm_msg("plot.round"),choices,selected=chosen() %||% choices[1],selectize=FALSE)
    })
    options <- reactive({
      r <- round()
      pairs <- lapply(r$pairs,pick_ids)
      if(mode()=="mine") {
        pairs <- Filter(function(p) team() %in% p,pairs)
        pairs <- lapply(pairs,function(p) c(team(),setdiff(p,team())))
      }
      pairs
    })
    output$opponents <- renderUI({
      if (!mode() %in% c("mine","league")) return(NULL)
      pairs <- options()
      if(length(pairs)<2) return(NULL)
      labels <- vapply(pairs,function(p) paste(unlist(round()$teams[if(mode()=="mine")p[2] else p]),collapse=" – "),character(1))
      selectInput(ns("pair"),fm_msg(if(mode()=="mine")"duel.opponent" else "duel.league"),
        setNames(seq_along(pairs),labels),selectize=FALSE)
    })
    output$detail <- renderUI({
      if (mode()=="admin") return(NULL)
      if(failure()) return(fm_msg("duel.read_error"))
      s <- state()
      if(is.null(s)) return(fm_msg("ui.loading"))
      if(mode()=="standings") {
        if(!length(s$standings)) return(fm_msg("duel.no_draw"))
        tab <- dplyr::bind_rows(lapply(s$standings,function(t) data.frame(name=t$name,rank=fm_number(t$rank),
          points=fm_number(t$points),played=t$played)))
        return(tags$table(class="table",tags$thead(tags$tr(lapply(c("archive.rank","picks.manager","duel.played","archive.points"),function(k) tags$th(fm_msg(k))))),
          tags$tbody(lapply(seq_len(nrow(tab)),function(i) tags$tr(tags$td(duel_number(tab$rank[i])),
            tags$td(tab$name[i]),tags$td(tab$played[i]),tags$td(duel_number(tab$points[i])))))))
      }
      if(!length(s$details)) return(fm_msg("duel.no_draw"))
      pairs <- options()
      if(!length(pairs)) return(fm_msg("duel.no_match"))
      i <- suppressWarnings(as.integer(input$pair %||% 1L))
      if(is.na(i) || !i %in% seq_along(pairs)) i <- 1L
      r <- round()
      tagList(duel_rows_ui(r,pairs[[i]]),if(mode()=="mine" && length(pairs)==2) {
        values <- vapply(pairs,function(p) duel_result(r,p[1],p[2])$total[1],numeric(1))
        tags$p(fm_msg("duel.subtotals")," · ",duel_number(values[1])," / ",duel_number(values[2])," · ",
          fm_msg("duel.mean")," ",duel_number(mean(values)))
      })
    })
    list(refresh=bump)
  })
}
