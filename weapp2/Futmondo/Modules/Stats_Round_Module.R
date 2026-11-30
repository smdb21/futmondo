stat_category <- function(value) {
  fm_msg(c("stat.goals","stat.assists","stat.cards","stat.combined")[as.integer(value)+1L])
}

stat_round_UI <- function(id) {
  ns <- NS(id)
  tags$div(`data-fm-game`="stats_round",
    htmltools::htmlDependency("fm-pick-picker","1.0.0",src=normalizePath("www/pick-picker"),
      script="pick-picker.js",stylesheet="pick-picker.css"),
    uiOutput(ns("summary")),
    tags$nav(class="fm-home-grid",`aria-label`=fm_message_text("stat.title"),`data-fm-aria-label`="stat.title",
      pick_section_tile(ns,"entry","star","picks.make_picks"),pick_section_tile(ns,"results","users","picks.other_picks"),
      pick_section_tile(ns,"standings","trophy","picks.season_standings"),
      pick_section_tile(ns,"instructions","book-open","picks.instructions"),uiOutput(ns("admin_tile"),class="fm-game-config-tile")),
    uiOutput(ns("notice")),uiOutput(ns("body")))
}

stat_round_Server <- function(id,page,context,calendar,store=pick_rpc,enrolled=function() NULL,retry_enrollment=NULL) {
  moduleServer(id,function(input,output,session) {
    ns <- session$ns
    scope <- reactiveVal(NULL)
    rpc_scope <- function(ctx) {
      if (!nzchar(fm_scalar(ctx$account_id,"")) || !nzchar(fm_scalar(ctx$championship_id,"")) ||
          fm_scalar(ctx$season,"") %in% c("","unknown")) return(NULL)
      list(p_actor=ctx$account_id,p_league=ctx$championship_id,p_season=ctx$season)
    }
    observe({
      ctx <- if (identical(page(),"stats_round")) tryCatch(context(),shiny.silent.error=function(e) NULL)
      scope(rpc_scope(ctx))
    },priority=150)
    mode <- reactiveVal("menu")
    chosen <- reactiveVal(NULL)
    state <- reactiveVal(NULL)
    busy <- reactiveVal(FALSE)
    notice <- reactiveVal(NULL)
    revision <- reactiveVal(0L)
    refresh <- function() revision(isolate(revision())+1L)
    generation <- 0L
    active <- function() identical(isolate(page()),"stats_round")
    observeEvent(scope(),{
      generation <<- generation+1L
      state(NULL); chosen(NULL); mode("menu"); busy(FALSE); notice(NULL)
    },priority=100,ignoreNULL=FALSE)
    observeEvent(input$open_section,{
      dest <- input$open_section
      req(active(),dest %in% c("entry","results","standings","instructions","config"))
      if (dest=="config") req(isTRUE(state()$admin))
      chosen(NULL); mode(dest); notice(NULL)
    })
    projection <- reactive(if(mode() %in% c("entry","results","standings")) mode() else "menu")
    observe({
      args <- req(scope())
      confirmed <- identical(args,rpc_scope(isolate(enrolled())))
      view <- projection()
      round <- chosen()
      revision()
      generation <<- generation+1L
      ticket <- generation
      current <- function() !session$isClosed() && active() && ticket==generation && identical(isolate(scope()),args)
      accept <- function(v) {
        if (current()) {
          v$check_after_visit <- !confirmed && (identical(v$error,"permission") ||
            (is.null(v$error) && !isTRUE(v$admin)))
          v$view <- view
          v$checked <- Sys.time()
          state(v)
        }
        NULL
      }
      promises::then(store("stat_read",c(args,list(p_round=round,p_view=view)),session$token),
        accept,function(e) accept(list(error=TRUE)))
    })
    observe({
      s <- state()
      if (isTRUE(s$check_after_visit) && identical(req(scope()),rpc_scope(enrolled()))) refresh()
    })
    observe({
      req(identical(page(),"stats_round"))
      s <- req(state())
      if (!is.null(s$error)) return()
      cutoff <- if (!is.null(s$upcoming)) fm_time(s$upcoming$kickoff) else NULL
      due <- if (length(cutoff)) cutoff else if (isTRUE(s$enabled)) s$checked+60 else NULL
      if (is.null(due)) return()
      wait <- as.numeric(due)-as.numeric(Sys.time())
      if (wait<=0) { refresh(); return() }
      invalidateLater(min(.Machine$integer.max,ceiling(1000*wait)+5),session)
    })
    output$summary <- renderUI({
      req(identical(page(),"stats_round"))
      if (is.null(scope())) return(fm_msg("stat.need_league"))
      s <- state()
      if (is.null(s)) return(fm_msg("ui.loading"))
      if (identical(s$error,"permission")) return(fm_msg("stat.membership"))
      if (!is.null(s$error)) return(fm_msg("stat.read_error"))
      r <- s$upcoming
      upcoming <- if(is.null(r)) pick_future_calendar(tryCatch(calendar(),shiny.silent.error=function(e) NULL),context())
      next_row <- if (is.null(r) && nrow(upcoming$rows)) upcoming$rows[which.min(fm_time(upcoming$rows$kickoff)),,drop=FALSE]
      kickoff <- r$kickoff %||% next_row$kickoff
      tags$section(class="well well-sm fm-stat-summary",
        tags$strong(fm_msg(if (s$enabled) "stat.active" else "stat.inactive")),
        if (length(kickoff)) tagList(tags$h3(fm_msg("picks.starts",round=r$number %||% next_row$number,date=fm_date_arg(kickoff))),
          tags$span(class="fm-browser-countdown",`data-deadline`=as.numeric(fm_time(kickoff)),
            `data-server-now`=as.numeric(Sys.time()),format_round_countdown(fm_time(kickoff),Sys.time())))
        else tags$p(fm_msg(if(isTRUE(upcoming$complete)) "picks.no_upcoming" else "picks.unconfirmed")),
        if (!is.null(r)) tagList(tags$p(stat_category(r$category)),tags$strong(fm_msg("stat.progress",n=r$saved,total=r$required)),
          " · ",if(r$saved==r$required) fm_msg("stat.unlocked") else fm_msg("stat.remaining",n=r$required-r$saved))
        else if (s$enabled && length(kickoff)) tagList(tags$p(stat_category(s$next_category)),
          tags$p(fm_msg("stat.progress",n=0L,total=s$required)," · ",fm_msg("stat.preparing")))
        else tags$p(fm_msg("stat.no_action")))
    })
    output$admin_tile <- renderUI({
      if (isTRUE(state()$admin)) pick_section_tile(ns,"config","gear","picks.configuration")
    })
    output$notice <- renderUI({if (!is.null(notice())) tags$p(role="status",fm_msg(notice()))})
    current <- reactive({
      s <- req(state())
      req(is.null(s$error),identical(s$view,projection()))
      s
    })
    stamp <- function(r=NULL) paste(c(unlist(scope(),use.names=FALSE),mode(),r$id,pick_ids(r$mine)),collapse="/")
    command <- function(action,label,disabled=FALSE,r=NULL) tags$button(type="button",class="btn btn-primary",
      disabled=if(disabled) "disabled",`data-input`=ns("command"),`data-action`=action,`data-stamp`=stamp(r),
      onclick="Shiny.setInputValue(this.dataset.input,{action:this.dataset.action,stamp:this.dataset.stamp},{priority:'event'})",label)
    observeEvent(input$round,{
      r <- current()$round
      if (!is.null(r) && input$round %in% pick_field(current()$rounds,"id") && input$round!=r$id) chosen(input$round)
    })
    digits <- function(x) if (is.null(x)) fm_msg("picks.pending") else x
    output$body <- renderUI({
      req(scope())
      view <- mode()
      if (view=="menu") return(NULL)
      if (view=="instructions") return(tags$section(tags$h3(fm_msg("picks.instructions")),
        lapply(c("stat.rules_cycle","stat.rules_save","stat.rules_reveal","stat.rules_score"),function(k) tags$p(fm_msg(k)))))
      s <- current()
      if (view=="config") {
        req(s$admin)
        return(tagList(checkboxInput(ns("enabled"),fm_msg("stat.enable"),s$enabled),
          numericInput(ns("count"),fm_msg("stat.pick_limit"),s$required,min=1,step=1),
          command("configure",fm_msg("stat.save_settings"),busy())))
      }
      if (view=="standings") {
        return(tags$table(class="table",tags$thead(tags$tr(lapply(c("archive.rank","picks.manager","archive.points"),
          function(k) tags$th(fm_msg(k))))),tags$tbody(lapply(s$standings,function(row) tags$tr(
            tags$td(digits(row$rank)),tags$td(row$label),tags$td(digits(row$points),
              if(isTRUE(row$pending)) tagList(" · ",fm_msg("picks.pending"))))))))
      }
      r <- s$round
      if (is.null(r)) return(fm_msg("picks.no_published_round_yet"))
      selector <- selectInput(ns("round"),fm_msg("plot.round"),
        setNames(pick_field(s$rounds,"id"),pick_field(s$rounds,"number")),selected=r$id,selectize=FALSE)
      heading <- tagList(tags$h3(stat_category(r$category)),
        if (r$category==2L) tags$p(fm_msg("stat.weights")))
      if (view=="results") return(tagList(selector,heading,
        if (!isTRUE(r$reveal)) fm_msg("stat.private") else if (!length(s$entries)) fm_msg("stat.no_entries")
        else lapply(s$entries,function(e) tags$section(tags$h4(e$label," · ",fm_msg("stat.progress",n=length(e$players),total=r$required)),
          tags$ul(lapply(names(e$players),function(id) tags$li(r$names[[id]],
            if (isTRUE(r$closed)) tagList(" · ",digits(e$players[[id]]))))),
          if (isTRUE(r$closed)) tags$p(fm_msg("archive.points")," · ",digits(e$points))))))
      mine <- pick_ids(r$mine)
      locked <- if (length(mine)) tags$p(icon("lock")," ",fm_msg("stat.locked")," · ",
        paste(vapply(r$pool[mine],`[[`,character(1),"name"),collapse=", "))
      left <- r$required-length(mine)
      if (isTRUE(r$closed) || left<=0) return(tagList(selector,heading,locked,
        fm_msg(if(isTRUE(r$closed)) "picks.entries_closed" else "stat.unlocked")))
      pool <- r$pool[setdiff(names(r$pool),mine)]
      field <- function(key) vapply(pool,function(player) fm_scalar(player[[key]],""),character(1))
      rows <- data.frame(id=names(pool),name=field("name"),club=field("club"),club_label=field("club_label"),
        position=field("position"),logo=field("logo"),row.names=NULL)
      tagList(selector,heading,locked,pick_map_input(ns,rows,pick_display(rows),character(),left,"any",stamp(r)))
    })
    output$submit <- renderUI({
      r <- current()$round
      req(mode()=="entry",!is.null(r),!isTRUE(r$closed))
      ids <- pick_ids(input$players)
      valid <- length(ids)>0L && length(ids)<=r$required-length(r$mine) && all(ids %in% setdiff(names(r$pool),pick_ids(r$mine)))
      tagList(tags$p(fm_msg("stat.permanent")),command("add",fm_msg("stat.lock_n",n=length(ids)),!valid || busy(),r))
    })
    observeEvent(input$command,{
      s <- current()
      req(!busy())
      action <- input$command$action
      args <- scope()
      if (identical(action,"add")) {
        r <- s$round
        req(mode()=="entry",!is.null(r),!isTRUE(r$closed),is.null(chosen()) || identical(chosen(),r$id),
          identical(input$command$stamp,stamp(r)))
        ids <- unique(pick_ids(input$players))
        req(length(ids)>0L,all(ids %in% setdiff(names(r$pool),pick_ids(r$mine))))
        data <- list(round=r$id,players=as.list(ids))
      } else {
        req(identical(action,"configure"),mode()=="config",s$admin,identical(input$command$stamp,stamp()))
        if (!pick_count_valid(input$count)) { notice("stat.bad_count"); return() }
        data <- list(enabled=isTRUE(input$enabled),required=as.integer(input$count))
      }
      busy(TRUE); notice(NULL)
      done <- function(v) {
        if (!session$isClosed() && active() && identical(isolate(scope()),args)) {
          busy(FALSE)
          notice(if(isTRUE(v$ok)) NULL else "stat.save_check")
          refresh()
        }
        NULL
      }
      promises::then(store("stat_change",c(args,list(p_action=action,p_data=data)),session$token),
        done,function(e) done(list()))
    })
    list(refresh=function() {
      refresh()
      if (identical(isolate(state())$error,"permission") && is.function(retry_enrollment) &&
          is.null(isolate(enrolled()))) retry_enrollment()
    })
  })
}
