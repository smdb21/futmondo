stat_category <- function(value) {
  fm_msg(c("stat.goals","stat.assists","stat.cards","stat.combined")[as.integer(value)+1L])
}

stat_round_UI <- function(id) {
  ns <- NS(id)
  tags$div(class="fm-game-page", `data-fm-game`="stats_round", `data-fm-section-output`=ns("section"),
    fm_game_navigation_assets(),
    htmltools::htmlDependency("fm-pick-picker","1.0.0",src=normalizePath("www/pick-picker"),
      script="pick-picker.js",stylesheet="pick-picker.css"),
    tags$div(class="fm-game-menu", uiOutput(ns("summary")),
      tags$nav(class="fm-home-grid",`aria-label`=fm_message_text("stat.title"),`data-fm-aria-label`="stat.title",
        pick_section_tile(ns,"entry","star","picks.make_picks"),pick_section_tile(ns,"results","users","picks.other_picks"),
        pick_section_tile(ns,"standings","trophy","picks.season_standings"),
        pick_section_tile(ns,"instructions","book-open","picks.instructions"),uiOutput(ns("admin_tile"),class="fm-game-config-tile"))),
    uiOutput(ns("notice")),
    conditionalPanel("output.section && output.section !== 'menu'", ns=ns, class="fm-game-detail",
      fm_game_back_button(ns),uiOutput(ns("body"))))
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
    preferred <- reactiveVal(NULL)
    state <- reactiveVal(NULL)
    busy <- reactiveVal(FALSE)
    notice <- reactiveVal(NULL)
    revision <- reactiveVal(0L)
    refresh <- function() revision(isolate(revision())+1L)
    generation <- 0L
    active <- function() identical(isolate(page()),"stats_round")
    observeEvent(scope(),{
      generation <<- generation+1L
      state(NULL); chosen(NULL); preferred(NULL); mode("menu"); busy(FALSE); notice(NULL)
    },priority=100,ignoreNULL=FALSE)
    observeEvent(input$open_section,{
      dest <- input$open_section
      req(active(),scope(),dest %in% c("entry","results","standings","instructions","config"))
      if (dest=="config") req(isTRUE(state()$admin))
      chosen(NULL); mode(dest); notice(NULL)
    })
    observeEvent(input$back,{ mode("menu"); chosen(NULL) })
    output$section <- renderText(mode())
    outputOptions(output,"section",suspendWhenHidden=FALSE)
    projection <- reactive(if(mode() %in% c("entry","results","standings")) mode() else "menu")
    observe({
      args <- req(scope())
      confirmed <- identical(args,rpc_scope(isolate(enrolled())))
      view <- projection()
      round <- chosen()
      request_revision <- revision()
      generation <<- generation+1L
      ticket <- generation
      # Every successful detail response already contains the menu summary and role.
      saved <- isolate(state())
      if (view=="menu" && !is.null(saved) && is.null(saved$error) &&
          identical(saved$revision,request_revision)) {
        if (saved$view!="menu") {
          saved[c("round","rounds","entries","standings")] <- NULL
          saved$view <- "menu"
          state(saved)
        }
        return()
      }
      current <- function() !session$isClosed() && active() && ticket==generation && identical(isolate(scope()),args)
      accept <- function(v) {
        if (current()) {
          v$check_after_visit <- !confirmed && (identical(v$error,"permission") ||
            (is.null(v$error) && !isTRUE(v$admin)))
          v$view <- view
          v$revision <- request_revision
          v$checked <- Sys.time()
          preferred(v$preferred)
          state(v)
          if (is.null(v$error) && !isTRUE(v$admin) && isolate(mode())=="config") mode("menu")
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
    next_fixture <- reactive({
      schedule <- pick_future_calendar(tryCatch(calendar(),shiny.silent.error=function(e) NULL),context(),
        display_last_confirmed=TRUE)
      target <- preferred()
      selected <- stat_next_fixture(schedule$rows,target)
      round <- if (nrow(selected)) selected
      due <- schedule$valid_until
      if (!is.null(round)) due <- min(c(due,as.numeric(fm_time(round$kickoff))))
      # Advance the display at expiry or kickoff without polling the game or reading the calendar again.
      if (length(due)) {
        delay <- max(1,ceiling((due-as.numeric(Sys.time()))*1000)+1)
        invalidateLater(min(.Machine$integer.max,delay),session)
      }
      note <- if (!is.null(round) && !is.null(schedule$confirmed_at))
        tags$div(tags$small(fm_msg("stat.kickoff_confirmed_at",date=fm_date_arg(schedule$confirmed_at))))
      list(round=round,complete=is.null(target) && schedule$complete,note=note)
    })
    output$summary <- renderUI({
      req(identical(page(),"stats_round"))
      if (is.null(scope())) return(fm_game_summary(message=fm_msg("stat.need_league")))
      s <- state()
      if (is.null(s)) return(fm_game_summary(message=fm_msg("ui.loading")))
      if (!is.null(s$error)) return(fm_game_summary(message=fm_msg(
        if (identical(s$error,"permission")) "stat.membership" else "stat.read_error")))
      r <- s$upcoming
      schedule <- if (is.null(r)) next_fixture()
      next_round <- r %||% schedule$round
      fm_game_summary(status=fm_msg(if (s$enabled) "stat.active" else "stat.inactive"),
        round=next_round,complete=schedule$complete,round_note=schedule$note,
        if (!is.null(r) || (!is.null(next_round) && isTRUE(s$enabled)))
          fm_game_summary_row("games.category",stat_category(r$category %||% s$next_category)),
        if (!is.null(r)) fm_game_picks_row(r$saved,r$required,
          if (r$saved==r$required) fm_msg("stat.unlocked") else fm_msg("stat.remaining",n=r$required-r$saved))
        else if (isTRUE(s$enabled) && !is.null(next_round)) fm_game_picks_row(0L,s$required,fm_msg("stat.preparing"))
        else fm_game_summary_row("games.your_picks",fm_msg("stat.no_action")))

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
    # Allow the verified next fixture to be viewed before the worker freezes its player pool.
    pending_entry <- reactive({
      s <- current()
      if (mode()!="entry" || !is.null(s$upcoming)) return(NULL)
      candidate <- next_fixture()$round
      if (is.null(candidate) && !is.null(s$preferred))
        candidate <- list(id=s$preferred$id,number=s$preferred$number)
      if (!is.null(candidate) && !candidate$id %in% pick_field(s$rounds,"id")) candidate
    })
    observeEvent(input$round,{
      s <- current()
      pending <- pending_entry()
      if (!is.null(pending) && identical(input$round,pending$id)) chosen(NULL)
      else if (input$round %in% pick_field(s$rounds,"id") &&
               (!is.null(pending) || !identical(input$round,s$round$id))) chosen(input$round)
    })
    digits <- function(x) if (is.null(x)) fm_msg("picks.pending") else x
    output$body <- renderUI({
      req(scope())
      view <- mode()
      if (view=="menu") return(NULL)
      if (view=="instructions") return(tags$section(tags$h3(fm_msg("picks.instructions")),
        lapply(c("stat.rules_cycle","stat.rules_save","stat.rules_reveal","stat.rules_score"),function(k) tags$p(fm_msg(k)))))
      if (!is.null(state()$error)) return(fm_msg(
        if (identical(state()$error,"permission")) "stat.membership" else "stat.read_error"))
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
      pending <- pending_entry()
      preview <- !is.null(pending) && is.null(chosen())
      shown <- if (preview) pending else r
      if (is.null(shown)) {
        if (view!="entry") return(fm_msg("picks.no_published_round_yet"))
        return(tagList(tags$p(fm_msg(if (isTRUE(next_fixture()$complete)) "picks.no_upcoming" else "picks.unconfirmed")),
          fm_msg(if (s$enabled) "picks.no_published_round_yet" else "stat.inactive")))
      }
      choices <- setNames(pick_field(s$rounds,"id"),pick_field(s$rounds,"number"))
      if (!is.null(pending)) choices <- c(setNames(pending$id,as.character(pending$number)),choices)
      selector <- selectInput(ns("round"),fm_msg("plot.round"),choices,selected=shown$id,selectize=FALSE)
      start <- tags$p(if (is.null(shown$kickoff)) fm_msg("picks.unconfirmed") else
        fm_msg("picks.starts",round=shown$number,date=fm_date_arg(shown$kickoff)))
      if (preview) return(tagList(selector,start,next_fixture()$note,
        fm_msg(if (s$enabled) "stat.preparing" else "stat.inactive")))
      heading <- tagList(if (view=="entry") start,tags$h3(stat_category(r$category)),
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
