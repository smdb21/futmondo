
lineup_position_message <- function(role) {
  list(type='message',key=c(GK='filter.gk',DEF='filter.def',MID='filter.mid',FWD='filter.fwd')[[role]])
}

lineup_status_code <- function(row) {
  code<-tolower(trimws(fm_scalar(row[['status']],'')))
  available<-row[['available']]
  if(code%in%c('doubt','doubtful'))return('doubtful')
  if(code%in%c('injured','injured2','redcard','yellowcard','suspended','unavailable'))return(code)
  if(identical(available,FALSE))return('unavailable')
  if(code%in%c('ok','fit')||(!nzchar(code)&&isTRUE(available)))return('fit')
  'unconfirmed'
}

lineup_player_status_message <- function(code,player) {
  list(type='message',key=paste0('lineup.player_',code),args=list(player=player))
}

lineup_status_icon <- function(row) {
  code<-lineup_status_code(row)
  icon<-player_status_icon(code,'fm-lineup-status')
  if(is.null(icon))return(NULL)
  message<-lineup_player_status_message(code,row$name)
  label<-fm_message_text(message$key,message$args)
  attributes<-list(title=label,`data-fm-title`=message$key,
    `aria-label`=label,`data-fm-aria-label`=message$key,
    `data-fm-args`=as.character(jsonlite::toJSON(message$args,auto_unbox=TRUE)))
  icon$attribs[names(attributes)]<-attributes
  icon
}

lineup_pitch_info <- function(row,role,fit,bench,leaving) {
  code<-lineup_status_code(row)
  player<-row$name
  position<-if(!bench)lineup_position_message(role)
  position_issue<-if(!bench&&!isTRUE(fit))list(type='message',
    key=if(isFALSE(fit))'lineup.out_of_position'else'lineup.position_unconfirmed',
    args=list(player=player,position=position))
  status_issue<-if(code!='fit')lineup_player_status_message(code,player)
  departure<-if(leaving)list(type='message',key='lineup.leaves_by_kickoff')
  messages<-Filter(Negate(is.null),list(position_issue,status_issue,departure))
  message<-if(length(messages))Reduce(function(first,second)
    list(type='message',key='lineup.join_tooltip',args=list(first=first,second=second)),messages)else
    list(type='message',key=if(bench)'lineup.ready_bench'else'lineup.ready_position',
      args=if(bench)list(player=player)else list(player=player,position=position))
  status_icon<-if(!is.null(status_issue))player_status_icon(code,'fm-lineup-status')
  if(!is.null(status_icon))status_icon$attribs[c('title','aria-label','role')]<-NULL
  list(message=message,icons=shiny::span(`aria-hidden`='true',
    if(!is.null(position_issue))shiny::icon('triangle-exclamation',class='fm-lineup-position-alert'),
    status_icon,
    if(is.null(position_issue)&&is.null(status_issue))
      shiny::icon(if(leaving)'circle-exclamation'else'circle-check',
        class=if(leaving)'fm-lineup-position-alert'else'fm-lineup-position-ready')))
}

lineup_match_event_icons <- function(stats) {
  symbols<-c(goals='⚽',goal_assist='👟',att_pen_goal='Ⓟ✓',att_pen_miss='Ⓟ×',
    penalty_save='Ⓟ🧤',penalty_won='Ⓟ+',penalty_conceded='Ⓟ−',own_goals='↩⚽',
    yellow_card='🟨',red_card='🟥',saves='🧤')
  lapply(intersect(names(symbols),names(stats)),function(key){
    count<-stats[[key]]
    if(!is.numeric(count)||length(count)!=1L||!is.finite(count)||count<1)return(NULL)
    label<-paste(lineup_match_stat_labels[[key]],count,sep=' · ')
    shiny::span(class='fm-match-event',role='img',`aria-label`=label,title=label,
      shiny::span(`aria-hidden`='true',if(count>1)paste0(symbols[[key]],'×',count) else symbols[[key]]))
  })
}

lineup_save_label <- function() {
  fm_msg("lineup.save")
}

lineup_UI <- function(id, browse_history = FALSE) {
  ns<-shiny::NS(id)
  shiny::tagList(
    htmltools::singleton(shiny::tags$head(shiny::tags$script(src="match-player-stats.js"))),
    htmltools::singleton(shiny::tags$head(shiny::includeScript("www/lineup-player-info.js"))),
    shiny::tags$style(shiny::HTML("
      .fm-lineup-picker-list{max-height:60vh;overflow-y:auto}
      .fm-lineup-choice,.fm-lineup-picker-heading{display:grid;grid-template-columns:26px minmax(0,1fr) 58px 78px;gap:8px;align-items:center;padding:10px 8px}
      .fm-lineup-picker-heading{font-size:12px;color:var(--fm-muted,#647067)}
      .fm-lineup-picker-heading span:nth-last-child(-n+2){text-align:right}
      .fm-lineup-choice{width:100%;border:1px solid var(--fm-muted,#647067);border-radius:4px;margin-bottom:3px;background:transparent;color:var(--fm-text,#24382a);text-align:left;cursor:pointer}
      .fm-lineup-choice:hover,.fm-lineup-choice[aria-pressed=true]{background:var(--fm-surface-hover,rgba(128,160,140,.15))}
      .fm-lineup-choice:focus-visible{outline:2px solid var(--fm-warning,#bd8d1e);outline-offset:-2px}
      .fm-lineup-choice-name{min-width:0;overflow-wrap:anywhere}
      .fm-lineup-choice-name small{display:block;color:var(--fm-muted,#647067)}
      .fm-lineup-choice-label{display:flex;align-items:center;gap:6px;flex-wrap:wrap}
      .fm-lineup-choice-membership{display:inline-flex;flex-shrink:0}
      .fm-lineup-status{display:inline-flex;flex:0 0 auto;align-items:center;justify-content:center;font-size:14px;line-height:1}
      .fm-lineup-status-warning{color:var(--fm-warning,#b38012)}
      .fm-lineup-status-danger{color:var(--fm-danger,#c63c4a)}
      .fm-lineup-status-muted{color:var(--fm-muted,#647067)}
      .fm-lineup-departure{display:inline-grid;place-items:center;width:18px;height:18px;border-radius:50%;background:#ffd978;color:#3d2800;font-weight:700;font-size:13px;line-height:1}
      .fm-lineup-portrait>.fm-lineup-departure{position:absolute;left:0;bottom:2px}
      .fm-lineup-departure-legend{display:flex;align-items:center;gap:.4rem;margin-bottom:.5rem}
      .fm-lineup-departure-legend>.fm-lineup-departure{flex:none}
      .fm-lineup-choice-total,.fm-lineup-choice-average{text-align:right;font-variant-numeric:tabular-nums}
      .fm-lineup-choice-crest{width:24px;height:24px;object-fit:contain}
      .fm-lineup-incoming img{filter:grayscale(1)}
      .fm-lineup-incoming-label{display:block;font-size:.72rem;overflow-wrap:anywhere}
      .fm-lineup-fixtures{margin-top:24px;padding-top:16px;border-top:1px solid var(--fm-border,#d8e2da)}
      .fm-lineup-fixtures h3{margin-top:0;font-size:20px}
      .fm-lineup-fixtures-note{font-size:12px;color:var(--fm-muted,#647067);overflow-wrap:anywhere}
      .fm-lineup-fixtures-list{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:10px;list-style:none;padding:0}
      .fm-lineup-fixture{min-width:0}
      .fm-lineup-match-open{width:100%;padding:12px;border:1px solid var(--fm-border,#d8e2da);border-radius:8px;background:transparent;color:inherit;text-align:left;cursor:pointer}
      .fm-lineup-match-open:hover{background:var(--fm-surface-hover,rgba(128,160,140,.15))}
      .fm-lineup-match-open:focus-visible{outline:2px solid var(--fm-warning,#bd8d1e);outline-offset:2px}
      .fm-match-clubs{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:16px}
      .fm-match-clubs h4,.fm-match-clubs td:first-child{overflow-wrap:anywhere}
      .fm-match-clubs td:last-child,.fm-match-clubs th:last-child{text-align:right;font-variant-numeric:tabular-nums}
      .fm-match-controls{display:flex;gap:8px 16px;flex-wrap:wrap}
      .fm-match-controls label{flex:1 1 10em}
      .fm-match-clubs summary{cursor:pointer;padding:4px 0}
      .fm-match-clubs summary img{object-fit:contain;margin-right:5px;vertical-align:middle}
      .fm-match-role{display:inline-block;padding:1px 5px;border:1px solid currentColor;border-radius:4px;font-size:.8em;margin-left:4px}
      .fm-match-event{display:inline-block;margin-left:.3em;white-space:nowrap;font-size:.85em;line-height:1.25}
      .fm-match-own-xi{background:rgba(65,166,115,.16)}
      .fm-match-own-bench{background:rgba(202,151,65,.16)}
      .fm-match-stats{display:grid;grid-template-columns:minmax(0,1fr) auto;gap:2px 8px;margin:6px 0;font-size:.9em}
      .fm-match-stats dd{margin:0;text-align:right;font-variant-numeric:tabular-nums}
      .fm-match-comparison th,.fm-match-comparison td{text-align:center;overflow-wrap:anywhere}
      .fm-match-comparison table{width:100%;table-layout:fixed}
      .fm-possession-bar{display:flex;height:10px;background:#ce8843;border-radius:6px;overflow:hidden}
      .fm-possession-bar span{background:#268689}
      .fm-match-board{display:grid;grid-template-columns:minmax(0,1fr) auto minmax(0,1fr);gap:clamp(6px,2vw,20px);align-items:center;padding:14px 4px;text-align:center}
      .fm-match-board-team{display:grid;justify-items:center;gap:6px;min-width:0;font-weight:600;overflow-wrap:anywhere}
      .fm-match-board-team img{object-fit:contain}
      .fm-match-board-score{display:block;white-space:nowrap;font-size:clamp(24px,5vw,36px);line-height:1.2;font-variant-numeric:tabular-nums}
      .fm-match-board-status{display:block;font-size:13px;margin-top:4px}
      .fm-match-meta{display:flex;flex-wrap:wrap;gap:4px 16px;justify-content:center;color:var(--fm-muted,#647067);font-size:12px}
      .fm-match-points-heading{border-top:1px solid var(--fm-border,#d8e2da);padding-top:14px;margin:16px 0 6px;font-size:16px}
      .fm-match-feedback{font-size:13px;margin:4px 0}
      .fm-match-footer{display:inline-flex;align-items:center;gap:8px}
      .modal-content:has(.fm-match-footer){display:flex;flex-direction:column;max-height:calc(100vh - 60px);max-height:calc(100dvh - 60px)}
      .modal-content:has(.fm-match-footer) .modal-body{overflow-y:auto;min-height:0}
      @media(max-width:600px){.fm-match-clubs{grid-template-columns:minmax(0,1fr)}}
      .fm-lineup-fixture-time{display:block;font-size:12px;color:var(--fm-muted,#647067);margin-bottom:6px}
      .fm-lineup-fixture-teams{display:grid;grid-template-columns:minmax(0,1fr) auto minmax(0,1fr);gap:10px;align-items:center}
      .fm-lineup-fixture-team{display:flex;align-items:center;gap:6px;min-width:0;font-weight:600}
      .fm-lineup-fixture-team-name{min-width:0;overflow-wrap:anywhere}
      .fm-lineup-fixture-crest{width:24px;height:24px;flex:0 0 24px;object-fit:contain}
      .fm-lineup-fixture-away{justify-content:flex-end;text-align:right}
      .fm-lineup-fixture-away>.fm-lineup-fixture-crest{order:1}
      .fm-lineup-fixture-score{text-align:center;white-space:nowrap;font-variant-numeric:tabular-nums}
      .fm-lineup-fixture-score small{display:block;font-size:11px}
      .fm-lineup-fixture-vs{font-size:12px;color:var(--fm-muted,#647067)}
      @media(max-width:600px){.fm-lineup-fixtures-list{grid-template-columns:minmax(0,1fr)}}
    ")),
    coach_preference_script(),
    shiny::div(class='fm-lineup-editor',
      if (!browse_history) shiny::h2(fm_msg("ui.lineup")),
      if (browse_history) shiny::uiOutput(ns('browse_rounds')) else shiny::div(class='fm-lineup-view',
        shiny::radioButtons(ns('view'),shiny::span(class='sr-only',fm_msg("ui.lineup_to_view")),
          choiceNames=list(fm_msg('lineup.upcoming'), fm_msg('lineup.current')), choiceValues=c('upcoming','current'),selected='upcoming',inline=TRUE)),
      shiny::conditionalPanel(if (browse_history) "output.round_view === 'current'" else "input.view === 'current'",ns=ns,
        if (!browse_history) shiny::uiOutput(ns('current_round')),shiny::uiOutput(ns('live-pitch'))),
      if (browse_history) shiny::conditionalPanel("output.round_view === 'history'",ns=ns,
        shiny::uiOutput(ns('history_pitch'))),
      shiny::conditionalPanel(if (browse_history) "output.round_view === 'upcoming'" else "input.view !== 'current'",ns=ns,
      shiny::div(class='fm-lineup-round-meta',shiny::uiOutput(ns('heading')),
        shiny::div(class='fm-coach-control',
          shiny::checkboxInput(ns('automatically_hire_coach'),fm_msg("ui.automatically_hire_coach"),value=TRUE),
          shiny::uiOutput(ns('coach_status')))),
      shiny::div(class='fm-lineup-controls',
        shiny::div(class='fm-lineup-optimize-controls',
          shiny::actionButton(ns('best'),fm_msg("ui.optimize"),icon=shiny::icon('wand-magic-sparkles')),
          shiny::numericInput(ns('recent_n'),fm_msg("ui.recent_rounds"),value=3,min=1,max=20,step=1)),
        shiny::tags$details(class='fm-lineup-options',shiny::tags$summary(fm_msg("ui.player_options")),
          shiny::div(class='fm-lineup-availability',
            shiny::checkboxInput(ns('include_doubtful'),shiny::span(
              title='Allow doubtful players when optimizing. Injured, suspended and unavailable players are always excluded from the starting XI and bench.',
              fm_msg("ui.include_doubtful_players")),FALSE,width='100%'),
            shiny::checkboxInput(ns('require_bench_coverage'),shiny::span(
              title='When enabled, Optimize requires separate substitutes covering defender, midfielder and forward. Substitutes cover their primary position only. Goalkeeper cover is not required. The starting XI or formation may change to leave this cover on the bench. If no eligible lineup can provide it, your draft is kept.',
              fm_msg("ui.require_full_outfield_bench_coverage")),FALSE,width='100%'),
            shiny::checkboxInput(ns('include_incoming'),fm_msg("ui.include_incoming_players"),TRUE,width='100%')))),
      shiny::div(class='fm-lineup-actions',
        shiny::actionButton(ns('save'),lineup_save_label(),
          icon=shiny::icon('floppy-disk'),class='btn-primary',disabled=TRUE,`aria-label`='Save to LigaRadar', `data-fm-aria-label` = "lineup.save"),
        shiny::actionButton(ns('clear'),fm_msg("lineup.clear"),
          icon=shiny::icon('eraser'),`aria-label`='Clear lineup', `data-fm-aria-label` = "lineup.clear",title='Clear lineup'),
        shiny::actionButton(ns('reset'),fm_msg("lineup.undo"),
          icon=shiny::icon('rotate-left'),`aria-label`='Undo changes', `data-fm-aria-label` = "lineup.undo",
          title='Restore the latest lineup loaded from or successfully saved to LigaRadar'),
        shiny::actionButton(ns('reload'),label=NULL,icon=shiny::icon('rotate'),`aria-label`='Refresh lineup', `data-fm-aria-label` = "lineup.refresh",
          title='Reload the official lineup, squad and rules from LigaRadar; keep your unsaved changes')),
      shiny::uiOutput(ns('status')),shiny::uiOutput(ns('schedule_status')),
      shiny::uiOutput(ns('save_control')),
      shiny::div(class='fm-lineup-summary',
        shiny::div(class='fm-lineup-formation',shiny::uiOutput(ns('formation_control'))),
        shiny::tagAppendAttributes(shiny::uiOutput(ns('expected_points')),class='fm-lineup-total')),
      shiny::uiOutput(ns('pitch')),shiny::uiOutput(ns('captain_control')),
      shiny::uiOutput(ns('arrival_status')),shiny::uiOutput(ns('fixture_history_control'))),
      shiny::uiOutput(ns('fixtures'))))
}
lineup_Server <- function(id,is_module_active,login_token,championship_id,user_team_id,round_catalog,
  refresh_trigger=NULL,history_refresh_trigger=NULL,clause_transfers_source=NULL,clause_transfers_refresh=NULL,round_catalog_state=NULL,
  coach_source=NULL,browse_history=FALSE) {
  shiny::moduleServer(id,function(input,output,session){
    page_active <- is_module_active
    picked_browse_round <- shiny::reactiveVal(NULL)
    browse_groups <- shiny::reactive({
      shiny::req(page_active(), identity())
      groups <- lineup_current_groups(round_catalog(), fixture_scope())
      deadlines <- unlist(lapply(groups, `[[`, "changes_at"), use.names = FALSE)
      if (length(deadlines)) shiny::invalidateLater(min(.Machine$integer.max,
        ceiling((min(deadlines) - as.numeric(Sys.time())) * 1000) + 1), session)
      groups
    })
    history_active <- shiny::reactive(isTRUE(browse_history) && isTRUE(page_active()))
    own_history_read <- if (browse_history) factual_read_adapter(session, "get_user_team_rounds",
      login_token, championship_id, user_team_id, is_active = history_active,
      refresh_trigger = refresh_trigger, state_only = TRUE)
    own_history_state <- shiny::reactive({
      shiny::req(browse_history, page_active(), identity())
      own_history_read(login = login_token(), championship_id = championship_id(), user_team_id = user_team_id())
    })
    own_history_rows <- shiny::reactive(classification_round_rows(
      own_history_state()$data, user_team_id(), "", round_catalog(), include_id = TRUE))
    browse_rounds <- shiny::reactive(lineup_browse_rounds(round_catalog(), browse_groups(), own_history_rows()))
    own_round_points <- function(round_id) {
      if (!browse_history) return(NA_real_)
      rows <- own_history_rows()
      rows$points[match(round_id, rows$round_id)]
    }
    browse_ready <- shiny::reactive(length(browse_rounds()) > 0L ||
      (is.data.frame(round_catalog()) && nrow(round_catalog()) > 0L && !isTRUE(own_history_state()$loading)))
    browse_selection <- shiny::reactive({
      rounds <- browse_rounds()
      picked <- picked_browse_round()
      if (identical(picked, "upcoming") || isTRUE(picked %in% names(rounds))) return(picked)
      if (length(rounds)) names(rounds)[1L] else "upcoming"
    })
    round_view <- shiny::reactive({
      if (!browse_history) return(if (identical(input$view, "current")) "current" else "upcoming")
      if (!isTRUE(page_active())) return("inactive")
      if (!browse_ready()) return("loading")
      selected <- browse_selection()
      if (identical(selected, "upcoming")) "upcoming" else
        if (selected %in% c(names(browse_groups()), live_sub_rounds(round_catalog())$round_id)) "current" else "history"
    })
    live_active <- shiny::reactive(isTRUE(page_active()) && identical(round_view(), "current"))
    is_module_active <- shiny::reactive(isTRUE(page_active()) && identical(round_view(), "upcoming"))
    output$round_view <- shiny::renderText(round_view())
    shiny::outputOptions(output, "round_view", suspendWhenHidden = FALSE)
    shiny::observeEvent(identity(), picked_browse_round(NULL), ignoreNULL = FALSE, priority = 100)
    shiny::observe({
      shiny::req(browse_history, page_active(), browse_ready())
      if (is.null(picked_browse_round())) picked_browse_round(browse_selection())
    })
    shiny::observeEvent(input$browse_round, {
      shiny::req(browse_history, page_active())
      value <- input$browse_round
      if (identical(value, "upcoming") || value %in% names(browse_rounds())) picked_browse_round(value)
    })
    output$browse_rounds <- shiny::renderUI({
      rounds <- browse_rounds()
      state <- own_history_state()
      calendar <- if (is.function(round_catalog_state)) round_catalog_state() else list(loading = FALSE)
      failure <- state$error %||% calendar$error
      if (!browse_ready()) {
        if (!is.null(failure)) return(fm_info(resource_failure_message(failure), error = TRUE))
        if (!isTRUE(state$loading) && !isTRUE(calendar$loading))
          return(fm_info(fm_msg("ui.round_identity_unavailable"), error = TRUE))
        return(shiny::div(role = "status", fm_msg("ui.loading")))
      }
      shiny::tagList(if (!is.null(failure)) fm_info(resource_failure_message(failure), error = TRUE),
        shiny::div(class = "fm-lineup-browse", shiny::radioButtons(session$ns("browse_round"), fm_msg("standings.select_round"),
        choiceNames = c(list(fm_msg("standings.next_round")),
          unname(lapply(rounds, function(r) fm_msg("home.round", round = r$number)))),
        choiceValues = c("upcoming", names(rounds)), selected = shiny::isolate(browse_selection()), inline = TRUE)))
    })
    historical_active <- shiny::reactive(isTRUE(page_active()) && identical(round_view(), "history"))
    history_read <- if (browse_history) factual_read_adapter(session, "get_round_lineup_snapshot", login_token,
      championship_id, user_team_id, is_active = historical_active, refresh_trigger = refresh_trigger, state_only = TRUE)
    output$history_pitch <- shiny::renderUI({
      shiny::req(historical_active())
      round <- browse_rounds()[[browse_selection()]]
      shiny::req(round)
      result <- history_read(login = login_token(), championship_id = championship_id(),
        user_team_id = user_team_id(), round_id = round$id)
      if (is.null(result$data)) {
        if (isTRUE(result$loading)) return(shiny::div(role = "status", fm_msg("ui.loading")))
        return(fm_info(resource_failure_message(result$error), error = TRUE))
      }
      shiny::tagList(if (identical(attr(result$data, "fetch_status"), "stale"))
        fm_info(fm_msg("ui.showing_the_saved_lineup_while_the_latest_source"), error = !is.null(result$error)),
        round_lineup_pitch_ui(result$data$answer, rounds=round_catalog(), round_id=round$id,
          published_points=own_round_points(round$id)))
    })
    live_rounds <- shiny::reactive({
      shiny::req(live_active(),identity())
      if (browse_history) return(browse_groups())
      now <- Sys.time()
      groups <- lineup_current_groups(round_catalog(),fixture_scope(),now)
      deadlines <- unlist(lapply(groups,'[[','changes_at'),use.names=FALSE)
      if(length(deadlines))shiny::invalidateLater(min(.Machine$integer.max,ceiling((min(deadlines)-as.numeric(now))*1000)+1),session)
      groups
    })
    output$current_round <- shiny::renderUI({
      rounds <- live_rounds()
      if(!length(rounds))return(fm_info(fm_msg("ui.no_round_is_confirmed_in_progress"),inline=TRUE))
      label <- function(r)if(r$groups>1L)fm_msg("lineup.current_group",round=r$number,group=r$group,groups=r$groups) else
        fm_msg("home.round",round=r$number)
      if(length(rounds)==1L)return(shiny::h3(label(rounds[[1L]])))
      previous <- shiny::isolate(input$live_round)
      shiny::radioButtons(session$ns("live_round"),fm_msg("ui.round_in_progress"),
        choiceNames=unname(lapply(rounds,label)),choiceValues=names(rounds),inline=TRUE,
        selected=if(isTRUE(previous %in% names(rounds)))previous else names(rounds)[1L])
    })
    current_group <- shiny::reactive({
      rounds <- live_rounds()
      if (browse_history) return(browse_rounds()[[browse_selection()]])
      if(!length(rounds))return(NULL)
      selected <- input$live_round
      if(isTRUE(selected %in% names(rounds)))rounds[[selected]] else rounds[[1L]]
    })
    live_round <- shiny::reactive(current_group()[c('id','number')])

    # Resolve the login preference even while the Lineup tab is hidden.
    if(!is.null(coach_source)){
      preference_generation<-0L;preference_ready<-shiny::reactiveVal(FALSE);preference_warning<-shiny::reactiveVal("")
      shiny::observeEvent(coach_source$key(),{
        preference_generation<<-preference_generation+1L;preference_ready(FALSE)
        key<-coach_source$key();if(is.null(key))return()
        session$sendCustomMessage("coach_preference",list(key=key,input=session$ns("coach_preference_ready"),
          checkbox=session$ns("automatically_hire_coach"),nonce=preference_generation))
      },ignoreNULL=FALSE)
      shiny::observeEvent(input$coach_preference_ready,{
        message<-input$coach_preference_ready
        shiny::req(identical(as.integer(message$nonce),preference_generation),identical(message$key,coach_source$key()))
        if(!isTRUE(message$available)){
          preference_warning("Saved preference could not be read. Automatic hiring is disabled for this login.")
          shiny::updateCheckboxInput(session,"automatically_hire_coach",value=FALSE)
          coach_source$set_preference(message$key,FALSE);return()
        }
        preference_warning("")
        if(isTRUE(coach_source$set_preference(message$key,message$enabled)))preference_ready(TRUE)
      })
      shiny::observeEvent(input$automatically_hire_coach,{
        shiny::req(preference_ready());enabled<-isTRUE(input$automatically_hire_coach)
        coach_source$set_preference(coach_source$key(),enabled)
        session$sendCustomMessage("coach_preference_save",list(key=coach_source$key(),enabled=enabled,input=session$ns("coach_preference_saved")))
      },ignoreInit=TRUE)
      shiny::observeEvent(input$coach_preference_saved,{
        message<-input$coach_preference_saved;shiny::req(identical(message$key,coach_source$key()))
        preference_warning(if(isTRUE(message$ok))""else "Your choice applies to this login, but this browser could not remember it.")
      })
      output$coach_status<-shiny::renderUI({
        status<-coach_source$status()
        warning<-preference_warning()
        failed_check<-startsWith(status,"Coach check: ")
        message<-if(failed_check)shiny::tagList(fm_msg("lineup.coach_check")," ",
          fm_known_message(substring(status,nchar("Coach check: ")+1L)))else fm_known_message(status)
        fm_info(message,if(nzchar(warning))shiny::tagList(" ",fm_known_message(warning)),
          error=nzchar(warning)||failed_check||grepl("could not|unavailable|unsupported",status,ignore.case=TRUE))
      })
    }
    source<-shiny::reactiveVal(NULL);draft<-shiny::reactiveVal(NULL);loading<-shiny::reactiveVal(FALSE)
    saving<-shiny::reactiveVal(FALSE);notice_value<-shiny::reactiveVal('');notice_error<-shiny::reactiveVal(FALSE);cache_issue<-shiny::reactiveVal('')
    notice<-function(value,error=FALSE){
      if(missing(value))return(notice_value())
      notice_error(isTRUE(error));notice_value(value)
    }
    selected<-shiny::reactiveVal(NULL);picker_notice<-shiny::reactiveVal('');picker_sequence<-0L;best_note<-shiny::reactiveVal('');reload<-shiny::reactiveVal(0L)
    best_request<-shiny::reactiveVal(NULL);best_sequence<-0L;best_scheduled<-NULL;best_basis<-shiny::reactiveVal(NULL)
    preview<-shiny::reactiveVal(NULL);schedule_status<-shiny::reactiveVal(NULL)
    schedule_error<-shiny::reactiveVal(FALSE);schedule_change<-shiny::reactiveVal(0L)
    schedule_busy<-shiny::reactiveVal(FALSE);pending_save<-shiny::reactiveVal(NULL)
    owner<-paste0('lineup:',session$token);generation<-0L;closed<-FALSE;loaded_key<-NULL;requests<-list();request_sequence<-0L;retained<-list();retained_account<-NULL
    identity<-shiny::reactive({
      auth<-login_token();if(!valid_login(auth))return(NULL)
      if(exists('league_context_revision',mode='function'))league_context_revision()
      ctx<-resource_context(auth,championship_id(),user_team_id())
      list(account=ctx$account_id,championship=ctx$championship_id,team=ctx$user_team_id,
        competition=ctx$competition_id,season=ctx$season,scoring=ctx$scoring_version)
    })
    calendar_targets<-shiny::reactive({
      rounds<-round_catalog();now<-Sys.time()
      editable<-lineup_target(rounds,now)
      fixtures<-lineup_match_rounds(rounds,now)
      boundaries<-c(as.numeric(editable$starts_at),as.numeric(fixtures$next_round$starts_at))
      if(length(boundaries)&&isTRUE(is_module_active()))
        shiny::invalidateLater(min(.Machine$integer.max,ceiling(1000*(min(boundaries)-as.numeric(now)))+1),session)
      list(editable=editable,fixtures=fixtures)
    })
    target<-shiny::reactive(calendar_targets()$editable)
    fixture_scope<-shiny::reactive({
      who<-identity()
      list(account_id=who$account,championship_id=who$championship,competition_id=who$competition,season=who$season)
    })
    draft_round<-shiny::reactive({
      if(!is.null(target()))return(target())
      lineup_fixture_draft_round(round_catalog(),calendar_targets()$fixtures$next_round,fixture_scope())
    })
    fixture_clubs_read<-factual_read_adapter(session,'get_real_clubs',login_token,championship_id,user_team_id,
      is_active=page_active,refresh_trigger=refresh_trigger,state_only=TRUE)
    match_pick<-shiny::reactiveVal(NULL)
    checked_match<-shiny::reactiveVal(NULL)
    match_busy<-shiny::reactiveVal(FALSE)
    match_message<-shiny::reactiveVal('')
    match_sequence<-0L
    checked_scores<-shiny::reactiveVal(list())
    match_started<-shiny::reactive({
      pick<-match_pick()
      if(is.null(pick))return(FALSE)
      seconds<-as.numeric(difftime(fm_time(pick$row$kickoff),Sys.time(),units='secs'))
      if(!is.finite(seconds))return(identical(pick$row$status,'F')||isTRUE(fm_number(pick$row$minute)>0))
      if(seconds<=0)return(TRUE)
      shiny::invalidateLater(min(86400000,max(1000,seconds*1000)),session)
      FALSE
    })
    match_round_lineup<-live_sub_server("live",live_active,login_token,championship_id,user_team_id,live_round,round_catalog,
      match_round=function(){
        if(isTRUE(page_active()) && match_started())list(id=match_pick()$row$round_id)
      }, published_points=own_round_points)
    match_read<-factual_read_adapter(session,'get_lineup_match_details',login_token,championship_id,user_team_id,
      is_active=function()isTRUE(page_active())&&match_started(),state_only=TRUE)
    local_transfer_refresh<-shiny::reactive(list(shared=if(is.function(refresh_trigger))refresh_trigger()else 0L,local=reload()))
    transfers<-if(is.function(clause_transfers_source))clause_transfers_source else
      incoming_clause_source(session,login_token,championship_id,user_team_id,is_module_active,local_transfer_refresh)
    current_departures<-function()clause_departure_round_state(transfers(),draft_round())
    departures<-resource_display_source(session,current_departures)
    departure_issues<-function(value,state=departures()){
      issues<-character()
      if(!isTRUE(state$complete))issues<-c(issues,paste('Departure eligibility is not verified.',
        state$error %||% 'Waiting for the current clause departure details.'))
      if(any(c(value$starters,value$bench)%in%state$excluded_ids))issues<-c(issues,
        'A selected player leaves by the next round start; replace them before saving')
      issues
    }
    context<-function(){
      who<-shiny::isolate(identity());season<-who$season;scoring<-who$scoring
      shared<-session$rootScope()$userData$shared_round_points
      entry<-if(!is.null(shared))tryCatch(shiny::isolate(shared$entry()),error=function(e)NULL)else NULL
      if(!is.null(entry)&&identical(entry$context$account_id,who$account)&&identical(entry$context$championship_id,who$championship)&&identical(entry$context$user_team_id,who$team)&&
         identical(fm_scalar(entry$context$competition_id,'unknown'),who$competition)&&identical(entry$season,who$season)){
        if(!identical(entry$season,'unknown'))season<-entry$season
        # Historical rows may still use an earlier scoring configuration. They
        # can fill unknown scope, but cannot replace independently known current
        # identity used by the lineup source and durable snapshot key.
        if(!fm_context_known(scoring))scoring<-entry$scoring
      }
      resource_context(shiny::isolate(login_token()),who$championship,who$team,season=season,scoring_version=scoring,session_id=session$token,competition_id=who$competition)
    }
    key_for<-function(who,next_round)paste(who$account,who$championship,who$team,who$competition,who$season,who$scoring,
      next_round$id %||% '',if(is.null(next_round))''else as.numeric(next_round$starts_at),sep='\034')
    current<-function(g,key)!closed&&identical(g,generation)&&identical(shiny::isolate(key_for(identity(),draft_round())),key)
    persist<-function(data,ctx,round_id,g,key){
      promises::then(lineup_snapshot_store(ctx,round_id,data,owner),function(ok){
        if(current(g,key))cache_issue(if(isTRUE(ok))''else 'Database cache is not configured; this lineup is available in the current session.');NULL
      },function(error){if(current(g,key))cache_issue(lineup_snapshot_failure(error));NULL})
      invisible(NULL)
    }
    accept<-function(data,replace=FALSE){
      source(data)
      if(is.null(shiny::isolate(draft()))||replace){draft(data$official);shiny::updateSelectInput(session,'formation',selected=data$official$strategy)}
    }
    fetch<-function(force=FALSE,follow_official=FALSE){
      who<-shiny::isolate(identity());if(is.null(who)||!isTRUE(shiny::isolate(is_module_active())))return(invisible(NULL))
      next_round<-shiny::isolate(target());key<-key_for(who,shiny::isolate(draft_round()));ctx<-context();g<-generation;auth<-shiny::isolate(login_token())
      if(identical(requests[[key]]$generation,g))return(invisible(NULL))
      request_sequence<<-request_sequence+1L;token<-list(generation=g,sequence=request_sequence)
      loading(TRUE);requests[[key]]<<-token;notice('Loading lineup…')
      apply_snapshot<-function(data){
        prior<-shiny::isolate(source());value<-shiny::isolate(draft())
        clean<-!is.null(prior)&&!is.null(value)&&identical(lineup_identity(value),lineup_identity(prior$official))
        accept(data,replace=follow_official&&clean)
      }
      finish<-function(data,error=NULL,save=TRUE){
        if(identical(requests[[key]],token))requests[[key]]<<-NULL
        if(!current(g,key))return(NULL)
        loading(FALSE)
        if(!is.null(error)){notice(paste('Could not load current lineup.',resource_failure_message(error)),error=TRUE);return(NULL)}
        apply_snapshot(data);notice('');if(save)persist(data,ctx,next_round$id %||% '',g,key);NULL
      }
      live<-function(){
        if(!current(g,key)){if(identical(requests[[key]],token))requests[[key]]<<-NULL;return(invisible(NULL))}
        promise<-tryCatch(lineup_fetch_bundle(auth,ctx,next_round,owner,is_current=function()current(g,key)),error=function(e)promises::promise_reject(e))
        promises::then(promise,function(data)finish(data),function(error)finish(NULL,error));invisible(NULL)
      }
      if(force){live();return(invisible(NULL))}
      promises::then(lineup_snapshot_store(ctx,next_round$id %||% '',owner=owner),function(saved){
        if(!current(g,key)){if(identical(requests[[key]],token))requests[[key]]<<-NULL;return(NULL)}
        if(!is.null(saved) && !is.null(next_round) &&
           !isTRUE(fm_time(saved$source$target_starts)==next_round$starts_at))saved<-NULL
        if(!is.null(saved))apply_snapshot(saved)
        if(lineup_snapshot_fresh(saved)){finish(saved,save=FALSE);return(NULL)}
        live();NULL
      },function(error){if(current(g,key))cache_issue('Saved lineup could not be read; loading from LigaRadar.');live();NULL})
      invisible(NULL)
    }
    editor_touched<-FALSE
    session$onSessionEnded(function(){closed<<-TRUE;generation<<-generation+1L;fm_transport_cancel(owner)})
    shiny::observe({
      who<-identity()
      if(is.null(who)){
        generation<<-generation+1L;loaded_key<<-NULL;retained<<-list();source(NULL);draft(NULL);selected(NULL);best_request(NULL);saving(FALSE)
        preview(NULL);pending_save(NULL);schedule_status(NULL);schedule_busy(FALSE);return()
      }
      if(!identical(retained_account,who$account)){retained<<-list();loaded_key<<-NULL;source(NULL);draft(NULL);retained_account<<-who$account}
      shiny::req(is_module_active());key<-key_for(who,draft_round())
      if(!identical(key,loaded_key)){
        if(!is.null(loaded_key)){
          prior_plan<-shiny::isolate(preview())
          retained[[loaded_key]]<<-list(source=shiny::isolate(source()),draft=shiny::isolate(draft()),
            best_basis=shiny::isolate(best_basis()),preview=if(!isTRUE(prior_plan$confirmed))prior_plan)
        }
        # Keep only this account's two most recently visited league-round drafts.
        retained<<-tail(Filter(function(x)!is.null(x$source),retained),2L)
        preview(NULL);pending_save(NULL);schedule_status(NULL);schedule_busy(FALSE)
        generation<<-generation+1L;loaded_key<<-key;saving(FALSE);loading(FALSE);selected(NULL);best_request(NULL);notice('');best_note('');cache_issue('')
        editor_touched<<-FALSE
        prior<-retained[[key]];source(prior$source);draft(prior$draft);best_basis(prior$best_basis);preview(prior$preview)
        if(!is.null(prior$draft))shiny::updateSelectInput(session,'formation',selected=prior$draft$strategy)
        fetch(FALSE)
      }
    },priority=100)
    shiny::observeEvent(list(reload(),if(is.function(refresh_trigger))refresh_trigger()else 0L),{
      if(isTRUE(is_module_active())&&!is.null(identity())&&!isTRUE(saving()))fetch(TRUE)
    },ignoreInit=TRUE)
    # The editor loads its four saved responses as a bundle. Follow their
    # publications after a page refresh, retaining local edits on every read.
    refresh_watch <- shiny::reactiveVal(NULL)
    bundle_versions <- function(ctx, interest) {
      state <- fm_worker_account_state(ctx$account_id)
      vapply(lineup_bundle_routes, function(route) {
        args <- list(route=route,query=c(list(championshipId=ctx$championship_id,
          userteamId=ctx$user_team_id),lineup_route_extra(route)))
        scope <- fm_worker_resolve_context('get_worker_http_read',args,ctx)
        descriptor <- fm_worker_descriptor('get_worker_http_read',args,scope)
        fm_worker_demand(descriptor,session$token,interest)
        fm_worker_resource_revision(state,descriptor$resource_key)()
        fm_scalar(fm_worker_get(ctx$account_id,descriptor$resource_key)$manifest$version,'')
      },character(1),USE.NAMES=FALSE)
    }
    after_refresh <- function() {
      who <- identity()
      key <- key_for(who,draft_round())
      ctx <- context()
      interest <- function() !closed && isTRUE(is_module_active()) && identical(loaded_key,key)
      attr(interest,'fm_worker_interest') <- paste(session$token,'lineup-page',sep='|')
      before <- bundle_versions(ctx,interest)
      function() {
        if (shiny::isolate(interest())) refresh_watch(list(key=key,context=ctx,interest=interest,versions=before))
      }
    }
    shiny::observe({
      watch <- refresh_watch()
      if (is.null(watch)) return()
      if (!isTRUE(is_module_active()) || is.null(identity()) ||
          !identical(key_for(identity(),draft_round()),watch$key)) {
        refresh_watch(NULL)
        return()
      }
      versions <- bundle_versions(watch$context,watch$interest)
      if (any(!nzchar(versions)) || identical(versions,watch$versions) || loading() || saving()) return()
      watch$versions <- versions
      refresh_watch(watch)
      fetch(force=TRUE,follow_official=TRUE)
    })
    shiny::observeEvent(input$reload,{
      shiny::req(identity());best_request(NULL)
      if(is.function(clause_transfers_refresh))clause_transfers_refresh()else
        if(!is.function(clause_transfers_source))invalidate_saved_clause_transfers(context())
      reload(shiny::isolate(reload())+1L)
    })
    roster<-shiny::reactive(lineup_roster_frame(source()))
    with_arrivals<-shiny::reactive(isTRUE(input$include_incoming) && !isTRUE(target()$reopened))
    arrivals<-shiny::reactive(lineup_arrival_candidates(transfers(),roster(),
      if(!isTRUE(target()$reopened))draft_round()))
    projected_roster<-shiny::reactive({
      rows<-roster()
      incoming<-arrivals()$rows
      if(is.null(incoming))rows else lineup_arrival_roster(rows,incoming)
    })
    optimization_roster<-shiny::reactive(if(with_arrivals())projected_roster()else roster())
    n_rounds<-shiny::reactive({n<-suppressWarnings(as.integer(input$recent_n));if(length(n)!=1L||is.na(n))3L else max(1L,min(20L,n))})
    catalog_issue<-shiny::reactive({
      state<-if(is.function(round_catalog_state))round_catalog_state()else NULL
      expected<-if(!is.null(state))fm_worker_resolve_context('get_finished_rounds',
        list(championship_id=championship_id()),resource_context(login_token(),championship_id(),user_team_id()))else NULL
      lineup_catalog_problem(round_catalog(),state,expected)
    })
    scoring_catalog<-shiny::reactive({catalog<-round_catalog();if(nzchar(catalog_issue()))data.frame()else catalog})
    wanted<-shiny::reactive(lineup_completed_window(scoring_catalog(),n_rounds()))
    score_roster<-shiny::reactive({
      rows<-projected_roster()
      if(isTRUE(arrivals()$complete))return(rows)
      plan<-preview()
      if(is.null(plan))return(rows)
      value<-plan$stages[[1]]$lineup
      extra<-setdiff(c(value$starters,value$bench),rows$id)
      if(!any(nzchar(extra)))return(rows)
      dplyr::bind_rows(rows,plan$rows[plan$rows$id%in%extra,,drop=FALSE])
    })
    history<-recent_player_points_source(session,login_token,championship_id,user_team_id,score_roster,
      is_active=function()isTRUE(is_module_active())&&!is.null(source())&&length(wanted())>0L,
      refresh_trigger=if(is.function(history_refresh_trigger))history_refresh_trigger else round_history_refresh_trigger(session),
      required_rounds=function()max(6L,n_rounds()),catalog_scope=FALSE,required_window=wanted)
    scores<-shiny::reactive(lineup_average_scores(score_roster(),history$history(),scoring_catalog(),n_rounds(),wanted()))
    displayed<-shiny::reactive({
      plan<-preview()
      if(is.null(plan))draft()else plan$stages[[1]]$lineup
    })
    editor_rows<-score_roster
    dirty<-shiny::reactive(!is.null(displayed())&&!is.null(source())&&!isTRUE(preview()$confirmed)&&
      !identical(lineup_identity(displayed()),lineup_identity(source()$official)))
    edit<-function(value){
      editor_touched<<-TRUE
      best_request(NULL);best_note('')
      plan<-preview();previous<-displayed();owned<-roster()
      if(!is.null(plan)&&identical(value,previous))return(invisible(NULL))
      ids<-c(value$starters,value$bench)
      # A stale squad slot stays visible for replacement. Only an actual
      # incoming selection needs verified arrivals and scheduled staging.
      signing_ids<-setdiff(ids[nzchar(ids)],owned$id)
      if(length(signing_ids)){
        stale<-setdiff(c(previous$starters,previous$bench),c(editor_rows()$id,plan$rows$id))
        signing_ids<-setdiff(signing_ids,stale)
      }
      if(length(signing_ids)){
        incoming<-arrivals()
        if(!isTRUE(incoming$complete))stop('Verified arrival times are needed to edit this incoming lineup.')
        rows<-lineup_arrival_roster(owned,incoming$rows)
        if(any(!signing_ids%in%rows$id))stop('A selected signing is no longer eligible before kickoff.')
        stages<-lineup_schedule_stages(value,incoming$rows)
        preview(list(id=fm_clause_id(),stages=stages,arrivals=incoming$rows,rows=rows,round=draft_round(),
          baseline=source()$official,manual=TRUE,request=list(include=isTRUE(input$include_doubtful)),
          departure=current_departures()$excluded_ids))
        notice('Unsaved lineup changes.')
      }else{
        preview(NULL);draft(value)
      }
    }
    starter_fit<-shiny::reactive({
      shiny::req(displayed(),source())
      plan<-preview()
      lineup_starter_fit(displayed(),if(is.null(plan))roster()else plan$rows,source()$rules$multiposition)
    })
    reopened_editor<-function()isTRUE(target()$reopened)||isTRUE(source()$source$reopened)
    output$expected_points<-shiny::renderUI({
      shiny::req(is_module_active(),displayed(),source())
      ids<-displayed()$starters
      occupied<-nzchar(ids)
      score<-scores()
      values<-score$average[match(ids[occupied],score$id)]
      fit<-starter_fit()[occupied]
      values[fit%in%FALSE]<-0
      missing<-sum(!is.finite(values))
      if(missing||anyNA(fit))return(shiny::tagList(if(missing)fm_count_msg("lineup.xi_missing",missing),
        if(anyNA(fit))shiny::tagList(if(missing)" · ",fm_msg("lineup.xi_position_unknown"))))
      empty<-sum(!occupied)
      shiny::tagList(fm_msg("lineup.xi_points",points=fm_number_arg(round(sum(values)-5*empty,2))),
        if(empty)shiny::tagList(" ",fm_count_msg("lineup.xi_empty",empty)))
    })
    shiny::observeEvent(input$clear,{shiny::req(draft(),!saving());edit(lineup_clear(displayed()));notice('Lineup cleared. Select players or use Optimize to start over.')})
    shiny::observeEvent(input$reset,{shiny::req(source(),!saving());edit(source()$official);shiny::updateSelectInput(session,'formation',selected=source()$official$strategy);notice('Changes undone. Restored the latest lineup loaded from or successfully saved to LigaRadar.')})
    shiny::observeEvent(input$formation,{
      shiny::req(source(),draft(),!saving());strategy<-input$formation
      if(!strategy%in%unlist(source()$rules$allowed)){shiny::updateSelectInput(session,'formation',selected=displayed()$strategy);notice('This formation is locked or unavailable.',error=TRUE);return()}
      if(!identical(strategy,displayed()$strategy))tryCatch(
        edit(lineup_reform(displayed(),strategy,editor_rows(),source()$rules$multiposition)),
        error=function(e)notice(conditionMessage(e),error=TRUE))
    },ignoreInit=TRUE)
    review_lineup_message<-function(){
      if(is.null(target()))'Draft ready for review.'
      else 'Review your selections, then Save to LigaRadar.'
    }
    shiny::observeEvent(input$best,{
      if(saving()){notice('Wait for the lineup save to finish before calculating Best XI.');return()}
      shiny::req(identity(),is_module_active())
      editor_touched<<-TRUE
      best_sequence<<-best_sequence+1L
      best_request(list(generation=generation,key=loaded_key,sequence=best_sequence,n=n_rounds(),include=isTRUE(input$include_doubtful),coverage=isTRUE(input$require_bench_coverage),incoming=with_arrivals()));best_note('')
      notice('Preparing Best XI + bench…')
    })
    shiny::observe({
      busy<-!is.null(best_request())
      shiny::updateActionButton(session,'best',label=fm_msg(if(busy)'lineup.calculating' else 'ui.optimize'),
        icon=shiny::icon(if(busy)'spinner'else'wand-magic-sparkles',class=if(busy)'fa-spin'))
    })
    # One click waits for complete history, then calculates once. Changing the
    # settings cancels a pending request and never replaces the displayed XI.
    shiny::observe({
      request<-best_request();if(is.null(request))return()
      if(!current(request$generation,request$key)||saving()||!isTRUE(is_module_active()))return()
      n<-n_rounds();include<-isTRUE(input$include_doubtful);coverage<-isTRUE(input$require_bench_coverage)
      if(!identical(request$n,n)||!identical(request$include,include)||!identical(request$coverage,coverage)||!identical(request$incoming,with_arrivals())){
        best_request(NULL);notice('Best XI calculation cancelled because the settings changed. Press Optimize to calculate again.');return()
      }
      data<-source()
      if(is.null(data)){notice('Best XI is waiting for the current squad and lineup to load.');return()}
      if(coverage&&!isTRUE(data$rules$bench_enabled)){
        best_request(NULL);notice('Full outfield bench coverage is unavailable because substitutes are disabled in this league. Uncheck the coverage option to optimize. Your draft is retained.',error=TRUE);return()
      }
      issue<-catalog_issue()
      if(nzchar(issue)){notice(paste('Best XI is waiting for the completed-round schedule.',issue),error=TRUE);return()}
      if(is.null(draft_round())){
        best_request(NULL)
        notice('A published kickoff is needed to optimize this lineup. Your draft is retained.',error=TRUE)
        return()
      }
      departure<-departures()
      if(!isTRUE(departure$complete)){
        notice(paste('Best XI is waiting for verified clause departure details.',departure$error %||% ''),error=!is.null(departure$error));return()
      }
      incoming<-if(request$incoming)arrivals()else NULL
      if(request$incoming&&!isTRUE(incoming$complete)){
        notice('Best XI is waiting for verified arrival details.',error=identical(transfers()$status,'partial'));return()
      }
      score<-scores();rows<-optimization_roster()
      if(!length(attr(score,'rounds'))){best_request(NULL);notice('No completed rounds are available for this calculation.');return()}
      eligible<-!rows$id%in%departure$excluded_ids&lineup_status_eligible(rows,include)
      missing<-sum(eligible&!is.finite(score$average[match(rows$id,score$id)]))
      if(missing){
        status<-history$status()
        active<-(status$pending %||% 0L)+(status$remaining %||% 0L)>0L
        notice(paste0('Best XI is waiting for complete scores for ',missing,' eligible player',if(missing!=1L)'s'else'',
          ' over rounds ',paste(attr(score,'rounds'),collapse=', '),'. ',
          if(active)'Loading missing history…'else if((status$failed %||% 0L)>0L)
            'Some history reads failed; refresh the data to retry.'else 'Missing history has not been confirmed yet.'),error=(status$failed %||% 0L)>0L)
        return()
      }
      if(identical(best_scheduled,request))return()
      best_scheduled<<-request;notice('Calculating Best XI + bench…')
      # Flush the busy state before doing the synchronous optimizer work.
      session$onFlushed(function(){later::later(function(){shiny::isolate({
        if(identical(best_scheduled,request))best_scheduled<<-NULL
        if(!current(request$generation,request$key)||!identical(best_request(),request)||saving()||
          !isTRUE(is_module_active())||!identical(n_rounds(),n)||!identical(isTRUE(input$include_doubtful),include)||
          !identical(isTRUE(input$require_bench_coverage),coverage)||!identical(request$incoming,with_arrivals()))return()
        latest_arrivals<-if(request$incoming)arrivals()else NULL
        if(request$incoming&&(!isTRUE(latest_arrivals$complete)||
            !identical(lineup_arrival_identity(incoming$rows),lineup_arrival_identity(latest_arrivals$rows)))){
          best_request(NULL);notice('Arrival details changed. Optimize again to review the new times.');return()
        }
        latest_departure<-current_departures()
        if(!isTRUE(latest_departure$complete)||!identical(latest_departure$excluded_ids,departure$excluded_ids)){
          best_request(NULL);notice('Departure eligibility changed before calculation. Press Optimize to calculate again.');return()
        }
        best_request(NULL)
        tryCatch({
          if(request$incoming&&nrow(incoming$rows)){
            stages<-lineup_schedule_preview(roster(),incoming$rows,score,data$rules,displayed(),departure$excluded_ids,include,coverage)
            if(is.null(stages)){
              notice(if(coverage)
                'No round-start lineup can provide separate defender, midfielder and forward cover. Your previous lineup preview is retained.'
                else 'No eligible round-start lineup could be formed. Your previous lineup preview is retained.',error=TRUE);return()
            }
            if(is.null(stages[[1]]$due_at)){
              value<-stages[[1]]$lineup
              preview(NULL);draft(value);best_note('');best_basis(list(n=n,include=include,coverage=coverage,rounds=attr(score,'rounds'),
                excluded_ids=departure$excluded_ids,lineup=lineup_identity(value)))
              shiny::updateSelectInput(session,'formation',selected=value$strategy)
              notice(review_lineup_message());return()
            }
            best_note('');best_basis(NULL)
            preview(list(id=fm_clause_id(),stages=stages,arrivals=incoming$rows,rows=rows,round=draft_round(),
              baseline=data$official,request=request,departure=departure$excluded_ids,rounds=attr(score,'rounds')))
            notice(review_lineup_message())
            return()
          }
          result<-lineup_optimize(rows,score,unlist(data$rules$allowed),displayed(),include,
            data$rules$bench_enabled,data$rules$multiposition,excluded_ids=departure$excluded_ids,require_bench_coverage=coverage)
          if(is.null(result)){notice(if(coverage)
            'No eligible XI can leave separate defender, midfielder and forward cover on the bench with the allowed formations. Review player availability or uncheck the coverage option. Your draft is retained.'else
            'No eligible XI can be formed from the current squad and allowed formations. Your draft is retained.',error=TRUE);return()}
          value<-result$draft;if(!data$rules$captain_enabled)value$captain<-''
          preview(NULL);draft(value);shiny::updateSelectInput(session,'formation',selected=value$strategy)
          best_basis(list(n=n,include=include,coverage=coverage,rounds=result$rounds,excluded_ids=departure$excluded_ids,lineup=lineup_identity(value)))
          best_note(paste0('Best XI + bench',
            ' · starters ',format(round(result$total,2),trim=TRUE),' average points · rounds ',paste(result$rounds,collapse=', '),
            ' · bench coverage ',if(length(result$coverage))paste(result$coverage,collapse=' / ')else'none'))
          notice(review_lineup_message())
        },error=function(error)notice(paste('Best XI calculation failed. Your draft is retained.',conditionMessage(error)),error=TRUE))
      })},delay=0)},once=TRUE)
    })
    crest_url<-function(row){
      logo<-fm_scalar(row$logo,'');image<-get_team_image_name(row$club,logo=logo)
      if(grepl('^https://',logo,ignore.case=TRUE))logo else
        if(nzchar(image)&&grepl('^[A-Za-z0-9_.-]+$',image))paste0(TEAM_LOGO_URL,image,'.png')else''
    }
    picker_click<-function(id,pick)paste0('Shiny.setInputValue(',
      jsonlite::toJSON(session$ns('player_choice'),auto_unbox=TRUE),',',
      jsonlite::toJSON(list(id=id,picker=pick$sequence),auto_unbox=TRUE),",{priority:'event'});")
    open_picker<-function(bench,index){
      shiny::req(source(),displayed(),!saving())
      editor_touched<<-TRUE
      picker_sequence<<-picker_sequence+1L;picker_notice('')
      pick<-list(bench=bench,index=index,generation=generation,key=loaded_key,
        strategy=displayed()$strategy,plan_id=preview()$id,sequence=picker_sequence)
      selected(pick);old<-if(bench)displayed()$bench[index]else displayed()$starters[index]
      dialog<-shiny::modalDialog(title=if(bench)paste('Substitute',index)else paste('Select',lineup_slot_roles(displayed()$strategy)[index]),
        shiny::uiOutput(session$ns('picker_error')),shiny::uiOutput(session$ns('picker_players')),
        footer=shiny::tagList(
          if(nzchar(old))shiny::tags$button(type='button',class='btn btn-warning fm-lineup-remove',
            onclick=picker_click('',pick),fm_msg("ui.remove_player")),shiny::modalButton(fm_msg("ui.cancel"))),
        easyClose=TRUE,fade=FALSE)
      shiny::showModal(dialog)
    }
    output$picker_error<-shiny::renderUI({
      if(nzchar(picker_notice()))fm_info(picker_notice(),error=TRUE,inline=TRUE)
    })
    output$picker_players<-shiny::renderUI({
      pick<-selected();shiny::req(pick,source(),displayed())
      shiny::req(current(pick$generation,pick$key),identical(pick$plan_id,preview()$id),identical(pick$strategy,displayed()$strategy))
      rows<-editor_rows();positions<-lineup_positions(rows,!pick$bench&&source()$rules$multiposition);leaving<-departures()$excluded_ids
      if(!pick$bench&&reopened_editor()){
        role<-lineup_slot_roles(displayed()$strategy)[pick$index]
        eligible<-vapply(positions,function(p)isTRUE(lineup_position_fit(role,p)),logical(1))
        rows<-rows[eligible,,drop=FALSE];positions<-positions[eligible]
      }
      score<-scores();averages<-score$average[match(rows$id,score$id)]
      value<-displayed();old<-if(pick$bench)value$bench[pick$index]else value$starters[pick$index]
      membership_order<-ifelse(rows$id%in%value$bench,1L,ifelse(rows$id%in%value$starters,3L,2L))
      order_rows<-order(membership_order,-averages,rows$name,rows$id,na.last=TRUE)
      rows<-rows[order_rows,,drop=FALSE];averages<-averages[order_rows];positions<-positions[order_rows]
      number<-function(value)if(length(value)==1L&&is.finite(value))format(round(value,2),trim=TRUE)else'—'
      marker<-function(icon,label)shiny::span(class='fm-lineup-choice-membership',
        title=label,role='img',`aria-label`=label,shiny::icon(icon))
      shiny::tagList(
        fm_info(fm_msg('lineup.picker_rounds', used = length(attr(score,'rounds')), requested = n_rounds())),
        shiny::div(class='fm-lineup-note fm-lineup-picker-membership-note',
          marker('circle-check','Starting XI'),fm_msg('lineup.xi_short'),' · ',marker('chair','Bench'),fm_msg('lineup.subs_short'),' · ',
          marker('crosshairs','Current slot'),fm_msg("ui.current_including_unsaved_changes")),
        shiny::div(class='fm-lineup-picker-heading',`aria-hidden`='true',shiny::span(),shiny::span(fm_msg("ui.player")),shiny::span(fm_msg("ui.total_pts")),shiny::span(fm_msg('lineup.avg_rounds', rounds = n_rounds()))),
        shiny::div(class='fm-lineup-picker-list',role='group',`aria-label`=fm_message_text("lineup.squad_players"),`data-fm-aria-label`="lineup.squad_players",
          if(!nrow(rows))shiny::div(class='fm-lineup-note',
            fm_msg(if(reopened_editor())"ui.no_squad_players_can_play_in_this_position"else"lineup.no_squad_players")),
          lapply(seq_len(nrow(rows)),function(i){
            row<-rows[i,,drop=FALSE];url<-crest_url(row)
            starter_slot<-match(row$id,value$starters);bench_slot<-match(row$id,value$bench)
            membership<-if(!is.na(starter_slot))'starter'else if(!is.na(bench_slot))'bench'else'none'
            membership_label<-if(membership=='starter')'Starting XI'else if(membership=='bench')paste('Bench',bench_slot)else'Not selected'
            shiny::tags$button(type='button',class='fm-lineup-choice',`data-player-id`=row$id,
              `data-lineup-membership`=membership,
              `data-position`=paste(positions[[i]],collapse='/'),`aria-pressed`=if(identical(row$id,old))'true'else'false',
              title=if(row$id%in%leaving)paste(row$name,'leaves by the next round start')else row$name,
              disabled=if(saving()||row$id%in%leaving)'disabled',onclick=picker_click(as.character(row$id),pick),
              if(nzchar(url))shiny::tags$img(class='fm-lineup-choice-crest',src=url,alt=row$club,width=24,height=24,
                loading='lazy',decoding='async',onerror="this.style.visibility='hidden'")else shiny::span(),
              shiny::span(class='fm-lineup-choice-name',
                shiny::span(class='fm-lineup-choice-label',lineup_player_label(row$name),
                  lineup_status_icon(row),
                  if(membership!='none')marker(if(identical(row$id,old))'crosshairs'else if(membership=='starter')'circle-check'else'chair',
                    paste0(if(identical(row$id,old))'Current slot · 'else'',membership_label))),
                shiny::tags$small(paste0(paste(positions[[i]],collapse='/'),
                  if(row$id%in%leaving)' · leaves by round start'else''))),
              shiny::span(class='fm-lineup-choice-total',`aria-label`='Total points', `data-fm-aria-label` = "ui.total_points",number(row$points)),
              shiny::span(class='fm-lineup-choice-average',`aria-label`=paste('Average points over',n_rounds(),'completed rounds'),number(averages[i])))
          })))
    })
    slot_event<-function(bench,index)list(bench=bench,index=index,generation=generation,strategy=displayed()$strategy)
    shiny::observeEvent(input$slot_click,{
      shiny::req(source(),displayed(),!saving(),is_module_active())
      click<-input$slot_click
      shiny::req(is.list(click),is.logical(click$bench),length(click$bench)==1L,!is.na(click$bench),
        is.numeric(click$index),length(click$index)==1L,is.finite(click$index),
        click$index%in%seq_len(if(click$bench)4L else 11L),
        current(click$generation,loaded_key),identical(click$strategy,displayed()$strategy))
      if(click$bench&&!isTRUE(source()$rules$bench_enabled))return()
      open_picker(click$bench,as.integer(click$index))
    })
    shiny::observeEvent(input$player_choice,{
      shiny::req(selected(),displayed(),source(),!saving(),is_module_active())
      pick<-selected();choice<-input$player_choice
      shiny::req(is.list(choice),identical(choice$picker,pick$sequence),current(pick$generation,pick$key),identical(pick$plan_id,preview()$id),identical(pick$strategy,displayed()$strategy))
      tryCatch({
        if(choice$id%in%current_departures()$excluded_ids)stop('This player leaves by the next round start and cannot be selected.')
        edit(lineup_assign(displayed(),editor_rows(),source()$rules,pick$bench,pick$index,choice$id,
          require_matching_roles=reopened_editor()));shiny::removeModal();selected(NULL)},
        error=function(error)picker_notice(conditionMessage(error)))
    })
    shiny::observeEvent(input$captain,{shiny::req(displayed(),source(),!saving());captain<-input$captain
      if(captain%in%displayed()$starters&&!identical(captain,displayed()$captain)){value<-displayed();value$captain<-captain;tryCatch(edit(value),error=function(e)notice(conditionMessage(e),error=TRUE))}
    },ignoreInit=TRUE)
    output$formation_control<-shiny::renderUI({
      allowed<-if(is.null(source()))character()else unlist(source()$rules$allowed)
      strategy<-if(is.null(displayed()))'4-4-2'else displayed()$strategy
      shiny::div(class='form-group shiny-input-container',shiny::tags$label(`for`=session$ns('formation'),fm_msg("ui.formation")),
        shiny::tags$select(id=session$ns('formation'),class='form-control',lapply(lineup_formations(),function(value)
          shiny::tags$option(value=value,selected=if(identical(value,strategy))'selected',
            disabled=if(!value%in%allowed)'disabled',
            `data-fm-msg`=if(!value%in%allowed)"lineup.locked_formation_option",
            `data-fm-args`=if(!value%in%allowed)as.character(jsonlite::toJSON(list(formation=value),auto_unbox=TRUE)),
            if(value%in%allowed)value else fm_message_text("lineup.locked_formation_option",list(formation=value))))))
    })
    output$heading<-shiny::renderUI({
      shiny::req(is_module_active());next_round<-target()
      shiny::div(class='fm-lineup-note',if(is.null(next_round)){
        planned<-draft_round()
        if(is.null(planned))fm_info(fm_msg("ui.next_round_schedule_unavailable_saving_is_disabled"),error=TRUE,pending=loading())
        else fm_msg("lineup.draft_kickoff",round=planned$number,time=fm_format_datetime(planned$starts_at))
      }else
        fm_msg(if(isTRUE(next_round$reopened))"lineup.reopened_round_deadline"else"lineup.next_round_deadline",
          round=next_round$number,time=fm_format_datetime(next_round$starts_at)),
        if(isTRUE(next_round$reopened) && isTRUE(lineup_laliga_j23(identity()$competition,next_round)))
          shiny::p(fm_msg("ui.where_changes_are_allowed_the_xi_reopens_at"),
            fm_msg("ui.a_newly_selected_player_whose_club_has_already")),
        if(dirty())shiny::strong(fm_msg("ui.unsaved_changes")))
    })
    history_choices<-resource_display_source(session,function(){
      shiny::req(is_module_active())
      rounds<-round_catalog();latest<-calendar_targets()$fixtures$latest
      if(is.null(latest))return(character())
      finished<-rounds$is_finished %||% rep(FALSE,nrow(rounds))
      played<-which((finished %in% TRUE | fm_time(rounds$begin_process)<=Sys.time()) &
        rounds$round_id!=latest$id & is.finite(rounds$round_number))
      if(!length(played))return(character())
      played<-played[order(rounds$round_number[played],decreasing=TRUE)]
      stats::setNames(rounds$round_id[played],paste('Round',rounds$round_number[played]))
    })
    output$fixture_history_control<-shiny::renderUI({
      choices<-history_choices()
      if(length(choices))shiny::selectInput(session$ns('results_round'),fm_msg("ui.match_results"),
        c('Latest started round'='',choices),selectize=FALSE)
    })
    fixture_views<-shiny::reactive({
      shiny::req(page_active(),identity())
      rounds<-round_catalog()
      refs<-if(browse_history && !identical(round_view(), "upcoming")) {
        round <- browse_rounds()[[browse_selection()]]
        if (is.null(round)) return(list())
        list(selected = round)
      } else if(live_active()){
        round<-current_group()
        if(is.null(round))return(list())
        list(current=round)
      }else calendar_targets()$fixtures
      selected<-input$results_round
      if(identical(round_view(), 'upcoming') && length(selected)==1L && selected %in% history_choices()){
        ref<-match(selected,rounds$round_id)
        refs$latest<-list(id=selected,number=rounds$round_number[ref],historical=TRUE)
      }
      scope<-fixture_scope()
      clubs<-fixture_clubs_read(login=login_token(),championship_id=championship_id())
      lapply(refs,function(ref){
        view<-lineup_fixture_view(rounds,ref,scope,clubs_state=clubs)
        if(!is.null(ref$match_ids))view$rows<-view$rows[view$rows$match_id %in% ref$match_ids,,drop=FALSE]
        list(ref=ref,view=view)
      })
    })
    output$fixtures<-shiny::renderUI({
      views<-fixture_views()
      club<-function(name,logo,away=FALSE){
        url<-lineup_fixture_crest_url(logo)
        shiny::span(class=paste('fm-lineup-fixture-team',if(away)'fm-lineup-fixture-away'),
          `aria-label`=paste(if(away)'Away:'else'Home:',name),
          if(nzchar(url))shiny::tags$img(class='fm-lineup-fixture-crest',src=url,alt='',`aria-hidden`='true',
            width=24,height=24,loading='lazy',decoding='async',onerror="this.style.display='none'"),
          shiny::span(class='fm-lineup-fixture-team-name',name))
      }
      section<-function(entry,label){
        ref<-entry$ref;view<-entry$view
        split <- !live_active() && !is.null(ref$group) && nrow(view$rows)>0L
        shiny::tags$section(class='fm-lineup-fixtures',`aria-label`=label,
          `data-fm-aria-label`=if(identical(label,'Round matches'))'standings.round_matches',
          shiny::h3(if (identical(label, 'Round matches')) fm_msg('standings.round_matches_title', round = ref$number) else
            if(is.null(ref))fm_known_message(label) else paste0(label,' · Round ',ref$number)),
          if(split)shiny::p(class='fm-lineup-fixtures-note',
            paste0('Fixture group ',ref$group,' of ',ref$groups,'. '),
            if(ref$group==1L)paste0('Select a full XI for the round, including players whose clubs play later. ',
              'Leagues that lock postponed lineups keep that XI for the remaining fixtures. '),
            if(length(ref$later_start))paste('Next group currently listed for',fm_format_datetime(ref$later_start,date_only=TRUE)),
            if(ref$group>1L)'Lineup changes depend on Futmondo reopening the round for your league.'),
          shiny::p(class='fm-lineup-fixtures-note',fm_msg('lineup.timezone', zone = fm_display_timezone())),
          if(nzchar(view$message))shiny::p(class='fm-lineup-fixtures-note',role='status',fm_known_message(view$message)),
          if(nrow(view$rows))shiny::tags$ul(class='fm-lineup-fixtures-list',lapply(seq_len(nrow(view$rows)),function(i){
            row<-view$rows[i,,drop=FALSE]
            home<-if(nzchar(row$home_name))row$home_name else 'Home team unconfirmed'
            away<-if(nzchar(row$away_name))row$away_name else 'Away team unconfirmed'
            last<-checked_scores()[[row$match_id]]
            score<-lineup_fixture_result(row,view$observed_at,if(identical(last$scope,identity()))last$detail)
            event<-jsonlite::toJSON(list(id=row$match_id,round=row$round_id),auto_unbox=TRUE)
            click<-paste0('Shiny.setInputValue(',jsonlite::toJSON(session$ns('match_open'),auto_unbox=TRUE),
              ',',event,',{priority:"event"})')
            shiny::tags$li(class='fm-lineup-fixture',`data-match-id`=row$match_id,
              shiny::tags$button(type='button',class='fm-lineup-match-open',`aria-haspopup`='dialog',onclick=click,
                shiny::tags$time(class='fm-lineup-fixture-time',datetime=if(nzchar(row$kickoff))row$kickoff,
                  fm_format_datetime(row$kickoff,missing='Kickoff to be confirmed')),
                shiny::span(class='fm-lineup-fixture-teams',club(home,row$home_logo),
                  if(is.null(score))shiny::span(class='fm-lineup-fixture-vs',
                    if(identical(row$status,'F'))'Score pending' else 'vs') else
                    shiny::span(class='fm-lineup-fixture-score',shiny::strong(score$score),
                      shiny::tags$small(score$label)),club(away,row$away_logo,away=TRUE))))
          })),
          if(isTRUE(view$crest_stale))shiny::p(class='fm-lineup-fixtures-note',
            paste0('Club crests updated ',fm_format_datetime(view$crest_observed_at),' · Awaiting sync update')),
          if(!is.null(view$observed_at))shiny::p(class='fm-lineup-fixtures-note',
            paste0('Schedule updated ',fm_format_datetime(view$observed_at),if(view$stale)' · Awaiting sync update'else '')))
      }
      if(!length(views))return(NULL)
      if(!is.null(views$selected))return(section(views$selected,'Round matches'))
      if(!is.null(views$current))return(section(views$current,'Current-round matches'))
      shiny::tagList(section(views$next_round,'Next-round matches'),
        if(!is.null(views$upcoming_split))section(views$upcoming_split,
          if(isTRUE(views$upcoming_split$ref$partial))'Upcoming advanced fixtures'else 'Upcoming split round'),
        if(!is.null(views$latest))section(views$latest,if(isTRUE(views$latest$ref$historical))'Past results' else 'Latest started round'))
    })
    visible_matches<-shiny::reactive({
      views<-fixture_views()
      if(!length(views))return(league_fixture_empty())
      dplyr::bind_rows(lapply(views,function(entry){
        rows<-entry$view$rows
        if(nrow(rows)){
          rows$round_number<-entry$ref$number
          rows$observed_at<-entry$view$observed_at
          rows$historical<-isTRUE(entry$ref$historical)
        }
        rows
      }))
    })
    shiny::observeEvent(input$match_open,{
      click<-input$match_open
      shiny::req(is.list(click),is.character(click$id),length(click$id)==1L,
        is.character(click$round),length(click$round)==1L,!is.na(click$id),!is.na(click$round))
      matches<-visible_matches()
      row<-matches[matches$match_id==click$id&matches$round_id==click$round,,drop=FALSE]
      shiny::req(nrow(row)==1L)
      if(identical(match_pick()$row$match_id,row$match_id)&&match_busy())return()
      match_sequence<<-match_sequence+1L;checked_match(NULL);match_busy(FALSE);match_message('')
      match_pick(list(row=row,identity=identity(),current=live_active(),sequence=match_sequence))
      title_id<-session$ns('match_title')
      dialog<-shiny::modalDialog(title=shiny::span(id=title_id,paste('Round',row$round_number,'· Match details')),
        shiny::uiOutput(session$ns('match_header')),shiny::uiOutput(session$ns('match_mode_control')),
        shiny::uiOutput(session$ns('match_players')),
        footer=shiny::div(class='fm-match-footer',shiny::uiOutput(session$ns('match_update_control')),
          shiny::actionButton(session$ns('match_close'),fm_msg("ui.close"))),size='l')
      shiny::showModal(htmltools::tagAppendAttributes(dialog,role='dialog',`aria-modal`='true',`aria-labelledby`=title_id))
    })
    close_match<-function(){
      match_sequence<<-match_sequence+1L
      match_pick(NULL);checked_match(NULL);match_busy(FALSE);match_message('')
      shiny::removeModal()
    }
    shiny::observeEvent(input$match_close,if(!is.null(match_pick()))close_match())
    current_group_has_match<-function(row){
      group<-current_group()
      if (browse_history) return(identical(browse_selection(), row$round_id))
      identical(group$id,row$round_id) && row$match_id %in% group$match_ids
    }
    shiny::observe({
      pick<-match_pick()
      if(!is.null(pick)&&(!isTRUE(page_active())||!identical(pick$identity,identity())||
        !identical(pick$current,live_active())||(pick$current&&!current_group_has_match(pick$row))||
        (browse_history && !identical(round_view(), "upcoming") && !identical(browse_selection(), pick$row$round_id))))close_match()
    })
    match_detail<-shiny::reactive({
      pick<-match_pick()
      shiny::req(pick,identical(pick$identity,identity()))
      if(!match_started())return(list(detail=NULL,waiting=FALSE,upcoming=TRUE))
      state<-match_read(login=login_token(),championship_id=championship_id())
      detail<-state$data$matches[[pick$row$match_id]]
      if(!lineup_match_same_fixture(detail,pick$row))detail<-NULL
      detail<-lineup_match_newer(detail,checked_match())
      list(detail=detail,waiting=identical(state$status,'loading'),upcoming=FALSE,
        stale=!is.null(state$error)||isTRUE(detail$refresh_incomplete))
    })
    check_selected_match<-function(force=FALSE){
      pick<-match_pick()
      if(is.null(pick)||!match_started()||match_busy()||!isTRUE(page_active()))return()
      row<-pick$row;ctx<-context();auth<-login_token()
      sequence<-pick$sequence
      current_check<-function()!closed && shiny::isolate(
        identical(match_pick()$sequence,sequence)&&identical(identity(),pick$identity)&&isTRUE(page_active())&&
        identical(live_active(),pick$current)&&(!pick$current||current_group_has_match(row)))
      show<-function(detail){
        if(!current_check()||identical(shiny::isolate(checked_match()),detail))return()
        checked_match(detail)
        scores<-shiny::isolate(checked_scores());scores[[row$match_id]]<-NULL
        scores[[row$match_id]]<-list(scope=pick$identity,detail=detail[c('score','status','minute',
          'observed_at','round_id','home_id','away_id','kickoff')])
        checked_scores(tail(scores,32L))
      }
      prior<-match_detail()$detail
      match_busy(TRUE);match_message('')
      request<-tryCatch({
        if(isTRUE(attr(prior,'save_failed'))){
          attr(prior,'save_failed')<-NULL
          promises::then(lineup_match_store(ctx,row,owner,prior),function(ok)prior,function(error){
            attr(prior,'save_failed')<-TRUE;prior
          })
        }else lineup_match_check(auth,ctx,row,owner,prior,force,current_check,show)
      },error=function(e)promises::promise_reject(e))
      promises::then(request,function(detail){
        if(current_check()){
          if(!is.null(detail))show(detail)
          match_busy(FALSE)
          if(isTRUE(attr(detail,'save_failed')))match_message('The update is visible here. Saving it failed.')
        }
        NULL
      },function(error){
        if(current_check()){
          match_busy(FALSE)
          match_message('Could not update this match from Futmondo. Try again.')
        }
        NULL
      })
    }
    shiny::observeEvent(list(match_pick(),match_started()),check_selected_match(),ignoreNULL=FALSE)
    shiny::observeEvent(input$match_update,{
      if(is.numeric(input$match_update)&&isTRUE(input$match_update==match_pick()$sequence))check_selected_match(TRUE)
    })
    output$match_update_control<-shiny::renderUI({
      pick<-match_pick()
      if(is.null(pick)||!match_started())return(NULL)
      onclick<-paste0('Shiny.setInputValue(',jsonlite::toJSON(session$ns('match_update'),auto_unbox=TRUE),
        ',',pick$sequence,',{priority:"event"})')
      shiny::tags$button(type='button',class='btn btn-default',disabled=if(match_busy())'disabled',
        onclick=onclick,if(match_busy())'Checking…' else if(isTRUE(attr(checked_match(),'save_failed')))'Retry save' else 'Update now')
    })
    match_row<-shiny::reactive({
      pick<-match_pick();shiny::req(pick)
      rows<-visible_matches()
      current<-rows[rows$match_id==pick$row$match_id & rows$round_id==pick$row$round_id,,drop=FALSE]
      if(nrow(current)==1L)current else pick$row
    })
    output$match_header<-shiny::renderUI({
      row<-match_row()
      value<-match_detail();detail<-value$detail
      score<-lineup_fixture_result(row,row$observed_at,detail)
      team<-function(name,logo){
        url<-lineup_fixture_crest_url(logo)
        shiny::div(class='fm-match-board-team',
          if(nzchar(url))shiny::tags$img(src=url,width=36,height=36,alt='',onerror="this.style.display='none'"),
          shiny::span(name))
      }
      phase<-if(is.null(score))lineup_match_status(detail,row) else if(score$final)'Finished' else if(tolower(score$label)=='live')'Live' else
        paste('Live ·',score$label)
      feedback<-if(nzchar(match_message()))match_message() else if(match_busy())'Checking Futmondo for player points…' else
        if(!is.null(detail$points_observed_at))paste('Some player points are from',fm_format_datetime(detail$points_observed_at)) else
        if(!value$upcoming && !isTRUE(detail$complete))'Futmondo has not published all player points yet.'
      shiny::tagList(
        shiny::div(class='fm-match-board',team(row$home_name,row$home_logo),
          shiny::div(shiny::strong(class='fm-match-board-score',if(is.null(score))'vs' else score$score),
            shiny::span(class='fm-match-board-status',phase)),team(row$away_name,row$away_logo)),
        shiny::div(class='fm-match-meta',shiny::span(paste('Kickoff',fm_format_datetime(row$kickoff,missing='unconfirmed'))),
          if(!is.null(score))shiny::span(paste('Score updated',fm_format_datetime(score$observed_at)))),
        lineup_match_comparison(detail$club_totals, row$home_name, row$away_name),
        if(!value$upcoming)shiny::h4(class='fm-match-points-heading',if (lineup_match_provisional(detail)) fm_msg("match.provisional_points") else fm_msg("ui.player_points")),
        if(length(feedback))shiny::p(class='fm-match-feedback',role='status',feedback))
    })
    match_modes<-shiny::reactive({
      detail<-match_detail()$detail
      players<-c(detail$home,detail$away)
      modes<-sort(unique(as.character(unlist(lapply(players,function(p)p$points$mode),use.names=FALSE))))
      who<-match_pick()$identity
      league<-league_context_metadata(who$championship,who$account,allow_stale=TRUE)
      if(isTRUE(league$complete)&&identical(league$competition_id,who$competition)&&identical(league$season,who$season)&&
         fm_context_known(who$scoring)&&identical(league$scoring_version,who$scoring)){
        defaults<-list(mode=league$payload$point_system,custom=league$payload$custom)
      }else{
        lineup<-source()
        defaults<-if(!fm_context_known(who$scoring)||identical(lineup$scoring_version,who$scoring))lineup$source$match_scoring
      }
      labels<-c(as='AS',marca='Marca',ss='Sofascore',tdj='Tiempo de Juego',stats='Stats',custom='Championship scoring',
        press='Press',presstats='Press + Stats',picas='Picas',goals='Goals',mini='Mini',ff='FF')
      default<-mvp_text(defaults$mode)
      if(length(modes)&&nzchar(default))modes<-unique(c(default,modes))
      choices<-stats::setNames(modes,ifelse(modes%in%names(labels),unname(labels[modes]),modes))
      list(choices=choices,default=if(default%in%modes)default else if('stats'%in%modes)'stats'else modes[1L],
        custom=defaults$custom)
    })
    orders<-c('Lineup order'='lineup','Highest points first'='high','Lowest points first'='low')
    # A browser change belongs to a single opening, even when the same match is reopened.
    match_choice<-function(event,sequence,choices,default){
      if(is.list(event)&&isTRUE(event$sequence==sequence)&&is.character(event$value)&&
         length(event$value)==1L&&event$value%in%choices)event$value else default
    }
    mode_control<-resource_display_source(session,function(){
      pick<-match_pick();shiny::req(pick)
      c(list(sequence=pick$sequence),match_modes()[c('choices','default')])
    })
    output$match_mode_control<-shiny::renderUI({
      spec<-mode_control()
      if(!length(spec$choices))return(NULL)
      select<-function(id,label,choices,default){
        selected<-match_choice(shiny::isolate(input[[id]]),spec$sequence,choices,default)
        shiny::tags$label(label,shiny::tags$select(class='form-control',`data-input`=session$ns(id),
          `data-sequence`=spec$sequence,onchange="Shiny.setInputValue(this.dataset.input,{sequence:Number(this.dataset.sequence),value:this.value},{priority:'event'})",
          lapply(seq_along(choices),function(i)shiny::tags$option(value=choices[[i]],
            selected=if(identical(choices[[i]],selected))'selected',names(choices)[i]))))
      }
      shiny::div(class='fm-match-controls',select('match_mode','Scoring mode',spec$choices,spec$default),
        select('match_order','Player order',orders,'lineup'))
    })
    match_player_view<-resource_display_source(session,function(){
      pick<-match_pick();shiny::req(pick)
      detail<-match_detail()$detail
      if(is.null(detail))return(NULL)
      snapshot<-match_round_lineup()
      answer<-if(identical(snapshot$round_id,pick$row$round_id))snapshot$answer
      ids<-function(players)vapply(round_lineup_records(players),function(p)mvp_text(p$id),character(1))
      list(teams=detail[c('home','away')],provisional=lineup_match_provisional(detail),clubs=match_row()[c('home_name','home_logo','away_name','away_logo')],
        scoring=match_modes(),xi=ids(answer$players),
        bench=ids(answer$bench$players),lineup_known=!is.null(answer))
    })
    output$match_players<-shiny::renderUI({
      pick<-match_pick();shiny::req(pick)
      view<-match_player_view()
      if(is.null(view))return(NULL)
      spec<-view$scoring
      mode<-match_choice(input$match_mode,pick$sequence,spec$choices,spec$default)
      sort_by<-match_choice(input$match_order,pick$sequence,orders,'lineup')
      club_table<-function(label,logo,players){
        crest<-lineup_fixture_crest_url(logo)
        position<-vapply(players,function(p)if(p$participation=='st')p$position else Inf,numeric(1))
        points<-vapply(players,lineup_match_points,numeric(1),mode=mode,custom=spec$custom,provisional=view$provisional)
        component <- mvp_text(spec$custom$stats)
        fallback <- which(identical(mode,"custom") & nzchar(component) & is.na(points))
        if (length(fallback)) {
          points[fallback] <- vapply(players[fallback], lineup_match_points, numeric(1), mode=component)
          fallback <- fallback[is.finite(points[fallback])]
        }
        index<-switch(sort_by,high=order(-points,position),low=order(points,position),order(position))
        shiny::div(shiny::h4(label),
          if(!length(players))shiny::p(fm_msg("ui.no_player_points_published_yet"))else
            shiny::tags$table(class='table table-sm',
              shiny::tags$thead(shiny::tags$tr(shiny::tags$th(scope='col',fm_msg("ui.player")),shiny::tags$th(scope='col',fm_msg("ui.points")))),
              shiny::tags$tbody(lapply(index,function(i){
                player<-players[[i]]
                role<-if(player$id%in%view$xi)'Your XI' else if(player$id%in%view$bench)'Your bench'
                stats<-player$statistics %||% list()
                names(stats)<-unname(lineup_match_stat_labels[names(stats)])
                shiny::tags$tr(class=if(length(role))if(role=='Your XI')'fm-match-own-xi' else 'fm-match-own-bench',
                  shiny::tags$td(shiny::tags$details(class='fm-match-player',`data-statistics`=as.character(jsonlite::toJSON(stats,auto_unbox=TRUE)),
                    shiny::tags$summary(if(nzchar(crest))shiny::tags$img(src=crest,width=18,height=18,alt='',loading='lazy',onerror="this.hidden=true"),
                      shiny::span(player$name),if(player$participation=='bc')shiny::tags$small(fm_msg("ui.sub")),
                      if(length(role))shiny::span(class='fm-match-role',fm_known_message(role)),lineup_match_event_icons(player$statistics)))),
                  shiny::tags$td(if(i %in% fallback) fm_msg("match.component_pending", mode=toupper(component),
                    points=format(round(points[i],1),trim=TRUE)) else if(is.finite(points[i]))format(round(points[i],1),trim=TRUE)else '—'))
              }))))
      }
      shiny::tagList(if(!view$lineup_known)shiny::p(class='fm-match-feedback',fm_msg("ui.your_round_lineup_is_unavailable")),
        shiny::div(class='fm-match-clubs',club_table(view$clubs$home_name,view$clubs$home_logo,view$teams$home),
          club_table(view$clubs$away_name,view$clubs$away_logo,view$teams$away)))
    })
    output$status<-shiny::renderUI({
      shiny::req(is_module_active());status<-history$status();score<-scores()
      basis<-best_basis();departure<-departures();changed<-character()
      if(!is.null(basis)&&!is.null(draft())&&identical(basis$lineup,lineup_identity(draft()))) {
        if(!identical(basis$n,n_rounds()))changed<-c(changed,'last N rounds')
        if(!identical(basis$include,isTRUE(input$include_doubtful)))changed<-c(changed,'doubtful-player setting')
        if(!identical(isTRUE(basis$coverage),isTRUE(input$require_bench_coverage)))changed<-c(changed,'bench coverage setting')
        if(identical(basis$n,n_rounds())&&!nzchar(catalog_issue())&&length(wanted())&&!identical(basis$rounds,wanted()))changed<-c(changed,'completed-round window')
        if(isTRUE(departure$complete)&&!identical(basis$excluded_ids %||% character(),departure$excluded_ids))changed<-c(changed,'player departures')
      }
      shiny::tagList(
        if(nzchar(best_note()))shiny::div(class='fm-lineup-note fm-lineup-best-note',best_note()),
        shiny::div(role='status',`aria-live`='polite',`aria-busy`=if(!is.null(best_request()))'true'else'false',
          if(nzchar(notice()))if(notice_error())fm_info(notice(),error=TRUE,inline=TRUE)else
            shiny::div(class='fm-lineup-note fm-lineup-message',fm_known_message(notice()))),
        if(length(changed))fm_info(error=TRUE,class='fm-lineup-best-warning',
          paste0('Optimization inputs changed: ',paste(changed,collapse=', '),'. Optimize to update this lineup.')),
        if(!isTRUE(departure$complete))fm_info(error=!is.null(departure$error),pending=loading()||identical(departure$status,"loading"),
          fm_msg("lineup.departure_unverified")," ",fm_known_message(departure$error %||% 'Waiting for clause departure details.')),
        if(nzchar(cache_issue()))fm_info(cache_issue(),error=TRUE),
        if(nzchar(catalog_issue()))fm_info(catalog_issue(),error=TRUE)else
          if(nrow(score)&&(any(!is.finite(score$average))||(status$failed %||% 0L)>0L||!is.null(status$save_error)))
            fm_info(pending=((status$pending %||% 0L)+(status$remaining %||% 0L)+(status$saving %||% 0L)>0L)&&(status$failed %||% 0L)==0L&&is.null(status$save_error),error=(status$failed %||% 0L)>0L||!is.null(status$save_error),
          if(any(!is.finite(score$average)))paste(sum(is.finite(score$average)),'of',nrow(score),'players have complete scores for',length(wanted()),'completed rounds.'),
          if((status$pending %||% 0L)+(status$remaining %||% 0L)>0L)' Loading missing history…',
          if((status$failed %||% 0L)>0L)' Some history reads failed; use Refresh to retry.',
          if((status$saving %||% 0L)>0L)' Saving acquired history…',if(!is.null(status$save_error))status$save_error))
    })
    departure_symbol<-function()shiny::span(class='fm-lineup-departure',`aria-hidden`='true','!')
    tile<-function(id,role,index,bench=FALSE,plan=NULL,leaving=FALSE,fit=NA){
      rows<-if(is.null(plan))roster()else plan$rows
      row<-rows[match(id,rows$id),,drop=FALSE];occupied<-nzchar(id)&&id%in%rows$id
      incoming<-occupied&&!is.null(plan)&&id%in%plan$arrivals$player_id&&!id%in%roster()$id
      arrival<-if(incoming)incoming_clause_time(plan$arrivals$joins_at[match(id,plan$arrivals$player_id)])
      average<-scores()$average[match(id,scores()$id)]
      crest<-if(occupied)crest_url(row)else''
      position<-if(!occupied)''else if(bench)fm_scalar(lineup_positions(row,FALSE)[[1]],'')else role
      info<-if(occupied)lineup_pitch_info(row,role,fit,bench,leaving)
      message<-info$message
      label<-if(occupied)fm_message_text(message$key,message$args)
      arguments<-if(occupied)as.character(jsonlite::toJSON(message$args,auto_unbox=TRUE))
      # A direct event works as soon as a refreshed tile enters the DOM; dynamic
      # actionButton counters/bindings may not be ready when the first click lands.
      onclick<-paste0('Shiny.setInputValue(',jsonlite::toJSON(session$ns('slot_click'),auto_unbox=TRUE),',',
        jsonlite::toJSON(slot_event(bench,index),auto_unbox=TRUE),
        ",{priority:'event'});")
      tile_contents<-shiny::tagList(
        if(bench)shiny::span(class='fm-lineup-order',fm_msg("lineup.bench_slot",slot=index)),
        shiny::div(class='fm-lineup-points',if(length(average)&&is.finite(average))format(round(average,2),trim=TRUE)else'—'),
        shiny::div(class='fm-lineup-portrait',if(occupied&&nzchar(row$photo)&&grepl('^[A-Za-z0-9_.-]+$',row$photo))
          shiny::tags$img(src=paste0(PHOTO_URL,'/',row$photo),alt='',loading='lazy',onerror="this.style.display='none'")else shiny::span(class='fm-lineup-silhouette',if(occupied)'●'else'+'),
          if(leaving)departure_symbol()),
        if(leaving)shiny::span(class='sr-only',fm_msg("lineup.leaves_by_kickoff")),
        shiny::div(class='fm-lineup-name',`data-position`=position,
          if(nzchar(crest))shiny::tags$img(class='fm-lineup-crest',src=crest,alt=row$club,title=row$club,
            width=11,height=11,loading='lazy',decoding='async',onerror="this.style.display='none'"),
          shiny::span(class='fm-lineup-label',title=if(occupied)row$name else fm_message_text("lineup.empty_position"),
            `data-fm-title`=if(!occupied)"lineup.empty_position",
            if(occupied)lineup_player_label(row$name)else fm_msg("lineup.empty_position"))),
        if(occupied&&!is.null(plan)&&identical(id,plan$stages[[1]]$lineup$captain))shiny::span(fm_msg("ui.captain")),
        if(incoming)shiny::span(class='fm-lineup-incoming-label',paste('Incoming ·',arrival)))
      classes<-paste('fm-lineup-player',if(!occupied)'fm-lineup-empty',if(incoming)'fm-lineup-incoming')
      shiny::div(class='fm-lineup-slot',
        shiny::tags$button(id=session$ns(paste0(if(bench)'bench_'else'starter_',index)),type='button',onclick=onclick,
          `data-player-id`=if(occupied)id else'',tile_contents,class=classes,disabled=if(saving())'disabled',
          title=if(occupied)label else fm_message_text("lineup.empty_position"),
          `data-fm-title`=if(occupied)message$key else"lineup.empty_position",`data-fm-args`=arguments),
        if(occupied)shiny::tags$button(type='button',class='fm-lineup-player-info',
          `aria-label`=label,`data-fm-aria-label`=message$key,`data-fm-args`=arguments,info$icons))
    }
    output$pitch<-shiny::renderUI({
      shiny::req(is_module_active(),draft(),source())
      plan<-preview();value<-displayed()
      roles<-lineup_slot_roles(value$strategy);fit<-starter_fit()
      leaving<-departures()$excluded_ids
      covered<-lineup_bench_coverage(if(is.null(plan))roster()else plan$rows,value$bench)
      shiny::div(class='fm-round-lineup',
        if(any(c(value$starters,value$bench)%in%leaving))
          shiny::div(class='fm-lineup-departure-legend',departure_symbol(),fm_msg("lineup.leaves_by_kickoff")),
        shiny::div(class='fm-lineup-layout',
        shiny::div(class='fm-lineup-pitch',role='group',`aria-label`=paste('Pitch, formation',value$strategy),
          shiny::div(class='fm-lineup-markings',`aria-hidden`='true',shiny::div(class='fm-lineup-circle'),shiny::div(class='fm-lineup-goal-top'),shiny::div(class='fm-lineup-goal-bottom')),
          lapply(unique(roles),function(role){
            indices<-which(roles==role)
            shiny::div(class=lineup_pitch_row_class(role,length(indices)),`data-position`=role,
              style=paste0('--lineup-count:',length(indices)),lapply(indices,function(i)
                tile(value$starters[i],role,i,plan=plan,leaving=value$starters[i]%in%leaving,fit=fit[i])))
          })),
        if(source()$rules$bench_enabled)shiny::div(class='fm-lineup-bench',shiny::h4(fm_msg("ui.substitutes_best_to_worst")),
          shiny::div(class='fm-lineup-bench-row',lapply(seq_len(4L),function(i)
            tile(value$bench[i],'Substitute',i,bench=TRUE,plan=plan,leaving=value$bench[i]%in%leaving))),
          shiny::div(class='fm-lineup-coverage',lapply(c('DEF','MID','FWD'),function(role){
            shiny::span(class=if(!role%in%covered)'fm-lineup-warning',paste(role,if(role%in%covered)'✓'else'—'))})))))
    })
    output$captain_control<-shiny::renderUI({
      shiny::req(is_module_active(),draft(),source());if(!source()$rules$captain_enabled)return(NULL)
      value<-displayed();rows<-editor_rows()
      ids<-value$starters[nzchar(value$starters)&value$starters%in%rows$id]
      shiny::selectInput(session$ns('captain'),fm_msg("ui.captain"),
        choices=c('Select captain'='',setNames(ids,rows$name[match(ids,rows$id)])),
        selected=if(value$captain%in%ids)value$captain else '')
    })
    output$arrival_status<-shiny::renderUI({
      shiny::req(is_module_active(),source())
      transfers_state<-transfers();rows<-transfers_state$records
      if(!is.data.frame(rows)||!nrow(rows))return(NULL)
      rows<-rows[!rows$player_id%in%roster()$id,,drop=FALSE]
      if(!nrow(rows))return(NULL)
      candidate_ids<-arrivals()$rows$player_id
      plan<-preview();final<-if(!is.null(plan))tail(plan$stages,1)[[1]]$lineup else NULL
      pending_round<-draft_round()
      shiny::div(class='fm-lineup-note',
        shiny::strong(paste('Incoming players ·',nrow(rows))),
        shiny::tags$ul(lapply(seq_len(nrow(rows)),function(i){
          row<-rows[i,,drop=FALSE];id<-row$player_id
          due<-fm_time(row$joins_at);known_due<-length(due)==1L&&!is.na(due)
          label<-if(!known_due||nzchar(fm_scalar(row$timing_error,'')))'Arrival unverified'else
            if(is.null(pending_round))'Kickoff unverified'else
            if(due>=pending_round$starts_at)'Due at or after kickoff'else
            if(!is.null(final)&&id%in%plan$arrivals$player_id){
              selected_row<-plan$rows[plan$rows$id%in%id,,drop=FALSE]
              if(id%in%final$starters)'Starting XI'else if(id%in%final$bench)'Bench'else
                if(!isTRUE(lineup_status_eligible(selected_row,plan$request$include)))'Unavailable for optimization'else 'Outside the optimized lineup'
            }else if(id%in%candidate_ids&&!with_arrivals())'Available for manual selection'else if(id%in%candidate_ids)'Eligible before kickoff'else 'Waiting for verified transfer details'
          shiny::tags$li(paste(row$player_name,'·',if(known_due)paste(incoming_clause_time(due),'·'),label))
        })))
    })
    schedule_active<-function(job) isTRUE(job$state%in%c('queued','preparing','dispatched','uncertain'))
    current_schedule<-shiny::reactive({
      job<-schedule_status()
      round<-target()
      if(is.null(job)||isTRUE(round$reopened)||!lineup_target_matches(round,job$round_id,job$kickoff))return(NULL)
      ctx<-lineup_schedule_scope(context())
      if(all(vapply(names(ctx),function(k)identical(job$context[[k]],ctx[[k]]),logical(1))))job
    })
    schedule_status_code<-function(code){
      labels<-c(kickoff='Round started before the remaining stages could be saved.',
        waiting_for_ownership='Waiting for Futmondo to confirm that all selected players are in your squad.',
        source_unavailable='Waiting for Futmondo to verify lineup eligibility.',
        lineup_changed='The official lineup changed. Remaining stages were cancelled.',
        round_changed='The round schedule changed. Remaining stages were cancelled.',
        context_changed='League or scoring settings changed. Remaining stages were cancelled.',
        lineup_unavailable='The approved lineup is no longer eligible.',
        readback_unverified='The save could not be verified before kickoff.',
        readback_mismatch='Futmondo did not confirm the approved lineup.',
        rejected='Futmondo rejected the lineup save.',
        auth_unavailable='Futmondo access could not be verified.',
        manual_save='Remaining stages were cancelled for a manual save.',
        replaced='Remaining stages were replaced by a new schedule.',
        user_cancelled='Remaining stages were cancelled.')
      if(isTRUE(code%in%names(labels)))unname(labels[code])else NULL
    }
    poll_busy<-FALSE
    shiny::observe({
      if(!lineup_schedule_enabled()||!isTRUE(is_module_active())||is.null(identity()))return()
      schedule_change()
      shiny::invalidateLater(if(schedule_active(shiny::isolate(current_schedule())))5000 else 15000,session)
      if(poll_busy)return()
      ctx<-lineup_schedule_scope(context());g<-generation;key<-loaded_key
      poll_busy<<-TRUE
      promises::then(lineup_schedule_rpc('read',list(p_context=ctx),owner),function(job){
        poll_busy<<-FALSE
        if(current(g,key)){
          previous<-shiny::isolate(schedule_status())
          schedule_status(job);schedule_error(FALSE)
          if(!is.null(shiny::isolate(current_schedule()))&&job$stage_index>(if(identical(previous$id,job$id))previous$stage_index else 0L)&&
              !isTRUE(shiny::isolate(saving())))fetch(follow_official=TRUE)
        }
        NULL
      },function(error){poll_busy<<-FALSE;if(current(g,key))schedule_error(TRUE);NULL})
    })
    refresh_schedule<-function()schedule_change(shiny::isolate(schedule_change())+1L)
    output$schedule_status<-shiny::renderUI({
      shiny::req(is_module_active(),lineup_schedule_enabled())
      if(schedule_error())return(fm_info(fm_msg("ui.scheduled_lineup_status_could_not_be_loaded"),error=TRUE))
      job<-current_schedule()
      if(is.null(job))return(NULL)
      multiple<-length(job$stages)>1L
      row<-if(multiple)shiny::tags$li else shiny::div
      submissions<-lapply(seq_along(job$stages),function(i){
        stage<-job$stages[[i]]
        timing<-if(is.null(stage$due_at)||!nzchar(stage$player_id))'Full lineup scheduled for immediate submission.'
          else paste0('Full lineup scheduled for ',incoming_clause_time(stage$due_at),'.')
        outcome<-if(i<=length(job$outcomes))job$outcomes[[i]]$code else
          if(!schedule_active(job)||i==job$stage_index+1L)job$state else 'pending'
        row(class='fm-lineup-submission',timing,if(multiple||!identical(outcome,job$state))paste('·',outcome))
      })
      shiny::div(class='fm-lineup-note fm-lineup-schedule-note',shiny::strong(paste('Scheduled lineup ·',job$state)),
        if(!is.null(schedule_status_code(job$code)))shiny::div(schedule_status_code(job$code)),
        if(multiple)shiny::tags$ol(submissions)else submissions,
        if(isTRUE(job$state%in%c('queued','preparing')))
          shiny::actionButton(session$ns('cancel_plan'),fm_msg("ui.cancel_scheduled_saves"),disabled=schedule_busy()))
    })
    shiny::observe({
      job<-current_schedule()
      shiny::req(schedule_active(job),is_module_active(),source(),draft(),
        !editor_touched,is.null(preview()),!dirty(),!saving())
      stage<-tail(job$stages,1)[[1]]
      value<-lineup_schedule_draft(stage$lineup)
      rows<-projected_roster()
      ids<-c(value$starters,value$bench)
      shiny::req(all(ids[nzchar(ids)]%in%rows$id))
      stage$lineup<-value
      preview(list(id=job$id,stages=list(stage),arrivals=arrivals()$rows,rows=rows,
        round=target(),baseline=source()$official,manual=TRUE,confirmed=TRUE,
        request=list(include=isTRUE(job$doubtful)),departure=departures()$excluded_ids))
    })
    shiny::observeEvent(input$cancel_plan,{
      job<-current_schedule()
      shiny::req(lineup_schedule_enabled(),schedule_active(job),!schedule_busy())
      schedule_busy(TRUE);g<-generation;key<-loaded_key
      promises::then(lineup_schedule_rpc('cancel',list(p_context=lineup_schedule_scope(context()),p_id=job$id),owner),
        function(ok){
          if(current(g,key)){schedule_busy(FALSE);refresh_schedule()
            if(!isTRUE(ok))notice('A scheduled save is being verified. Check its status before cancelling.',error=TRUE)}
          NULL
        },function(error){if(current(g,key)){schedule_busy(FALSE);notice('Cancellation could not be verified.',error=TRUE)};NULL})
    })
    confirm_schedule_change<-function(pending,replacement=FALSE){
      pending_save(pending)
      shiny::showModal(shiny::modalDialog(title=fm_msg("ui.cancel_scheduled_lineup_saves"),
        if(replacement)'Saving this new schedule will cancel all remaining saves in the existing schedule.'
        else 'Saving this lineup will cancel all remaining scheduled saves for this team.',
        footer=shiny::tagList(shiny::modalButton(fm_msg("ui.keep_schedule")),
          if(replacement)shiny::actionButton(session$ns('confirm_replace_plan'),fm_msg("ui.cancel_schedule_and_replace"))
          else shiny::actionButton(session$ns('confirm_manual_save'),fm_msg("ui.cancel_schedule_and_save"))),
        easyClose=TRUE))
    }
    save_schedule<-function(confirmed=NULL){
      plan<-preview()
      shiny::req(plan,!isTRUE(plan$confirmed),target(),!isTRUE(target()$reopened),lineup_schedule_enabled(),is_module_active(),!schedule_busy(),!saving(),!loading())
      latest<-arrivals();departure<-current_departures()
      issues<-c(lineup_validate(displayed(),editor_rows(),source()$rules),departure_issues(displayed(),departure))
      if(length(issues)){notice(paste(issues,collapse=' · '),error=TRUE);return()}
      if(!isTRUE(latest$complete)||!identical(lineup_arrival_identity(latest$rows),lineup_arrival_identity(plan$arrivals))||
         !isTRUE(departure$complete)||!identical(departure$excluded_ids,plan$departure)||
         !lineup_target_matches(target(),plan$round$id,plan$round$starts_at,plan$round$number)||plan$round$starts_at<=Sys.time()||
         !identical(lineup_identity(plan$baseline),lineup_identity(source()$official))||
         (!isTRUE(plan$manual)&&(!identical(plan$rounds,attr(scores(),'rounds'))||!with_arrivals()||
         !identical(plan$request$n,n_rounds())||!identical(plan$request$include,isTRUE(input$include_doubtful))||
         !identical(plan$request$coverage,isTRUE(input$require_bench_coverage))))){
        notice('The lineup inputs changed. Review the current squad and arrival times before scheduling.',error=TRUE);return()
      }
      ctx<-lineup_schedule_scope(context());auth<-login_token();g<-generation;key<-loaded_key
      sealed<-tryCatch(fm_clause_encrypt(auth),error=function(error)NULL)
      if(is.null(sealed)){notice('Futmondo access could not be secured for scheduling.',error=TRUE);return()}
      schedule_busy(TRUE)
      # Retries after an unacknowledged admission reuse the same request identity.
      request_id<-plan$id
      payload<-list(p_id=request_id,p_context=ctx,p_round=plan$round$id,p_kickoff=fm_clause_stamp(plan$round$starts_at),
        p_baseline=plan$baseline,p_stages=plan$stages,p_doubtful=plan$request$include,p_token=sealed,p_credential=attr(sealed,'credential_id'),p_confirmed=confirmed)
      promises::then(lineup_schedule_rpc('admit_plan',payload,owner),function(result){
        if(current(g,key)){
          schedule_busy(FALSE);refresh_schedule()
          if(identical(result,'ready')){
            shown<-shiny::isolate(preview())
            if(identical(shown$id,plan$id)){
              shown$confirmed<-TRUE;preview(shown)
            }
            notice('Lineup scheduled.')
          }else if(is.character(result)&&startsWith(result,'confirm:')){
            confirm_schedule_change(list(id=substring(result,9L),plan_id=plan$id,key=key),replacement=TRUE)
          }else if(identical(result,'busy')){
            notice('A lineup save is in progress. Wait for it to finish before replacing the schedule.',error=TRUE)
          }else if(identical(result,'lineup_changed')){
            fetch(follow_official=TRUE)
            notice('The existing schedule saved a lineup after this preview was built. Optimize again before replacing it.',error=TRUE)
          }else notice('The lineup could not be scheduled. Check the current league context.',error=TRUE)
        }
        NULL
      },function(error){
        if(current(g,key)){schedule_busy(FALSE);refresh_schedule();notice('Schedule confirmation was lost. Check the scheduled lineup status before trying again.',error=TRUE)}
        NULL
      })
    }
    shiny::observeEvent(input$cancel_schedule_dialog,{
      pending_save(NULL);shiny::removeModal()
    })
    shiny::observeEvent(input$schedule_confirm,{
      pending<-pending_save()
      shiny::req(identical(pending$action,'schedule'),identical(pending$key,loaded_key),
        identical(pending$plan_id,preview()$id))
      pending_save(NULL);shiny::removeModal();save_schedule()
    })
    shiny::observeEvent(input$confirm_replace_plan,{
      pending<-pending_save();pending_save(NULL);shiny::removeModal()
      shiny::req(pending$id,identical(pending$key,loaded_key),identical(pending$plan_id,preview()$id))
      save_schedule(pending$id)
    })
    save_state<-shiny::reactive({
      shiny::req(is_module_active())
      plan<-preview()
      deadline_issue<-if(is.null(target()))'Saving opens when Futmondo confirms the editable round and deadline.'
      if(!is.null(plan)){
        enabled<-lineup_schedule_enabled() && !isTRUE(target()$reopened)
        issues<-c(lineup_validate(displayed(),editor_rows(),source()$rules),departure_issues(displayed()),deadline_issue,
          if(!enabled)'Automatic saves are unavailable on this deployment.')
        return(list(disabled=isTRUE(plan$confirmed)||schedule_busy()||saving()||loading()||length(issues)>0L,
          scheduled=TRUE,issues=issues))
      }
      issues<-if(is.null(draft())||is.null(source()))'Lineup is loading'else lineup_validate(draft(),roster(),source()$rules,require_matching_roles=FALSE)
      if(!is.null(draft()))issues<-c(issues,departure_issues(draft()),lineup_reopened_issues(source(),draft(),target()))
      issues<-c(issues,deadline_issue)
      list(disabled=saving()||loading()||length(issues)>0L||!dirty(),scheduled=FALSE,issues=issues)
    })
    shiny::observe({
      state<-save_state()
      shiny::updateActionButton(session,'save',disabled=state$disabled,
        label=if(saving())'Saving…'else lineup_save_label())
    })
    output$save_control<-shiny::renderUI({
      state<-save_state()
      shiny::tagList(
        if(length(state$issues)){
          issues<-unique(state$issues)
          labels<-lapply(seq_along(issues),function(i){
            issue<-issues[[i]]
            departure_prefix<-"Departure eligibility is not verified. "
            label<-if(startsWith(issue,departure_prefix))shiny::tagList(fm_msg("lineup.departure_unverified")," ",
              fm_known_message(substring(issue,nchar(departure_prefix)+1L)))else fm_known_message(issue)
            shiny::tagList(if(i>1L)" · ",label)
          })
          fm_info(shiny::tagList(labels),error=!state$scheduled&&!loading(),pending=loading(),inline=TRUE)
        })
    })
    save_manual<-function(confirmed=NULL){
      shiny::req(source(),draft(),target(),!saving(),!loading(),!schedule_busy(),is.null(preview()),dirty());value<-draft();baseline<-source();ctx<-context();next_round<-target();key<-loaded_key;g<-generation;auth<-login_token()
      issues<-c(lineup_validate(value,roster(),baseline$rules,require_matching_roles=FALSE),departure_issues(value,current_departures()));if(length(issues)){notice(paste(issues,collapse=' · '),error=TRUE);return()}
      best_request(NULL);saving(TRUE);notice('Checking the official lineup and current squad…')
      manual_request<-NULL
      release<-function(){
        if(is.null(manual_request))return(invisible(NULL))
        token<-manual_request;manual_request<<-NULL
        promises::then(lineup_schedule_rpc('manual_end',list(p_context=lineup_schedule_scope(ctx),p_request=token)),
          function(result)NULL,function(error)NULL)
        invisible(NULL)
      }
      fail<-function(text){release();if(current(g,key)){saving(FALSE);notice(text,error=TRUE)};NULL}
      verify<-function(){
        if(!current(g,key)){release();return(NULL)}
        notice('Verifying saved lineup…')
        promises::then(lineup_fetch_live(auth,ctx,next_round,owner,is_current=function()current(g,key),readback=TRUE),function(result)tryCatch({
          release();if(!current(g,key))return(NULL)
          saving(FALSE);source(result);persist(result,ctx,next_round$id,g,key)
          if(identical(lineup_identity(result$official),lineup_identity(value))){draft(result$official);notice('Saved to LigaRadar and verified.');best_note('')}
          else notice('LigaRadar did not confirm the requested lineup. Your draft is retained; no automatic retry was sent.',error=TRUE)
          NULL
        },error=function(error)fail('Saved lineup could not be validated. Your draft is retained.')),function(error)fail('The save response is uncertain and readback failed. Your draft is retained. Check LigaRadar before saving again.'))
        NULL
      }
      promises::then(lineup_fetch_live(auth,ctx,next_round,owner,is_current=function()current(g,key)),function(fresh)tryCatch({
        if(!current(g,key))return(NULL)
        if(!identical(lineup_identity(fresh$official),lineup_identity(baseline$official))){source(fresh);return(fail('The official lineup changed in another session. Your draft is retained. Undo changes or review it before saving again.'))}
        if(is.null(shiny::isolate(target()))||!identical(shiny::isolate(target())$id,next_round$id)||next_round$starts_at<=Sys.time())return(fail('The round context changed before saving. Refresh the lineup.'))
        if(!identical(fresh$competition_id,baseline$competition_id)||!identical(fresh$season,baseline$season)||!identical(fresh$scoring_version,baseline$scoring_version))return(fail('The competition, season or scoring rules changed. Refresh before saving.'))
        rows<-lineup_roster_frame(fresh);issues<-c(lineup_validate(value,rows,fresh$rules,require_matching_roles=FALSE),lineup_reopened_issues(fresh,value,next_round),
          shiny::isolate(departure_issues(value,current_departures())))
        if(length(issues))return(fail(paste(issues,collapse=' · ')))
        locked<-lineup_locked_changes(fresh,value)
        if(length(locked))return(fail(paste('LigaRadar has locked selected positions:',paste(locked,collapse=', '))))
        wire<-lineup_modified_wire(value,rows,fresh$rules);changes<-lineup_changes(fresh$source$wire,wire)
        send<-function(){
          if(!current(g,key)||!identical(shiny::isolate(target()),next_round)||next_round$starts_at<=Sys.time())
            return(fail('The round context changed before saving.'))
          notice('Saving lineup to LigaRadar…')
          promises::then(lineup_submit(auth,ctx$championship_id,ctx$user_team_id,fresh$source$wire,wire,owner,changes),
            function(result)verify(),function(error)verify())
          NULL
        }
        if(!lineup_schedule_enabled()&&!fm_worker_can_connect())return(send())
        request_id<-fm_clause_id()
        promises::then(lineup_schedule_rpc('manual_begin',list(p_context=lineup_schedule_scope(ctx),p_request=request_id,p_confirmed=confirmed),owner),
          function(result){
            if(identical(result,'ready')){
              manual_request<<-request_id
              if(!is.null(confirmed)&&current(g,key))refresh_schedule()
              return(send())
            }
            if(!current(g,key))return(NULL)
            if(is.character(result)&&startsWith(result,'confirm:')){
              saving(FALSE)
              confirm_schedule_change(list(id=substring(result,9L),draft=lineup_identity(value),key=key))
              return(NULL)
            }
            fail('A scheduled lineup save is in progress. Check its status before saving.')
          },function(error){
            if(!lineup_schedule_enabled()&&isTRUE(error$http_status==404L))return(send())
            fail('Scheduled lineup status could not be checked. The lineup was not submitted.')
          })
        NULL
      },error=function(error)fail(paste('Lineup validation failed.',conditionMessage(error)))),function(error)fail(if(inherits(error,'lineup_target_changed'))conditionMessage(error) else paste('Current lineup could not be verified.',resource_failure_message(error))))
      invisible(NULL)
    }
    shiny::observeEvent(input$save,{
      plan<-preview()
      if(is.null(plan)){save_manual();return()}
      shiny::req(!save_state()$disabled)
      shiny::req(!isTRUE(plan$confirmed),lineup_schedule_enabled(),is_module_active(),!schedule_busy(),!saving(),!loading())
      pending_save(list(action='schedule',plan_id=plan$id,key=loaded_key))
      shiny::showModal(shiny::modalDialog(title=fm_msg("ui.schedule_this_lineup"),
        paste0('Your lineup will be scheduled for ',incoming_clause_time(plan$stages[[1]]$due_at),'.'),
        footer=shiny::tagList(shiny::actionButton(session$ns('cancel_schedule_dialog'),fm_msg("ui.cancel")),
          shiny::actionButton(session$ns('schedule_confirm'),fm_msg("ui.schedule_lineup")))))
    })
    shiny::observeEvent(input$confirm_manual_save,{
      pending<-pending_save();pending_save(NULL);shiny::removeModal()
      shiny::req(pending,identical(pending$key,loaded_key),identical(pending$draft,lineup_identity(draft())))
      save_manual(pending$id)
    })
    list(view=round_view,after_refresh=after_refresh,draft=shiny::reactive(draft()),official=shiny::reactive(if(is.null(source()))NULL else source()$official),
      source=shiny::reactive(source()),saving=shiny::reactive(saving()),scores=scores)
  })
}
