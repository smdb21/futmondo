library(reactable)
get_table_definitions <- function() {
  tables<-supabase_known_tables()
  data.frame(table_name=tables,description=gsub("_"," ",tables),identity_column=vapply(tables,supabase_primary_key,character(1)),stringsAsFactors=FALSE)
}

# Pure display adapter: only known configuration fields are exposed.
admin_league_settings <- function(league=list(),info=list(),championship_id="") {
 cfg<-utils::modifyList(league$configuration %||% list(),info$configuration %||% list())
 number<-function(x){v<-suppressWarnings(as.numeric(x));if(length(v)==1L&&is.finite(v))v else NA_real_}
 value<-function(x,suffix=""){v<-number(x);if(is.finite(v))paste0(format(v,big.mark=".",decimal.mark=",",scientific=FALSE,trim=TRUE),suffix)else "Not provided"}
 flag<-function(x){
  if(length(x)!=1L||is.list(x)||is.na(x))return("Not provided")
  if(tolower(as.character(x))%in%c("true","false"))if(tolower(as.character(x))=="true")"Yes"else"No"else "Not provided"
 }
 reported<-function(x){
  if(length(x)!=1L||!is.atomic(x)||is.na(x))return("Not provided")
  if(is.logical(x)||tolower(as.character(x))%in%c("true","false"))flag(x)else as.character(x)
 }
 days<-function(x)value(x,if(isTRUE(number(x)==1))" day"else" days")
 percent<-function(x)value(number(x)*100,"%")
 choice<-function(x,choices){key<-as.character(x);if(length(key)==1L&&!is.na(key)&&key%in%names(choices))unname(choices[key])else reported(x)}
 rows<-list();add<-function(group,setting,current,explanation){rows[[length(rows)+1L]]<<-data.frame(group=group,setting=setting,value=current,explanation=explanation,stringsAsFactors=FALSE)}
 opening<-rival_opening_cash(championship_id,list(initial_budget=number(cfg$budget)))
 add("Starting conditions","Starting cash",value(opening$amount," EUR"),"Cash allocated at the start, from the league configuration; this is not the team's current balance.")
 add("Starting conditions","Start with an empty squad",flag(info$initialRosterEmpty %||% league$initialRosterEmpty),"Whether teams begin without assigned players.")
 add("Starting conditions","Initial players",value(cfg$numberOfPlayers),"Number of players configured for the initial squad allocation.")
 add("Round rewards","Per point",value(cfg$moneyPerPoint," EUR"),"Amount per team point in a round. A zero amount disables this reward.")
 add("Round rewards","Ranking prize pool",value(cfg$moneyPerRanking," EUR"),"Total pool distributed by each round's standings, not the season standings.")
 mode<-as.character(cfg$rankingMode %||% "")
 direction<-if(identical(mode,"top"))"Highest scores first"else if(identical(mode,"flop"))"Lowest scores first"else "Not provided / unrecognized"
 add("Round rewards","Ranking direction",direction,"Determines which end of the round standings receives the largest prizes.")
 count<-number(cfg$usersToRank)
 recipients<-if(is.finite(count)&&count==-1)"All eligible teams"else value(count)
 distribution<-if(is.finite(count)&&count==-1)"Weighted shares: N, N−1, …, 1 for N eligible teams."else if(is.finite(count)&&count==3)"Prize shares: 50%, 30%, 20%."else if(is.finite(count)&&count==5)"Prize shares: 40%, 30%, 15%, 10%, 5%."else "Distribution is not recognized from the supplied setting."
 add("Round rewards","Ranking recipients",recipients,paste(distribution,"Tied teams share the prizes for their positions."))
 add("Round rewards","Per Best XI player",value(cfg$dreamTeamPlayer," EUR"),"Bonus for each eligible owned player selected in the round's Best XI.")
 add("Round rewards","MVP bonus",value(cfg$mvpPlayer," EUR"),"Additional bonus for the eligible owner of the round MVP, separate from the Best XI bonus.")
 add("Market","Auction duration",days(cfg$bidDuration),"How long LigaRadar market auctions remain open.")
 add("Market","LigaRadar market players",value(cfg$marketPlayers),"Number of players configured for LigaRadar's market listings.")
 add("Squad and league limits","Maximum squad size",value(cfg$maxPlayersInRoster),"Configured limit on players in one team's squad.")
 add("Squad and league limits","Maximum league teams",value(cfg$maxUserteams),"Configured limit on participating teams.")
 add("Squad and league limits","Full season",flag(cfg$fullSeason),"Whether the championship is configured for the full season.")
 add("Squad and league limits","Configured rounds",value(cfg$numberOfRounds),"Number of rounds configured for this championship.")
 add("Squad and league limits","Remaining rounds",value(cfg$remainingNumberOfRounds),"Remaining rounds reported by the configuration; not inferred from dates.")
 add("Clauses and transfers","Automatic release clauses",flag(cfg$enableAutomaticClauses),"Whether LigaRadar's automatic release-clause feature is enabled for the league.")
 add("Clauses and transfers","Clause arrival delay",days(cfg$playerMoveInDays),"Configured daily transfer runs after paying a release clause; zero means immediate. This is not a fixed number of 24-hour periods. The player's reported transfer date determines its exact arrival.")
 add("Clauses and transfers","Minimum holding period",days(cfg$playerRetention),"Days after buying a player before they can be sold.")
 add("Clauses and transfers","Clause protection after signing",days(cfg$enablingClause),"Days after acquiring a player before their release clause becomes available to rivals.")
 add("Clauses and transfers","Loans",flag(cfg$loans),"Whether loans are enabled in the league configuration.")
 add("Market","Markets per day",value(cfg$marketTimes),"Number of LigaRadar market cycles per day.")
 add("Round rewards","Extra payment",value(cfg$extraPay),"Reported extra-payment setting. Timing and units are not established by this response.")
 coach<-reported(cfg$enableCoach)
 add("Lineup","Coach mode",if(identical(coach,"automatic"))"Automatic"else coach,"Coach mode reported by LigaRadar for this league. This is separate from this app's login-time hiring preference.")
 # Labels, enum values and units verified against Futmondo's public settings UI.
 # See docs/admin_module.md for the response-to-control mapping and limitations.
 add("Starting conditions","Deduct initial squad value",choice(cfg$rtv,c(`true`="Yes",`false`="No",automatic="Automatic",`TRUE`="Yes",`FALSE`="No")),"Whether the initial squad's value is deducted from the starting allocation. Recorded opening cash takes precedence in the ledger.")
 add("Market","Squad value available for bids",percent(cfg$mnmp),"Percentage of squad value added to available cash when LigaRadar calculates the maximum bid. Pending commitments may reduce available cash.")
 add("Market","Direct-sale percentage",percent(cfg$dspct),"Percentage used by LigaRadar for direct-sale offers. The actual quoted offer remains authoritative.")
 add("Market","Minimum bid is player value",flag(cfg$mbmv),"Whether bids must meet the player's value.")
 add("Market","Players offered for sale",if(isTRUE(number(cfg$mpm)==0))"No limit"else value(cfg$mpm),"Maximum players a team can offer for sale at once; zero means no limit.")
 add("Market","Visible offers",if(isTRUE(number(cfg$vmb)==-1))"All"else value(cfg$vmb),"Number of offers LigaRadar displays; -1 means all.")
 add("Market","Show number of bids",flag(cfg$avmb),"Whether users can see how many bids a player has received.")
 add("Market","Market type",choice(cfg$mtype,c(normal="Normal",auction="Auction")),"The league's configured market type.")
 add("Clauses and transfers","Clause price range",choice(cfg$ccr,c(`1`="Cheap",`2`="Intermediate",`3`="Expensive")),"Price range used by LigaRadar to set release clauses.")
 add("Clauses and transfers","Daily clause transfer time",choice(cfg$ctt,c(`true`="12:05",`false`="00:05",`TRUE`="12:05",`FALSE`="00:05")),"Time shown by LigaRadar for its daily clause transfer run. The response does not establish a timezone; exact arrivals use the supplied transfer timestamp.")
 add("Clauses and transfers","Weekly clauses against a team",if(is.finite(number(cfg$mcpw))&&number(cfg$mcpw)<1)"No limit"else value(cfg$mcpw),"Maximum players rivals can take from one team through clauses each week. LigaRadar's settings UI treats values below one as unlimited.")
 add("Clauses and transfers","Prohibit clause blocking",flag(cfg$dbp),"Whether users are prohibited from protecting players by blocking their clauses.")
 add("Clauses and transfers","Maximum blocked players",if(isTRUE(number(cfg$mbp)==0))"No limit"else value(cfg$mbp),"Maximum protected players, including protection after signing. Zero means no limit; the prohibition on blocking is a separate setting.")
 add("Clauses and transfers","Prohibit clause renewal",flag(cfg$ddt),"Whether users are prohibited from increasing release clauses.")
 add("Clauses and transfers","Recover clause investment",if(is.finite(number(cfg$rcp))&&number(cfg$rcp)<=0)"None"else percent(cfg$rcp),"Recoverable share of money invested in increasing clauses. LigaRadar displays non-positive settings as no recovery.")
 add("Clauses and transfers","Allow loan cancellation",flag(cfg$acl),"Whether loans can be cancelled.")
 add("Lineup","Captain enabled",flag(cfg$cpt),"Whether the league permits a captain.")
 add("Lineup","Multiposition players",flag(cfg$apm),"Whether players can use the permitted alternative positions.")
 add("Lineup","Extra formations",flag(cfg$aes),"Whether extra formations are enabled.")
 add("Lineup","Lock postponed-match lineups",flag(cfg$blc),"Whether lineups for postponed matches are locked.")
 # Unresolved captured codes remain explicit; never guess meanings or expose
 # arbitrary configuration fields (which could contain private data).
 codes<-c("ac","avub","mdbp","nsnr","mtoffset")
 for(key in intersect(codes,names(cfg)))add("Other reported settings",key,reported(cfg[[key]]),"Reported configuration value; meaning and units have not been established.")
 do.call(rbind,rows)
}


# Shared static styles also support the standalone league-settings renderer.
admin_settings_styles <- function() singleton(tags$style(HTML("
.fm-admin-section,.fm-admin-settings-card{padding:16px;border:1px solid var(--fm-border,#285238);border-radius:7px;background:var(--fm-surface,#0B120D);min-width:0;margin-bottom:16px}
.fm-admin-section>h2{font-size:20px;margin:0 0 14px}
.fm-admin-settings-card{padding:12px;margin-bottom:12px}
.fm-admin-settings-card h3{font-size:15px;margin:0 0 8px}
.fm-admin-setting{border-top:1px solid var(--fm-border,#285238);padding:7px 0;min-width:0}
.fm-admin-setting summary{display:grid;grid-template-columns:10px minmax(0,1.35fr) minmax(0,1fr);gap:8px;align-items:baseline;cursor:pointer;overflow-wrap:anywhere;list-style:none}
.fm-admin-setting summary::-webkit-details-marker{display:none}
.fm-admin-setting summary::before{content:'+';color:var(--fm-muted)}
.fm-admin-setting[open] summary::before{content:'−'}
.fm-admin-setting summary>span,.fm-admin-setting summary>strong{min-width:0;text-align:left}
.fm-admin-setting summary>strong{font-variant-numeric:tabular-nums}
.fm-admin-setting p{color:var(--fm-muted);font-size:12px;margin:6px 0 2px;overflow-wrap:anywhere}
.fm-admin-reported>summary{cursor:pointer;font-weight:700}
.fm-admin-reported dl{display:grid;grid-template-columns:minmax(0,1.35fr) minmax(0,1fr);gap:6px 12px;margin:12px 0 0;max-width:480px}
.fm-admin-reported dt,.fm-admin-reported dd{overflow-wrap:anywhere;min-width:0}
.fm-admin-reported dd{margin:0;text-align:left;font-variant-numeric:tabular-nums}
.fm-admin .btn{white-space:normal;max-width:100%;margin-bottom:8px}
.fm-admin .shiny-input-container{max-width:100%}
@media(max-width:767px){.fm-admin-section{padding:12px}.fm-admin-setting summary{gap:6px}}
")))

# Compact, keyboard-accessible disclosure rows; no requests or reactive state.
admin_league_settings_UI <- function(rows,stale=FALSE,status=NULL,error=NULL,observed_at=NULL,retry=NULL) {
 row_ui<-function(part,i)tags$details(class="fm-admin-setting",
  tags$summary(tags$span(fm_known_message(part$setting[i])),tags$strong(fm_known_message(part$value[i]))),
  tags$p(fm_known_message(part$explanation[i])))
 groups<-setdiff(unique(rows$group),"Other reported settings")
 other<-rows[rows$group=="Other reported settings",,drop=FALSE]
 tagList(
  admin_settings_styles(),
  fm_info(fm_msg("ui.current_league_settings_read_only_open_a_setting")),
  admin_league_settings_status(stale,status,error,observed_at,retry),
  fluidRow(class="fm-admin-settings-grid",lapply(split(groups,ceiling(seq_along(groups)/2)),function(pair){
   column(12,class="col-md-4",lapply(pair,function(group){
    part<-rows[rows$group==group,,drop=FALSE]
    tags$section(class="fm-admin-settings-card",tags$h3(fm_known_message(group)),
     lapply(seq_len(nrow(part)),function(i)row_ui(part,i)))
   }))
  })),
  if(nrow(other))tags$details(class="fm-admin-reported fm-admin-settings-card",tags$summary(fm_msg("admin.other", count = nrow(other))),
   tags$p(fm_msg("ui.these_additional_settings_retain_their_reported_field_names")),
   tags$dl(lapply(seq_len(nrow(other)),function(i)tagList(tags$dt(other$setting[i]),tags$dd(other$value[i]))))),
  fm_info(fm_msg("ui.round_rewards_exclude_teams_that_started_the_round"))
 )
}

# Distinguish an in-flight refresh, an expired observation and a failed read.
admin_league_settings_status <- function(stale=FALSE,status=NULL,error=NULL,observed_at=NULL,retry=NULL) {
 status<-fm_scalar(status,if(isTRUE(stale))"stale"else"ok")
 pending<-identical(status,"loading")
 stamp<-fm_time(observed_at)
 checked<-if(length(stamp)==1L&&!is.na(stamp))paste0(" Last checked: ",fm_format_datetime(stamp),".")else ""
 text<-if(pending)"Updating league settings…"else if(!is.null(error)||status%in%c("unavailable","error"))
  paste0("League settings could not be refreshed. ",resource_failure_message(error))else if(isTRUE(stale))
  "Showing saved settings (out of date)."else ""
 if(!nzchar(text)&&!nzchar(checked))return(NULL)
 fm_info(paste0(text,checked),if(!is.null(retry))actionButton(retry,fm_msg("ui.reload_settings"),disabled=pending),
  error=!pending&&(!is.null(error)||status%in%c("unavailable","error")),pending=pending)
}

league_admin_server <- function(input, output, session, login, league, active, super, enrolled, store) {
  ns <- session$ns
  directory <- reactiveVal(NULL)
  panel <- reactiveVal(NULL)
  issue <- reactiveVal(NULL)
  revision <- reactiveVal(0L)
  remote <- reactiveVal(NULL)
  reads <- 0L
  directory_reads <- 0L
  owner <- paste0(session$token,":league-admin")
  identity <- reactive({
    if (!isTRUE(active()) || !valid_login(login())) return(NULL)
    login()[["userid"]]
  })
  request <- function(actor,id,action,data=list()) store("pick_admin",list(p_actor=actor,p_league=id,
    p_super=isTRUE(isolate(super())),p_action=action,p_data=data),owner)
  observe({
    actor <- identity()
    elevated <- super()
    active_league <- if (!is.null(actor)) tryCatch(league(),shiny.silent.error=function(e) NULL)
    input$reload_roles
    directory_reads <<- directory_reads+1L
    serial <- directory_reads
    directory(NULL)
    if (is.null(actor) || !elevated) return()
    promises::then(request(actor,active_league %||% "","directory"),function(v) {
      if (serial==directory_reads && identical(actor,isolate(identity()))) directory(v$leagues)
      NULL
    },function(e) { if (serial==directory_reads) issue("Game data could not be loaded. Reload to retry."); NULL })
    invisible(NULL)
  })
  output$managed_leagues <- renderUI({
    req(identity(),super())
    choices <- directory()
    if (!length(choices)) return(NULL)
    ids <- pick_field(choices,"id")
    mine <- tryCatch(league(),shiny.silent.error=function(e) NULL)
    selectInput(ns("managed_league"),fm_msg("roles.league"),setNames(ids,pick_field(choices,"label")),
      selected=intersect(c(isolate(input$managed_league),mine,ids),ids)[1L])
  })
  scope <- reactive({
    actor <- identity()
    if (is.null(actor)) return(NULL)
    if (super()) {
      id <- input$managed_league
      if (!length(id) || !id %in% pick_field(directory(),"id")) return(NULL)
    } else {
      id <- league()
      if (!identical(enrolled()$account_id,actor) || !identical(enrolled()$championship_id,id)) return(NULL)
    }
    list(actor=actor,id=id)
  })
  observe({
    ctx <- scope()
    revision(); input$reload_roles
    reads <<- reads+1L
    serial <- reads
    panel(NULL); remote(NULL); issue(NULL)
    if (is.null(ctx)) return()
    current <- function() serial==reads && identical(ctx,isolate(scope()))
    promises::then(request(ctx$actor,ctx$id,"read"),function(v) {
      if (current()) { if (is.null(v$error)) panel(c(list(scope=ctx),v)) else issue(v$error) }
      NULL
    },function(e) { if (current()) issue("Game data could not be loaded. Reload to retry."); NULL })
    invisible(NULL)
  })
  output$roles <- renderUI({
    req(identity())
    if (!is.null(issue())) return(tags$p(role="status",fm_known_message(issue())))
    s <- panel()
    if (is.null(s) || !identical(scope(),s$scope)) return(tags$p(fm_msg("roles.waiting")))
    choices <- pick_member_choices(s$members)
    label <- function(account) {
      index <- match(account %||% "",choices)
      if (is.na(index)) fm_msg("picks.admin_unknown") else names(choices)[index]
    }
    stamp <- paste(s$scope$actor,s$scope$id,s$revision,sep="/")
    button <- function(action) tags$button(type="button",class="btn btn-default",`data-input`=ns("role_action"),
      `data-action`=action,`data-stamp`=stamp,onclick=
      "Shiny.setInputValue(this.dataset.input,{action:this.dataset.action,stamp:this.dataset.stamp},{priority:'event'})",
      fm_msg(paste0("roles.",action)))
    candidates <- choices[!choices %in% s$owner]
    tagList(tags$p(fm_msg("roles.owner")," · ",label(s$owner)),
      if (!is.null(s$nominee)) tags$p(fm_msg("roles.pending")," · ",label(s$nominee)),
      if (isTRUE(s$manage) && length(candidates)) tagList(
        selectInput(ns("nominee"),fm_msg("roles.successor"),candidates),button("nominate")),
      if (isTRUE(s$manage) && !is.null(s$nominee)) button("withdraw"),
      if (identical(s$nominee,s$scope$actor)) tagList(button("accept"),button("decline")),
      if (super() && !is.null(s$context)) button("setup"))
  })
  observeEvent(input$role_action,{
    s <- req(panel()); ctx <- req(scope()); cmd <- input$role_action
    req(identical(s$scope,ctx),identical(cmd$stamp,paste(ctx$actor,ctx$id,s$revision,sep="/")))
    if (identical(cmd$action,"setup")) {
      req(super(),s$context,identical(s$context$championship_id,ctx$id)); remote(s$context); return()
    }
    req(cmd$action %in% c("nominate","withdraw","accept","decline"))
    if (cmd$action %in% c("nominate","withdraw")) req(isTRUE(s$manage)) else req(identical(ctx$actor,s$nominee))
    payload <- list(revision=s$revision)
    if (cmd$action=="nominate") { req(input$nominee %in% pick_field(s$members,"account")); payload$account <- input$nominee }
    promises::then(request(ctx$actor,ctx$id,cmd$action,payload),function(v) {
      if (identical(isolate(scope()),ctx)) {
        if (!isTRUE(v$ok)) showNotification(fm_known_message(v$error),type="warning")
        revision(isolate(revision())+1L)
      }
      NULL
    },function(e) { if (identical(isolate(scope()),ctx)) issue("Save could not be confirmed. Reload to check the stored value."); NULL })
    invisible(NULL)
  })
  remote_context <- reactive({
    ctx <- scope(); r <- remote()
    if (super() && !is.null(r) && identical(ctx$id,r$championship_id)) r
  })
  output$remote_game <- renderUI({
    req(remote_context())
    picks_UI(ns("remote_game_setup"),setup_only=TRUE)
  })
  picks_Server("remote_game_setup",login,league,function() NULL,function() NULL,
    reactive(if (is.null(remote_context())) "" else "picks"),function() NULL,NULL,store,remote_context)
}

admin_UI <- function(id) {
 ns<-NS(id)
 tags$div(class="fm-admin",admin_settings_styles(),
   tags$section(class="fm-admin-section",h2(fm_msg("roles.title")),uiOutput(ns("managed_leagues")),
     uiOutput(ns("roles")),actionButton(ns("reload_roles"),fm_msg("roles.reload")),uiOutput(ns("remote_game"))),
   uiOutput(ns("site_controls")))
}
admin_site_UI <- function(ns) {
 section<-function(title,...)tags$section(class="fm-admin-section",h2(title),...)
 tagList(
  section("App access",uiOutput(ns("access_control"))),
  section("Worker activity",uiOutput(ns("worker_monitor"))),
  section("League settings",uiOutput(ns("league_settings"))),
  section(fm_msg("restart.title"),tags$p(fm_msg("restart.help")),
    uiOutput(ns("active_restart")),
    textInput(ns("restart_time"),fm_msg("restart.time")),
    numericInput(ns("restart_round"),fm_msg("restart.round"),value=NA,min=1,step=1),
    numericInput(ns("restart_cash"),fm_msg("restart.cash"),value=NA,min=0,step=1),
    actionButton(ns("review_restart"),fm_msg("restart.review"))),
  section("Database administration",fm_info(fm_msg("ui.inspect_retained_factual_tables_changes_require_an_authorized")),
   actionButton(ns("btn_refresh_stats"),fm_msg("ui.refresh_table_counts")),reactable::reactableOutput(ns("tables_stats_table")),
   actionButton(ns("btn_verify_db"),fm_msg("ui.verify_database_connection")),
   actionButton(ns("btn_reset_db"),fm_msg("ui.reset_retained_database_tables"),class="btn-danger")),
  section("Round awards",fm_info(fm_msg("ui.saved_selections_improve_reward_estimates_historical_eligibility_and")),
   uiOutput(ns("award_actions")),
   selectInput(ns("award_round"),fm_msg("ui.round_to_refresh"),choices=character()),actionButton(ns("btn_refresh_selected_award"),fm_msg("ui.refresh_selected_round")),
   uiOutput(ns("awards_progress")),reactable::reactableOutput(ns("awards_coverage"))))
}
admin_Server <- function(id,is_module_active,login_token,championship_id,user_team_id,user_teams_RV,is_admin=NULL,refresh_trigger=NULL,league_settings_source=NULL,retry_league_settings=NULL,enrolled=NULL,role_store=pick_rpc,retry_enrollment=NULL) {
 moduleServer(id,function(input,output,session){
  ns<-session$ns
  authorized<-reactive(valid_login(login_token()) && if(is.function(is_admin))isTRUE(is_admin())else if(!is.null(is_admin))isTRUE(is_admin)else is_authorized_admin(login_token()))
  output$site_controls <- renderUI({ req(authorized()); admin_site_UI(ns) })
  if (is.function(enrolled)) {
    league_admin_server(input,output,session,login_token,championship_id,is_module_active,authorized,enrolled,role_store)
    observeEvent(input$reload_roles,{
      if (isTRUE(is_module_active()) && valid_login(login_token()) && is.null(enrolled()) && is.function(retry_enrollment)) retry_enrollment()
    })
  }
  fm_admin_access(session,login_token,reactive(isTRUE(is_module_active()) && isTRUE(authorized())))
  fm_admin_worker_monitor(session,login_token,reactive(isTRUE(is_module_active()) && isTRUE(authorized())))
  pending_restart <- reactiveVal(NULL)
  output$active_restart <- renderUI({
    req(is_module_active(),authorized(),championship_id())
    ctx <- resource_context(login_token(),championship_id(),user_team_id())
    watch_league_period(ctx$championship_id)
    period <- league_play_period(ctx$championship_id,ctx$season)
    if(!is.null(period))tags$p(fm_msg("restart.active",time=period$effective_at,round=period$first_round))
  })
  observeEvent(input$review_restart,{
    req(is_module_active(),authorized())
    row <- league_restart_input(input$restart_time,input$restart_round,opening_cash=input$restart_cash)
    if (is.null(row)) { showNotification(fm_msg("restart.invalid"),type="warning");return() }
    ctx <- resource_context(login_token(),championship_id(),user_team_id())
    metadata <- league_context_metadata(ctx$championship_id,ctx$account_id,allow_stale=TRUE)
    if (!isTRUE(metadata$complete)) { showNotification(fm_msg("restart.context"),type="warning");return() }
    pending_restart(c(list(account=ctx$account_id,championship_id=ctx$championship_id,season=metadata$season),row))
    showModal(modalDialog(title=fm_msg("restart.title"),fm_msg("restart.confirm_text",
      league=metadata$payload$championship_name,round=row$first_round,time=row$effective_at),
      if(!is.null(row$opening_cash))tags$p(fm_msg("restart.confirm_cash",amount=format(row$opening_cash,scientific=FALSE))),
      footer=tagList(modalButton(fm_msg("ui.cancel")),actionButton(ns("confirm_restart"),fm_msg("restart.save")))))
  })
  observeEvent(input$confirm_restart,{
    req(is_module_active(),authorized())
    row <- pending_restart();pending_restart(NULL);removeModal()
    ctx <- resource_context(login_token(),championship_id(),user_team_id())
    req(identical(row$account,ctx$account_id),identical(row$championship_id,ctx$championship_id),
      identical(row$season,ctx$season))
    row$account <- NULL
    promises::then(save_league_restart(row,session$token),
      function(ok)showNotification(fm_msg("restart.saved")),function(error)showNotification(fm_msg("restart.failed"),type="error"))
  })
  output$league_settings<-renderUI({
   req(is_module_active(),authorized())
   if(!is.function(league_settings_source))return(fm_info(fm_msg("ui.league_settings_are_unavailable"),error=TRUE))
   snapshot<-league_settings_source()
   if(!is.list(snapshot))return(fm_info(fm_msg("ui.league_settings_are_unavailable"),error=TRUE))
   rows<-admin_league_settings(snapshot$league %||% list(),snapshot$info %||% list(),championship_id())
   admin_league_settings_UI(rows,stale=isTRUE(snapshot$stale),status=snapshot$status,error=snapshot$error,
    observed_at=snapshot$observed_at,retry=if(is.function(retry_league_settings))ns("retry_league_settings")else NULL)
  })
  observeEvent(input$retry_league_settings,{
   req(is_module_active(),authorized(),is.function(retry_league_settings))
   if(is.function(league_settings_source)&&identical(league_settings_source()$status,"loading"))return()
   retry_league_settings()
  })
  context<-reactive(list(user=fm_scalar(login_token()[["userid"]]),league=fm_scalar(championship_id())))
  reset_context<-reactiveVal(NULL);observeEvent(context(),reset_context(NULL),ignoreNULL=FALSE,priority=100)
  row_counts_df<-reactiveVal(NULL)
  load_row_counts<-function(){req(is_module_active(),authorized());row_counts_df(tryCatch(get_table_row_counts(),error=function(e)NULL))}
  observeEvent(input$btn_refresh_stats,load_row_counts())
  output$tables_stats_table<-reactable::renderReactable({
   req(is_module_active(),authorized());definitions<-get_table_definitions();counts<-row_counts_df()
   if(is.data.frame(counts)&&nrow(counts)){
    if(!"table_name"%in%names(counts)&&"table"%in%names(counts))names(counts)[names(counts)=="table"]<-"table_name"
    if("table_name"%in%names(counts))definitions<-dplyr::left_join(definitions,counts,by="table_name")
   };fm_reactable(definitions,striped=TRUE,compact=TRUE)
  })
  observeEvent(input$btn_verify_db,{req(is_module_active(),authorized());ok<-tryCatch(isTRUE(init_supabase_db(verbose=FALSE)),error=function(e)FALSE);showNotification(if(ok)"Database connection verified."else "Database verification failed.",type=if(ok)"message"else "warning")})
  awards<-shared_mvp_source(session,login_token,championship_id,function()isTRUE(is_module_active())&&isTRUE(authorized()),refresh_trigger)
  observe({req(is_module_active(),authorized());coverage<-awards()$coverage
    choices<-if(is.data.frame(coverage)&&nrow(coverage)){
      coverage<-coverage[coverage$required%in%TRUE&!is.na(coverage$round_id)&nzchar(trimws(coverage$round_id)),,drop=FALSE]
      setNames(coverage$round_id,award_round_labels(coverage$round_number,coverage$round_id))
    }else character()
    selected<-isolate(input$award_round)
    if(length(selected)!=1L||!selected%in%choices)selected<-head(unname(choices),1L)
    updateSelectInput(session,"award_round",choices=choices,selected=selected)
  })
  output$award_actions<-renderUI({req(is_module_active(),authorized());snapshot<-awards();rows<-snapshot$coverage
    if(is.data.frame(rows)&&nrow(rows))rows<-rows[rows$required%in%TRUE,,drop=FALSE]
    eligible<-is.data.frame(rows)&&nrow(rows)&&any(rows$selection=="Missing")
    button<-function(id,label,enabled)actionButton(session$ns(id),label,disabled=!(enabled&&!isTRUE(snapshot$running)&&!isTRUE(snapshot$loading)),style="white-space:normal;max-width:100%;margin-bottom:8px;")
    tagList(button("btn_sync_dreamteams",fm_msg("ui.retrieve_missing_round_awards"),eligible),
      button("btn_refresh_awards",fm_msg("ui.refresh_provisional_or_changed_rounds"),is.data.frame(rows)&&nrow(rows)>0L),
      button("btn_retry_award_saves",fm_msg("ui.retry_failed_saves"),isTRUE(snapshot$unsaved>0L)))
  })
  output$awards_coverage<-reactable::renderReactable({req(is_module_active(),authorized());rows<-awards()$coverage
    if(!is.data.frame(rows)||!nrow(rows))return(fm_reactable(data.frame(Status="Round catalog unavailable or still loading.")))
    rows<-rows[rows$required%in%TRUE,,drop=FALSE]
    rows$last_fetched <- fm_table_instants(rows$last_fetched)
    rows$date_label <- fm_format_datetime(rows$last_fetched)
    if(!nrow(rows))return(fm_reactable(data.frame(Status="No completed rounds yet.")))
    fm_reactable(rows,columns=list(round_id=reactable::colDef(show=FALSE),required=reactable::colDef(show=FALSE),round_number=reactable::colDef(name="Round",cell=function(value,index)award_round_labels(value,rows$round_id[index])),selection=reactable::colDef(name="Selection"),finality=reactable::colDef(name="Finality"),mvp=reactable::colDef(name="MVP"),date_label=reactable::colDef(show=FALSE),last_fetched=reactable::colDef(name="Last fetched",align="left",sortNALast=TRUE,cell=fm_table_date_cell),persistence=reactable::colDef(name="Saved status"),issue=reactable::colDef(name="Issue")),defaultSorted=list(round_number="desc"),compact=TRUE,wrap=TRUE)
  })
  output$awards_progress<-renderUI({req(is_module_active(),authorized());snapshot<-awards()
    if(isTRUE(snapshot$loading))return(fm_info(fm_msg("ui.loading_round_details"),pending=TRUE))
    # Keep failure details available through a compact disclosure above the table.
    issues<-if(is.data.frame(snapshot$coverage)&&all(c("issue","required")%in%names(snapshot$coverage)))snapshot$coverage$issue[snapshot$coverage$required%in%TRUE] else character()
    issues<-issues[!is.na(issues)&nzchar(trimws(issues))]
    counts<-sort(table(issues),decreasing=TRUE)
    details<-if(length(counts))paste0("Failures: ",paste(paste0(head(as.integer(counts),3L)," × ",head(names(counts),3L)),collapse="; "),". ")else ""
    fm_info(paste0(snapshot$fetched %||% 0," fetched; ",snapshot$saved %||% 0," confirmed saved; ",snapshot$failed %||% 0," failed; ",snapshot$pending %||% 0," pending. ",details,snapshot$reason),error=(snapshot$failed %||% 0)>0L||length(issues)>0L)
  })
  observeEvent(input$btn_sync_dreamteams,{req(is_module_active(),authorized());attr(awards,"retrieve")("missing")})
  observeEvent(input$btn_refresh_awards,{req(is_module_active(),authorized());attr(awards,"retrieve")("refresh")})
  observeEvent(input$btn_refresh_selected_award,{req(is_module_active(),authorized());attr(awards,"retrieve")("selected",input$award_round)})
  observeEvent(input$btn_retry_award_saves,{req(is_module_active(),authorized());attr(awards,"retry_save")()})
  observeEvent(input$btn_reset_db,{
   req(is_module_active(),authorized());reset_context(context())
   showModal(modalDialog(title=fm_msg("ui.reset_retained_database_tables_details"),"This removes saved factual records. Confirm only after creating a restorable backup.",footer=tagList(modalButton(fm_msg("ui.cancel")),actionButton(ns("btn_confirm_reset"),fm_msg("ui.confirm_reset"),class="btn-danger"))))
  })
  observeEvent(input$btn_confirm_reset,{
   req(is_module_active(),authorized());expected<-isolate(reset_context());reset_context(NULL);req(!is.null(expected),identical(expected,context()));removeModal()
   result<-tryCatch(supabase_reset_database(force=TRUE),error=function(e)NULL)
   showNotification(if(is.null(result))"Database reset failed."else "Database reset completed.",type=if(is.null(result))"error"else "message");load_row_counts()
  })
 })
}
