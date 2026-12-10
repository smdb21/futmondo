# Presentation only: reuse pressroom names, league teams and already loaded players.
today_transfer_rows <- function(rows, teams=NULL, players=NULL,timezone=fm_display_timezone()) {
  if(!is.data.frame(rows)||!nrow(rows))return(data.frame(Status="No completed transfers available."))
  instants <- if ("created" %in% names(rows)) fm_table_instants(rows$created) else rep(NA_real_, nrow(rows))
  newest <- order(instants, decreasing = TRUE, na.last = TRUE)
  rows <- rows[newest, , drop = FALSE]
  instants <- instants[newest]
  field<-function(name)if(name %in% names(rows))as.character(rows[[name]])else rep("",nrow(rows))
  clean<-function(x){x[is.na(x)]<-"";x}
  party<-function(side){
    ids<-clean(field(paste0(side,"_team_id")))
    labels<-clean(field(paste0(side,"_team_name")))
    if(is.data.frame(teams)&&nrow(teams)){
      id_col<-intersect(c("id","teamid","_id"),names(teams))[1]
      name_col<-intersect(c("teamname","name"),names(teams))[1]
      if(!is.na(id_col)&&!is.na(name_col)){
        mapped<-as.character(teams[[name_col]][match(ids,as.character(teams[[id_col]]))])
        use<-!is.na(mapped)&nzchar(mapped);labels[use]<-mapped[use]
      }
    }
    labels[!nzchar(labels)]<-ids[!nzchar(labels)]
    labels[!nzchar(ids)|tolower(ids)%in%c("system","futmondo","computer")]<-"LigaRadar"
    labels
  }
  player<-rivals_transfer_player_html(field("player_name"),field("player_team_name"),field("player_team_slug"),field("player_id"),players)
  classified<-rival_classify_transfers(rows)
  method<-classified$is_clause
  system_side<-function(side)tolower(clean(field(paste0(side,"_team_id"))))%in%c("","system","futmondo","computer")
  transfer_type<-rep("Transfer between teams",nrow(rows))
  transfer_type[!is.na(method)&!method]<-"Buy/sell between rivals"
  transfer_type[system_side("seller")]<-"Bought from LigaRadar"
  transfer_type[system_side("buyer")]<-"Sold to LigaRadar"
  transfer_type[!is.na(method)&method]<-"Clause buyout"
  price<-suppressWarnings(as.numeric(field("price")))
  price[!is.finite(price)] <- NA_real_
  data.frame(Date=instants, Name=clean(field("player_name")), Price=price,
    Buyer=party("buyer"), Seller=party("seller"), Type=transfer_type,
    date_label=fm_format_datetime(instants, timezone), player_html=player, check.names=FALSE)
}

# Primary factual content resolves independently of optional history/finances.
today_UI <- function(id) {
  ns <- NS(id)
  tagList(h2(fm_msg("ui.today_s_market")),
    fluidRow(class = "today-market-balance", uiOutput(ns("kpi_cash_box"))),
    uiOutput(ns("market_status")),
    players_table_UI(ns("market_players"),box_title="Current market listings",filter_by_is_from_futmondo=TRUE,filter_by_value_under_available_funds=TRUE,default_free_agents=TRUE,filter_by_players_with_bid=TRUE))
}
today_Server <- function(id,is_module_active,login_token,championship_id,user_team_id,user_teams_RV,refresh_trigger=NULL,primary_sources=NULL) {
  moduleServer(id,function(input,output,session) {
    if (is.null(primary_sources)) {
      team_retry<-reactiveVal(0L);market_retry<-reactiveVal(0L)
      retry_team<-function()team_retry(isolate(team_retry())+1L)
      retry_market<-function()market_retry(isolate(market_retry())+1L)
      read_state <- function(handler)factual_read_adapter(session,handler,login_token,championship_id,user_team_id,
        is_active=is_module_active,refresh_trigger=function()paste(if(is.function(refresh_trigger))refresh_trigger()else 0L,if(handler=="get_user_team_info")team_retry()else market_retry(),sep=":"),state_only=TRUE)
      team_read <- read_state("get_user_team_info")
      market_read <- read_state("get_market_players")
      team_state <- reactive({req(is_module_active(),valid_login(login_token()),championship_id(),user_team_id());team_read(login_token(),championship_id(),user_team_id())})
      market_state <- reactive({req(is_module_active(),valid_login(login_token()),championship_id(),user_team_id());market_read(login_token(),championship_id(),user_team_id())})
    } else {
      team_state <- reactive({req(is_module_active()); primary_sources$team_state()})
      market_state <- reactive({req(is_module_active()); primary_sources$market_state()})
      retry_team <- primary_sources$retry_team
      retry_market <- primary_sources$retry_market
    }
    observeEvent(input$retry_team,retry_team())
    observeEvent(input$retry_market,retry_market())
    retry_failed<-function(){
      if(is.null(isolate(team_state())$data))retry_team()
      if(is.null(isolate(market_state())$data))retry_market()
    }
    # Once the first render settles, coach confirmation may refresh only team
    # information without suspending optional tables or re-opening startup UI.
    settled_context<-reactiveVal(NULL)
    primary_context<-reactive({
      auth<-login_token();if(!valid_login(auth))return(NULL)
      paste(auth[["userid"]],championship_id(),user_team_id(),sep="|")
    })
    primary_settled <- resource_display_source(session,function(){
      context<-primary_context();if(is.null(context))return(FALSE)
      states <- list(team_state(),market_state())
      all(vapply(states,function(s)!identical(s$status,"loading"),logical(1)))||identical(settled_context(),context)
    })
    observe({
      context<-primary_context();if(is.null(context)){settled_context(NULL);return()}
      req(is_module_active())
      states<-list(team_state(),market_state())
      if(all(vapply(states,function(s)!identical(s$status,"loading"),logical(1)))&&!identical(isolate(settled_context()),context))settled_context(context)
    })
    primary_status <- resource_display_source(session,function(){
      if(!primary_settled())return("loading")
      states <- list(team_state(),market_state())
      if(all(vapply(states,function(s)is.null(s$data),logical(1))))"failed" else
        if(any(vapply(states,function(s)is.null(s$data),logical(1))))"partial" else "ready"
    })
    # Explicitly demand both primary reads even before the table output is visible.
    observe({req(is_module_active());team_state();market_state()})
    require_data <- function(state) {
      if(is.null(state$data))shiny::validate(shiny::need(FALSE,if(identical(state$status,"loading"))"Loading data…"else resource_failure_message(state$error)), errorClass=if(identical(state$status,"loading"))"fm-loading"else character())
      state$data
    }
    market <- reactive({
      rows <- player_availability_market_rows(require_data(market_state()))
      if(is.data.frame(rows)&&nrow(rows))rows<-unify_columns(calculate_player_changes(translate_player_positions(rows)))
      rows
    })
    primary_placeholder<-function(state,label){
      div(class="col-sm-6",div(class="small-box",h4(fm_known_message(label)),
        if(identical(state$status,"loading"))fm_info(fm_msg("ui.loading_data"),pending=TRUE)else
          fm_info(resource_failure_message(state$error),actionButton(session$ns("retry_team"),fm_msg("ui.retry_balance")),error=TRUE)))
    }
    market_status_display<-resource_display_source(session,function(){
      state<-market_state()
      if(!is.null(state$data)||identical(state$status,"loading"))return(NULL)
      fm_info(resource_failure_message(state$error),actionButton(session$ns("retry_market"),fm_msg("ui.retry_market")),error=TRUE)
    })
    cash_display<-resource_display_source(session,function(){
      state <- team_state()
      observed_cash <- fm_number(state$data$budget)
      cash <- if (is.function(primary_sources$display_cash))
        tryCatch(primary_sources$display_cash(), error = function(e) observed_cash) else observed_cash
      if (is.null(state$data) && !is.finite(cash)) return(primary_placeholder(state,"Current balance"))
      shinydashboard::valueBox(fm_msg("number.value", value = fm_money_arg(cash)),fm_msg("finance.current"),icon=icon("wallet"),color="green",width=6)
    })
    output$market_status<-renderUI(market_status_display())
    output$kpi_cash_box<-renderUI(cash_display())
    # A delayed league can initially leave this floating valueBox at zero
    # height. Keep its output bound; the page guard still owns data demand.
    outputOptions(output, "kpi_cash_box", suspendWhenHidden = FALSE)
    market_funds<-reactive({
      finance<-tryCatch(round_finance_display(team_state(),market_state()),error=function(e)NULL)
      funds<-suppressWarnings(as.numeric(finance$spendable_budget %||% NA_real_)[1])
      if(is.finite(funds)&&funds>=0)funds else NA_real_
    })
    players_table_Server("market_players",market,user_teams_RV,login_token,championship_id,user_team_id,available_funds_RV=market_funds,
      refresh_trigger=refresh_trigger,is_module_active=is_module_active,optional_ready=primary_settled,points_ratio_basis="value")
    list(primary_settled=primary_settled,primary_status=primary_status,retry_failed=retry_failed)
  })
}

league_transfers_UI <- function(id) {
  ns <- NS(id)
  tagList(uiOutput(ns("transfer_coverage")), reactable::reactableOutput(ns("recent_transfers")))
}

league_transfers_Server <- function(id, is_module_active, login_token, championship_id, user_team_id,
                                  user_teams_RV, market_state, refresh_trigger = NULL) {
  moduleServer(id, function(input, output, session) {
    bind_factual_reads("get_championship_pressroom", session, login_token, championship_id, user_team_id,
      is_active = is_module_active, refresh_trigger = refresh_trigger)
    history <- reactive({
      req(is_module_active(), valid_login(login_token()), championship_id(), user_team_id())
      get_championship_pressroom(login_token(), championship_id())
    })
    transfer_rows <- reactive({
      rows <- history()
      # Reuse classifications already established by the rival ledger, without
      # starting additional finance retrieval.
      shared<-session$rootScope()$userData$rival_finance_shared
      if(!is.null(shared)&&identical(shared$identity,paste(login_token()[["userid"]],championship_id(),user_team_id(),sep="|"))){
        known<-if(is.function(shared$transfers))shared$transfers()else shared$value()$pressroom
        if(is.data.frame(rows)&&is.data.frame(known)&&all(c("id","is_clause")%in%names(known))&&"id"%in%names(rows)){
          method<-known$is_clause[match(rows$id,known$id)]
          if(!"is_clause"%in%names(rows))rows$is_clause<-NA
          use<-!is.na(method);rows$is_clause[use]<-method[use]
        }
      }
      rows
    })
    transfer_coverage_display<-resource_display_source(session,function(){
      rows<-transfer_rows()
      if(identical(attr(rows,"fetch_status"),"partial"))"Some older transfers could not be loaded; the displayed history is incomplete."else "All available league transfers, newest first."
    })
    output$transfer_coverage<-renderUI(fm_info(transfer_coverage_display(),error=identical(attr(transfer_rows(),"fetch_status"),"partial")))
    transfer_display <- resource_display_source(session, function() {
      rows <- transfer_rows()
      if (!is.data.frame(rows) || !nrow(rows)) return(today_transfer_rows(rows))
      missing_club <- function(field) {
        values <- rows[[field]]
        if (is.null(values)) return(TRUE)
        is.na(values) | !nzchar(values)
      }
      players <- if (any(missing_club("player_team_name") & missing_club("player_team_slug"))) market_state()$data
      today_transfer_rows(rows, user_teams_RV(), players, fm_display_timezone())
    })
    output$recent_transfers<-reactable::renderReactable({
      rows<-transfer_display()
      columns <- if ("Price" %in% names(rows)) list(
        Date = reactable::colDef(align = "left", sortNALast = TRUE, cell = fm_table_date_cell),
        Name = reactable::colDef(html = TRUE, cell = fm_table_player_cell),
        date_label = reactable::colDef(show = FALSE), player_html = reactable::colDef(show = FALSE),
        Price = reactable::colDef(align = "right", sortNALast = TRUE, cell = fm_table_money_cell),
        Buyer = reactable::colDef(), Seller = reactable::colDef(),
        Type = reactable::colDef(cell = htmlwidgets::JS("function(cell) {
          const key = window.fmLanguage?.key(cell.value);
          return key ? React.createElement('span', {'data-fm-msg': key}, fmLanguage.message(key)) : cell.value;
        }"))
      )
      fm_reactable(rows,compact=TRUE,striped=TRUE,highlight=TRUE,bordered=FALSE,
        class="fm-league-transfers",defaultPageSize=15,showPageSizeOptions=TRUE,pageSizeOptions=c(15,30,50),
        columns=columns)
    })
  })
}
