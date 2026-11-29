# Closed periods are read-only projections. Selection lives in one browser session.
archive_pages <- c("classification","rivals","league_transfers","yourteam")

archive_roster_record <- function(rows,ctx){
  if(!is.data.frame(rows)||!all(c("id","name","value")%in%names(rows))||nrow(rows)>2000L||
     !fm_scalar(attr(rows,"fetch_status"),"")%in%c("ok","empty")||
     !is.null(attr(rows,"fetch_error"))||anyNA(rows$id)||any(!nzchar(rows$id))||anyDuplicated(rows$id)||
     !fm_context_known(ctx$competition_id)||!fm_context_known(ctx$season))return(NULL)
  at <- fm_time(attr(rows,"observed_at"))
  if(length(at)!=1L||is.na(at))return(NULL)
  rows <- rows[order(rows$id),c("id","name","value"),drop=FALSE]
  roster <- lapply(seq_len(nrow(rows)),function(i)as.list(rows[i,,drop=FALSE]))
  # Daily identities retain dated observations even across long unchanged squads.
  start <- league_play_period(ctx$championship_id,ctx$season)$effective_at
  id <- paste("rival-cache:period-roster",ctx$user_team_id,format(at,"%Y%m%d",tz="UTC"),start %||% "original",sep=":")
  rival_finance_evidence(ctx$account_id,ctx$championship_id,ctx$season,"eligibility",id,
    list(kind="own_period_roster",roster=roster),at,ctx$competition_id)
}

archive_periods <- function(rows,ctx){
  ends <- vapply(rows,function(row)row$effective_at,character(1))
  lapply(seq_along(ends),function(i){
    start <- if(i<length(ends))ends[i+1L]
    list(start=start,end=ends[i],id=rival_calculation_hash(list(ctx$account_id,ctx$championship_id,
      ctx$competition_id,ctx$season,ends[i])))
  })
}

archive_get_rows <- function(table,query,owner){
  url <- httr::modify_url(paste0(get_sb_url(),"/rest/v1/",table),query=query)
  headers <- c(apikey=get_sb_key(),Authorization=paste("Bearer",get_sb_key()))
  promises::then(fm_async_read_http(url,"GET",headers=headers,owner=owner),function(response){
    rows <- jsonlite::fromJSON(rawToChar(response$content),simplifyVector=FALSE)
    if(!is.list(rows)||!is.null(names(rows)))stop("Invalid archive rows")
    rows
  })
}

archive_time_query <- function(ctx,column){
  query <- list(championship_id=paste0("eq.",ctx$championship_id),season=paste0("eq.",ctx$season),
    competition_id=paste0("eq.",ctx$competition_id))
  query[[column]] <- paste0("lt.",ctx$period_end)
  if(nzchar(ctx$period_start))query$and <- paste0("(",column,".gte.",ctx$period_start,")")
  query
}

archive_standings <- function(rows){
  if(!length(rows))return(list(teams=data.frame(),standings=data.frame(),winners=character(),complete=FALSE))
  teams <- dplyr::bind_rows(lapply(rows,function(row)data.frame(team_id=row$team_id,team=row$team_name,
    points=fm_number(row$points),position=fm_number(row$position),value=fm_number(row$squad_value),
    at=fm_scalar(row$standings_at,""),complete=isTRUE(row$complete_standings),spent=fm_number(row$spent),
    sales=fm_number(row$sales),cash=fm_number(row$observed_cash),cash_at=fm_scalar(row$cash_at,""))))
  observed <- teams[nzchar(teams$at),,drop=FALSE]
  if(!nrow(observed))return(list(teams=teams,standings=observed,winners=character(),complete=FALSE))
  complete <- all(observed$complete) && all(is.finite(observed$points))
  official <- complete && all(is.finite(observed$position)) && all(observed$position>=1) && any(observed$position==1)
  if(!official){
    observed$position <- NA_integer_
    for(score in unique(observed$points[is.finite(observed$points)])){
      group <- which(observed$points==score)
      ahead <- sum(observed$points>score,na.rm=TRUE)
      if(length(group)==1L)observed$position[group] <- ahead+1L
      else if(all(is.finite(observed$value[group])))
        observed$position[group] <- ahead+rank(-observed$value[group],ties.method="min")
    }
  }
  ordering <- if(official)order(observed$position,observed$team)else order(-observed$points,observed$position,observed$team)
  observed <- observed[ordering,,drop=FALSE]
  list(teams=teams,standings=observed,complete=complete,
    winners=if(complete)observed$team[observed$position%in%1L]else character())
}

archive_read <- function(ctx){
  page <- ctx$archive_view
  if(page=="results"){
    query <- list(p_championship_id=ctx$championship_id,p_competition_id=ctx$competition_id,
      p_season=ctx$season,p_until=ctx$period_end,p_account_id=ctx$account_id)
    query$order <- "team_id.asc"
    query$limit <- 500L
    collect <- function(previous=list()){
      query$offset <- length(previous)
      promises::then(archive_get_rows("rpc/league_period_results",query,ctx$session_id),function(batch){
        rows <- c(previous,batch)
        if(length(batch)==500L)return(collect(rows))
        archive_standings(rows)
      })
    }
    return(collect())
  }
  if(page=="rivals"){
    period <- list(start=if(nzchar(ctx$period_start))ctx$period_start,end=ctx$period_end)
    args <- c(unclass(ctx)[c("account_id","championship_id","season","user_team_id","competition_id","scoring_version")],
      list(summary_only=TRUE,archive=period))
    return(promises::then(async_adapter_fetch("read_rival_calculation_snapshot",args,ctx),
      function(saved)list(summary=saved$team_finances,at=saved$saved_at)))
  }
  if(page=="yourteam"){
    query <- archive_time_query(ctx,"observed_at")
    query$account_id <- paste0("eq.",ctx$account_id)
    query$limit <- 1L
    query$select <- "observed_at,roster:payload->roster"
    lineups <- c(query,list(complete="is.true",order="observed_at.desc,target_round.desc"))
    facts <- c(query,list(evidence_type="eq.eligibility",source_id="like.rival-cache:period-roster:*",order="observed_at.desc,source_id.asc"))
    reads <- list(archive_get_rows("rival_finance_evidence",facts,ctx$session_id),
      archive_get_rows("team_lineup_snapshots",lineups,ctx$session_id))
    return(promises::then(promises::promise_all(.list=reads),function(values){
      rows <- c(values[[1]],values[[2]])
      if(!length(rows))return(list(players=data.frame()))
      row <- rows[[which.max(fm_time(vapply(rows,function(r)r$observed_at,character(1))))]]
      if(!is.list(row$roster))stop("Invalid archived roster")
      players <- dplyr::bind_rows(lapply(row$roster,function(p)data.frame(player=p$name,
        value=fm_number(p$value))))
      list(players=players,at=row$observed_at)
    }))
  }
  query <- archive_time_query(ctx,"transaction_date")
  query$select <- paste0("id,transaction_date,player_id,buyer_team_id,seller_team_id,price,",
    "player:players(name),buyer:user_teams!market_transactions_buyer_team_id_fkey(name),",
    "seller:user_teams!market_transactions_seller_team_id_fkey(name)")
  query$order <- "transaction_date.desc,id.desc"
  query$limit <- 26L
  query$offset <- as.integer(ctx$archive_offset)
  promises::then(archive_get_rows("market_transactions",query,ctx$session_id),function(rows){
    transactions <- dplyr::bind_rows(lapply(head(rows,25L),function(r)data.frame(
      date=fm_scalar(r$transaction_date),player=fm_scalar(r$player$name,fm_scalar(r$player_id,"")),
      buyer=fm_scalar(r$buyer$name,fm_scalar(r$buyer_team_id,"")),seller=fm_scalar(r$seller$name,fm_scalar(r$seller_team_id,"")),
      price=fm_number(r$price))))
    list(transactions=transactions,more=length(rows)>25L)
  })
}

archive_table <- function(frame,keys,money=character(),dates=character(),counterparties=character()){
  headers <- lapply(unname(keys),function(key)tags$th(scope="col",fm_msg(key)))
  cells <- lapply(seq_len(nrow(frame)),function(i){
    values <- lapply(names(keys),function(field){
      v <- frame[[field]][i]
      cell <- if(field%in%counterparties && !nzchar(fm_scalar(v,"")))fm_msg("archive.market") else
        if(is.null(v)||is.na(v)||identical(v,""))fm_msg("ui.unavailable") else
        if(field%in%money)fm_msg("archive.money",amount=fm_money_arg(v)) else
        if(field%in%dates)fm_msg("archive.instant",time=fm_date_arg(v)) else v
      tags$td(cell)
    })
    do.call(tags$tr,values)
  })
  div(class="table-responsive",tags$table(class="table table-striped table-condensed",
    tags$thead(do.call(tags$tr,headers)),do.call(tags$tbody,cells)))
}

archive_result_ui <- function(page,result,saved=NULL){
  if(page=="classification"){
    rows <- result$standings
    if(!nrow(rows))return(fm_msg("archive.no_standings"))
    winners <- result$winners
    return(tagList(if(length(winners))tags$h3(fm_msg(if(length(winners)==1L)"archive.winner"else"archive.tied",
        team=paste(winners,collapse=", ")))else tags$p(fm_msg("archive.unconfirmed")),
      tags$p(fm_msg("archive.standings_at",time=fm_date_arg(max(fm_time(rows$at))))),
      archive_table(rows,c(position="archive.rank",team="archive.team",points="archive.points",value="archive.squad_value"),"value")))
  }
  if(page=="rivals"){
    base <- result$teams
    snapshot <- saved$summary
    if(!nrow(base)&&!NROW(snapshot))return(fm_msg("archive.no_finances"))
    if(NROW(snapshot)){
      other <- !snapshot$teamid%in%base$team_id
      if(any(other))base <- dplyr::bind_rows(base,data.frame(team_id=snapshot$teamid[other],team=snapshot$teamname[other]))
    }
    index <- match(base$team_id,snapshot$teamid)
    amount <- function(name)if(name%in%names(snapshot))snapshot[[name]][index]else rep(NA_real_,nrow(base))
    base$estimate <- amount("estimated_cash")
    base$points_income <- amount("point_bonus")
    base$ranking_income <- amount("ranking_prize")
    base$xi <- amount("dreamteam_income")
    base$mvp <- amount("mvp_income")
    return(tagList(if(!is.null(saved$at))p(fm_msg("archive.ledger_at",time=fm_date_arg(saved$at))),
      archive_table(base,c(team="archive.team",cash="archive.observed_cash",cash_at="archive.cash_at",
        estimate="archive.estimated_cash",spent="archive.spent",sales="archive.sales",
        points_income="archive.points_income",ranking_income="archive.ranking_income",xi="archive.xi",mvp="archive.mvp"),
        c("cash","estimate","spent","sales","points_income","ranking_income","xi","mvp"),"cash_at")))
  }
  if(page=="yourteam"){
    if(is.null(result$at))return(fm_msg("archive.no_roster"))
    return(tagList(p(fm_msg("archive.roster_at",time=fm_date_arg(result$at))),
      if(nrow(result$players))archive_table(result$players,c(player="table.name",value="archive.player_value"),"value")
      else fm_msg("archive.empty_roster")))
  }
  if(!nrow(result$transactions))return(fm_msg("archive.no_transfers"))
  archive_table(result$transactions,c(date="table.date",player="table.name",buyer="table.buyer",
    seller="table.seller",price="table.price"),"price","date",c("buyer","seller"))
}

league_archive_server <- function(input,output,session,login,league,team){
  active <- reactiveVal(FALSE)
  observe(active(valid_login(login()) && isTRUE(input$tabs %in% archive_pages)),priority=300)
  context <- reactive({
    req(active(),league(),team())
    league_context_revision()
    ctx <- resource_context(login(),league(),team(),session_id=session$token)
    req(fm_context_known(ctx$competition_id),fm_context_known(ctx$season))
    ctx
  })
  retry <- reactiveVal(0L)
  registry_error <- reactiveVal(NULL)
  observe({
    ctx <- context()
    retry()
    if(!fm_worker_configured()||isTRUE(getOption("futmondo.offline",FALSE)))return()
    registry_error(NULL)
    promises::catch(read_league_period(ctx,session$token),function(e)registry_error(ctx))
  })
  periods <- reactive({
    ctx <- context()
    watch_league_period(ctx$championship_id)
    archive_periods(.fm_period_catalogues[[paste(ctx$championship_id,ctx$season,sep="|")]],ctx)
  })
  selected <- reactive({
    if(!active())return(NULL)
    options <- tryCatch(periods(),shiny.silent.error=function(e)list())
    id <- fm_scalar(input$period_choice,"current")
    index <- match(id,vapply(options,function(p)p$id,character(1)))
    if(!is.na(index))options[[index]]
  })
  historical <- reactive(!is.null(selected()))
  output$period_archive_open <- reactive(historical())
  outputOptions(output,"period_archive_open",suspendWhenHidden=FALSE)
  output$period_selector <- renderUI({
    req(active())
    items <- periods()
    failed <- identical(registry_error(),context())
    if(!length(items)&&!failed)return(NULL)
    choices <- c("current",vapply(items,function(p)p$id,character(1)))
    labels <- c(list(fm_msg("archive.current")),lapply(items,function(p){
      if(is.null(p$start))fm_msg("archive.original",end=fm_date_arg(p$end))
      else fm_msg("archive.range",start=fm_date_arg(p$start),end=fm_date_arg(p$end))
    }))
    chosen <- isolate(input$period_choice)
    tagList(if(length(items))radioButtons("period_choice",fm_msg("archive.period"),inline=TRUE,
      choiceNames=labels,choiceValues=choices,selected=if(isTRUE(chosen%in%choices))chosen else "current"),
      if(failed)tagList(fm_msg("archive.read_failed"),actionButton("retry_periods",fm_msg("archive.retry"))))
  })
  observeEvent(input$retry_periods,retry(retry()+1L))
  offset <- reactiveVal(0L)
  observeEvent(selected(),offset(0L),ignoreNULL=FALSE,priority=100)
  projection <- function(view){
    data_context <- reactive({
      p <- selected()
      if(is.null(p))return(NULL)
      ctx <- context()
      ctx$period_start <- p$start %||% ""
      ctx$period_end <- p$end
      ctx$archive_view <- view
      ctx$archive_offset <- if(view=="league_transfers")as.character(offset())else "0"
      ctx
    })
    available <- reactive(historical() && if(view=="results")input$tabs%in%c("rivals","classification")else identical(input$tabs,view))
    read <- shared_resource(session,paste0("league_period_archive_",view),data_context,
      function(ctx)promises::then(archive_read(ctx),function(data)list(context=unclass(ctx)[setdiff(names(ctx),"session_id")],result=data)),
      active=available,refresh=retry)
    reactive({
      req(available())
      state <- read()
      ctx <- data_context()
      if(is.null(state$data)||!identical(state$data$context,unclass(ctx)[setdiff(names(ctx),"session_id")]))
        return(list(error=state$status=="unavailable"))
      list(result=state$data$result,error=!is.null(state$error))
    })
  }
  reads <- setNames(lapply(c("results","rivals","league_transfers","yourteam"),projection),
    c("results","rivals","league_transfers","yourteam"))
  observeEvent(input$period_next,{
    req(identical(input$tabs,"league_transfers"),isTRUE(reads$league_transfers()$result$more))
    offset(offset()+25L)
  })
  observeEvent(input$period_prev,{req(identical(input$tabs,"league_transfers"),historical());offset(max(0L,offset()-25L))})
  output$period_archive <- renderUI({
    req(historical())
    page <- input$tabs
    state <- reads[[if(page%in%c("rivals","classification"))"results"else page]]()
    finances <- if(page=="rivals")reads$rivals()else NULL
    tagList(tags$h2(fm_msg(switch(page,classification="ui.standings",rivals="archive.finances",
      yourteam="archive.squad",league_transfers="ui.league_transfers"))),
      if(isTRUE(state$error)||isTRUE(finances$error))fm_msg("archive.read_failed"),
      if(!is.null(state$result))archive_result_ui(page,state$result,finances$result)
      else if(!isTRUE(state$error))fm_msg("ui.loading"),
      if(page=="rivals" && is.null(finances$result) && !isTRUE(finances$error))fm_msg("ui.loading"),
      if(page=="league_transfers")tagList(
        if(offset()>0L)actionButton("period_prev",fm_msg("archive.previous")),
        if(isTRUE(state$result$more))actionButton("period_next",fm_msg("archive.next"))))
  })
  list(historical=historical,refresh=function()retry(isolate(retry())+1L))
}
