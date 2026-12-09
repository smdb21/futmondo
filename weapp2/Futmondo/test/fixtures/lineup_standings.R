# Synthetic, offline combined-page fixture. No accounts or external writes.
options(futmondo.offline = TRUE)
suppressPackageStartupMessages(source('global.R'))
fixture_roster <- data.frame(id=paste0('p',1:24),name=paste('Player',1:24),
  role=c(rep('portero',2),rep('defensa',6),rep('centrocampista',8),rep('delantero',8)),
  role2='',status='ok',photo='',club='Fixture Club',logo='',points=100,value=1000,buyPrice=1000)
fixture_official <- list(strategy='4-4-2',starters=paste0('p',c(17,18,9:12,3:6,1)),
  bench=paste0('p',c(7,13,14,19)),captain='p18')
fixture_clock <- Sys.time()
fixture_rounds <- data.frame(round_id=paste0('r',1:6),round_number=1:6,
  is_finished=c(rep(TRUE,4),FALSE,FALSE),status=c(rep('closed',4),'running','next'),
  begin_process=format(fixture_clock+c(-5:-1*86400,3600),'%Y-%m-%dT%H:%M:%SZ',tz='UTC'))
fixture_rounds <- rbind(fixture_rounds, transform(fixture_rounds[6,], round_id='r2b', round_number=2.1))
fixture_matches <- league_fixture_matches(lapply(1:6,function(n)list(`_id`=paste0('r',n),
  matches=list(list(`_id`=paste0('match',n),st=if(n<5)'F'else if(n==5)'First Half'else'Not Started',
    h=list(id='club',name='Home Club',score=if(n<=5)0),a=list(id='away',name='Away Club',score=if(n<=5)0),
    info=list(date=fixture_rounds$begin_process[n],min=if(n==5)12))))))
attr(fixture_rounds,'fixture_calendar') <- list(matches=fixture_matches,
  scope=list(account_id='fixture-account',championship_id='fixture-league',competition_id='unknown',season='unknown'),
  status='ok',observed_at=fixture_clock-1,valid_until=as.numeric(fixture_clock)+3600)
fixture_history <- expand.grid(player_id=fixture_roster$id,round=1:4,stringsAsFactors=FALSE)
fixture_history$points <- as.numeric(sub('p','',fixture_history$player_id))
fixture_counts <- new.env()
fixture_counts$editor <- fixture_counts$submits <- fixture_counts$standings <- fixture_counts$lineups <- fixture_counts$db <- 0L
fixture_delay <- reactiveVal(FALSE)
fixture_history_failure <- reactiveVal(FALSE)
fixture_snapshot <- function(team,round){
  lineup <- fixture_official
  player <- function(id,i) {
    row <- fixture_roster[match(id,fixture_roster$id),]
    list(id=paste0(if(team=='rival')'rival-'else'',id),position=i-1L,
      name=paste(if(team=='rival')'Rival'else'Own',row$name),role=row$role,
      points=c(0,-2,NA,4:11)[i],teamId='club',team='Home Club',locked=TRUE)
  }
  answer <- list(strategy='4-4-2',status=if(round=='r5')'running'else'done',pointSystem='stats',
    points=if(round=='r2')NULL else if(team=='rival') -3 else 0,
    players=Map(player,lineup$starters,seq_along(lineup$starters)),
    bench=list(enabled=TRUE,multiposition=FALSE,players=Map(player,lineup$bench,1:4)))
  result <- list(round_id=round,answer=answer,valid_until=as.numeric(Sys.time())+300)
  attr(result,'observed_at') <- fixture_clock
  result
}
lineup_fetch_bundle <- function(...) {
  fixture_counts$editor <- fixture_counts$editor+1L
  promises::promise_resolve(list(version=2L,roster=lapply(seq_len(nrow(fixture_roster)),function(i)as.list(fixture_roster[i,])),
    official=fixture_official,rules=list(allowed=lineup_formations(),multiposition=TRUE,bench_enabled=TRUE,captain_enabled=TRUE),
    source=list(wire=list(strategy='4-4-2',players=list()),status='',target_id='r6',target_number=6),
    competition_id='unknown',season='unknown',scoring_version='unknown',observed_at=fixture_clock,expires_at=fixture_clock+3600))
}
lineup_snapshot_store <- function(context,target_round,payload=NULL,...) promises::promise_resolve(if(is.null(payload))NULL else TRUE)
lineup_submit <- function(...) {fixture_counts$submits <- fixture_counts$submits+1L;stop('Unexpected submission')}
recent_player_points_source <- function(...)list(history=reactive(fixture_history),status=reactive(list(pending=0L,remaining=0L,failed=0L,saving=0L)))
bind_factual_reads <- function(...)invisible(NULL)
shared_mvp_source <- function(...)reactive(list())
shared_rival_finance_source <- function(...)reactive(list(loading=FALSE))
get_classification_round_catalog <- function(...) {
  fixture_counts$standings <- fixture_counts$standings+1L
  list(rounds=fixture_rounds,current_round_number=5)
}
get_user_team_rounds <- function(login,championship_id,user_team_id)lapply(1:5,function(n)
  list(id=paste0('r',n),round=n,points=if(user_team_id=='rival')n*8 else n*10))
get_classification_round_ranking <- function(...)list(rows=data.frame(team_id=c('own','rival'),team_name=c('Your Team','Rival Team'),round_id='r5',round=5,
  points=c(50,40),players_left=c(4,5),position=1:2,score_status='provisional'),round_id='r5',round_number=5)
get_user_team_info <- function(...)list(configuration=list())
get_round_dreamteam <- function(...)list()
get_round_lineup_snapshot <- function(login,championship_id,user_team_id,round_id){
  fixture_counts$lineups <- fixture_counts$lineups+1L
  fixture_snapshot(user_team_id,round_id)
}
original_adapter <- factual_read_adapter
factual_read_adapter <- function(session,handler,...,is_active=function()TRUE,state_only=FALSE) {
  if(handler %in% c('get_user_team_rounds','get_round_lineup_snapshot','get_real_clubs')) return(function(...) {
    req(is_active())
    args <- list(...)
    if (handler=='get_user_team_rounds' && fixture_history_failure())
      return(list(data=NULL,loading=FALSE,error=resource_failure(simpleError('synthetic quota restriction'),resource='database',category='network')))
    if (handler=='get_round_lineup_snapshot' && fixture_delay())return(list(data=NULL,loading=TRUE))
    value <- switch(handler,get_real_clubs=data.frame(),get_user_team_rounds=do.call(get_user_team_rounds,args),
      get_round_lineup_snapshot=do.call(get_round_lineup_snapshot,args))
    list(data=value,loading=FALSE)
  })
  original_adapter(session,handler,...,is_active=is_active,state_only=state_only)
}
original_async <- async_adapter_fetch
async_adapter_fetch <- function(fn,args,context,...) {
  if(fn=='read_saved_round_lineup') {
    fixture_counts$db <- fixture_counts$db+1L
    return(promises::promise_resolve(fixture_snapshot(context$user_team_id,args$round_id)))
  }
  original_async(fn,args,context,...)
}
fixture_server <- function(input,output,session) {
  for (name in names(fixture_counts)) fixture_counts[[name]] <- 0L
  view <- reactive(input$lineup_standings_view %||% 'my_team')
  auth <- reactive(c(userid='fixture-account',token='synthetic'))
  league <- reactive(input$fixture_league %||% 'fixture-league')
  team <- reactive('own')
  calendar <- reactive(fixture_rounds)
  lineup <- lineup_Server('lineup',reactive(view()=='my_team'),auth,league,team,calendar,
    clause_transfers_source=function()list(status='ok',records=incoming_clause_empty(),outgoing_status='ok',outgoing_records=outgoing_clause_empty()),
    browse_history=TRUE)
  classification <- classification_Server('classification',reactive(view()!='my_team'),auth,league,team,
    reactive(data.frame(teamid=c('own','rival'),teamname=c('Your Team','Rival Team'),points=c(150,120))),
    round_calendar=calendar,view=reactive(if(view()=='general')'partial'else'rounds'))
  output$fixture_counts <- renderText({invalidateLater(250);jsonlite::toJSON(as.list(fixture_counts),auto_unbox=TRUE)})
  observeEvent(input$fixture_delayed,fixture_delay(isTRUE(input$fixture_delayed)))
}
fixture_ui <- function() fluidPage(fm_language_assets(),
  tags$head(tags$style(HTML(fm_theme_css())),includeCSS('www/custom_style.css')),
  fm_language_selector(),textOutput('fixture_counts'),lineup_standings_UI())
