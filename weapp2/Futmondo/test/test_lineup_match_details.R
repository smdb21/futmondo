#!/usr/bin/env Rscript
options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source('global.R'))
page <- xml2::read_html(as.character(lineup_UI('lineup')))
cards <- xml2::xml_find_all(page,"//*[@id='lineup-fixtures']")
stopifnot(length(cards)==1L,length(xml2::xml_find_all(cards,"ancestor::*[@data-display-if]"))==0L)
now <- base::Sys.time()
Sys.time <- function() now
auth <- c(userid='match-fixture',token='synthetic')
set_context <- function(mode='stats',custom=NULL)publish_active_league_contexts(auth,list(championships=list(list(id='league',league='competition',ps=mode,custom=custom)),
  leagues=list(list(`_id`='competition',season='source-season'))))
set_context()
ctx <- resource_context(auth,'league','team')
stamp <- function(value)format(value,'%Y-%m-%dT%H:%M:%SZ',tz='UTC')
make_game <- function(id,time,st)list(`_id`=id,h=list(`_id`='home',name='Home club'),
  a=list(`_id`='away',name='Away club'),info=list(date=stamp(time)),st=st)
records <- list(list(`_id`='started',matches=list(make_game('final',now-14400,'F'),make_game('live',now-1800,'live'))),
  list(`_id`='future',matches=list(make_game('future-id',now+36000,'scheduled'))))
rounds <- data.frame(round_id=c('started','future'),round_number=13:14,
  begin_process=stamp(c(now-14400,now+36000)),is_finished=FALSE,
  status=c('running','pending'),partially_played=c(FALSE,TRUE))
# Official calendar card fields: score is independent of goals/player points.
records[[1]]$matches[[1]]$h$score <- 1
records[[1]]$matches[[1]]$a$score <- 0
records[[1]]$matches[[2]]$h$score <- records[[1]]$matches[[2]]$a$score <- 0
records[[1]]$matches[[2]]$info$min <- 14
records[[2]]$matches[[1]]$h$score <- records[[2]]$matches[[1]]$a$score <- 0
games <- league_fixture_matches(records)
attr(rounds,'fixture_calendar') <- list(matches=games,scope=ctx[c('account_id','championship_id','competition_id','season')],
  status='ok',observed_at=now-60,valid_until=as.numeric(now)+300)
# Replay the two December fixtures and the later installment of round 23.
reported_at <- fm_time('2026-12-02T20:10:00Z')
split_games <- list(make_game('first',fm_time('2026-12-02T18:00:00Z'),'F'),
  make_game('second',fm_time('2026-12-02T20:30:00Z'),'Not Started'),
  make_game('later',fm_time('2027-02-07T16:00:00Z'),''))
split_games[[1]]$info$min <- 90L
split_games[[2]]$info$min <- 0L
split_round <- data.frame(round_id='split',round_number=23L,is_finished=FALSE)
attr(split_round,'fixture_calendar') <- list(scope=ctx,status='ok',observed_at=fm_time('2026-12-02T20:06:14Z'),
  matches=league_fixture_matches(list(list(id='split',matches=split_games))))
group <- lineup_current_groups(split_round,ctx,reported_at)$split
stopifnot(identical(group$match_ids,c('first','second')),group$group==1L,group$groups==2L,
  group$changes_at==as.numeric(fm_time('2026-12-02T20:30:00Z')))
attr(split_round,'fixture_calendar')$matches$rows$status[1] <- 'Not Started'
stopifnot(!length(lineup_current_groups(split_round,ctx,reported_at)))
played <- function(side,i){
  list(p=list(`_id`=paste0(side,i),name=paste(side,i),role='delantero'),
    s=list(st=if(i<=11)'st'else'bc',pos=if(i<=11)i else 0L,role='centrocampista',data=list(mins_played=if(i==12L)0L else 90L,goals=0L,
      pass_percentage=NULL,cleansheet=FALSE,irrelevant=list(secret=TRUE)),po=list(
      list(mode='stats',r='delantero',p=20),list(mode='stats',r='centrocampista',p=i-2),
      list(mode='ff',r='centrocampista',p=3.5),list(mode='as',r='delantero',p=6),
      list(mode='as',r='centrocampista',p=2))))
}
raw_game <- function(id,started=FALSE){
  row <- games$rows[games$rows$match_id==id,,drop=FALSE]
  list(`_id`=id,r=list(`_id`=row$round_id),st=if(started)'live'else'F',
    info=list(min=if(started)31L else 90L),uAt=stamp(now-5),
    h=list(id=list(`_id`='home'),score=0,ps=lapply(1:12,function(i)played('Home',i))),
    a=list(id=list(`_id`='away'),score=1,ps=lapply(1:11,function(i)played('Away',i))))
}
calendar_score <- function(i)lineup_fixture_result(games$rows[i,,drop=FALSE],now-60)
stopifnot(calendar_score(1)$score=='1 – 0',calendar_score(1)$final,
  calendar_score(2)$score=='0 – 0',calendar_score(2)$label=='14′',is.null(calendar_score(3)),
  league_fixture_score_check(games$rows,now)==as.numeric(now)+120,
  league_fixture_score_check(games$rows[3,,drop=FALSE],now)==as.numeric(fm_time(games$rows$kickoff[3])),
  is.null(league_fixture_score_check(games$rows[1,,drop=FALSE],now)))
zero <- games$rows[2,,drop=FALSE];zero$status <- '';zero$minute <- '0'
stopifnot(is.null(lineup_fixture_result(zero,now)))
zero$status <- 'First Half'
stopifnot(lineup_fixture_result(zero,now)$score=='0 – 0')
zero$status <- 'scheduled';zero$minute <- '5'
stopifnot(is.null(lineup_fixture_result(zero,now)))
zero$status <- 'Not Started'
stopifnot(is.null(lineup_fixture_result(zero,now)))
zero$status <- 'F';zero$minute <- ''
stopifnot(lineup_fixture_result(zero,now)$final,lineup_fixture_result(zero,now)$score=='0 – 0')
partial_score <- games$rows[2,,drop=FALSE];partial_score$away_score <- ''
stopifnot(is.null(lineup_fixture_result(partial_score,now)),league_fixture_count(-1)=='',
  league_fixture_count(list(0))=='',league_fixture_count('1.5')=='')
fixture <- games$rows[1,,drop=FALSE]
raw <- raw_game('final')
detail <- lineup_match_parse(raw,fixture,now)
custom <- list(stats='ff',media=list(list(media='as',pct=20)))
stopifnot(identical(detail$home[[1]]$statistics,list(mins_played=90L,goals=0L,cleansheet=FALSE)),detail$complete,unname(detail$score[1])==0,detail$minute==90L,detail$source_updated_at==stamp(now-5),
  lineup_match_status(detail,fixture)=='Finished',lineup_match_points(detail$home[[1]],'stats')==-1,
  lineup_match_points(detail$home[[2]],'stats')==0,lineup_match_points(detail$home[[1]],'custom',custom)==4.7,
  is.na(lineup_match_points(detail$home[[1]],'press')),length(detail$home)==12L)
# Half-time response shape: per-mode fantasy points, raw ratings and club totals are independent.
partial_media <- list(stats='ff',media=lapply(c('as','marca','ss','tdj'),function(m)list(media=m,pct=20)))
half <- raw_game('live',TRUE)
half$st <- 'Half-time'
half$h$ps[[1]]$s$po <- list(list(mode='ff',r='centrocampista',p=2.1),
  list(mode='stats',r='centrocampista',p=1))
half$h$ps[[1]]$s$media <- list(ss=6.8)
totals <- function(pass,attempt,pct,foul,corner)lapply(
  list(accurate_pass=pass,total_pass=attempt,possession_percentage=pct,total_fouls=foul,total_corners=corner,
    redcard=0,total_offside=''), function(x)list(fh='0',sh='',total=as.character(x)))
half$h$ts <- totals(272,307,56,2,4)
half$a$ts <- totals(209,244,44,7,5)
parsed <- lineup_match_parse(half,games$rows[2,,drop=FALSE],now)
restored <- fm_worker_decode(jsonlite::fromJSON(fm_worker_json(fm_worker_encode(parsed)),simplifyVector=FALSE))
stopifnot(identical(restored$club_totals,parsed$club_totals),
  !'total_offside'%in%names(restored$club_totals$home), restored$club_totals$home$redcard==0,
  lineup_match_points(restored$home[[1]],'custom',partial_media,TRUE)==2.1,
  is.na(lineup_match_points(restored$home[[1]],'custom',partial_media)))
updated <- half
updated$h$ps[[1]]$s$po[[3]] <- list(mode='as',r='centrocampista',p=5)
updated <- lineup_match_parse(updated,games$rows[2,,drop=FALSE],now+60)
stopifnot(lineup_match_points(lineup_match_newer(parsed,updated)$home[[1]],'custom',partial_media,TRUE)==3.1)
comparison <- as.character(lineup_match_comparison(restored$club_totals,'Home club','Away club'))
stopifnot(all(vapply(c('272/307','209/244','56%','44%','fm-possession-bar'),grepl,logical(1),x=comparison,fixed=TRUE)),
  !grepl('Offsides',comparison,fixed=TRUE))
one_side <- restored$club_totals
one_side$away$possession_percentage <- NULL
stopifnot(!grepl('fm-possession-bar',as.character(lineup_match_comparison(one_side,'Home','Away')),fixed=TRUE))
wrong <- raw;wrong$h$id$`_id` <- 'wrong'
stopifnot(is.null(lineup_match_parse(wrong,fixture,now)))
partial <- raw;partial$a$ps[[1]]$s$po <- NULL
stopifnot(!lineup_match_parse(partial,fixture,now)$complete)
refs <- lineup_match_rounds(rounds,now)
stopifnot(refs$latest$id=='started',refs$next_round$id=='future',
  lineup_match_status(NULL,games$rows[3,,drop=FALSE],now)=='Scheduled')

read_ids <- character();saved_sheet <- NULL;bad_live <- FALSE
fm_worker_saved_resource <- function(handler,args,context){
  stopifnot(identical(args,list(championship_id='league')),identical(context$account_id,ctx$account_id),
    identical(context$scoring_version,ctx$scoring_version))
  switch(handler,get_finished_rounds=rounds,get_lineup_match_details=saved_sheet,stop('Unexpected stored read'))
}
mvp_api_answer <- function(login,url,query,request_answer){
  stopifnot(as.character(jsonlite::toJSON(request_answer))=='{}')
  stopifnot(identical(url,'https://api.futmondo.com/2/match/fetchmatch'),identical(names(query),'matchId'))
  id <- query$matchId
  read_ids <<- c(read_ids,id)
  if(bad_live&&id=='live')return(list(status='unavailable'))
  structure(list(status='ok',answer=list(match=raw_game(id,id=='live'))),observed_at=now-10)
}
get_details <- attr(get_lineup_match_details,'worker_original')
batch <- get_details(auth,'league')
stopifnot(identical(read_ids,c('live','final')),isTRUE(attr(batch,'complete')),
  lineup_match_status(batch$matches$live,games$rows[2,,drop=FALSE])=='Reported match minute · 31′')
saved_sheet <- fm_worker_decode(jsonlite::fromJSON(fm_worker_json(fm_worker_encode(batch)),simplifyVector=FALSE))
stopifnot(isTRUE(all.equal(saved_sheet,batch)))
now <- now+120
bad_live <- TRUE
retry <- get_details(auth,'league')
stopifnot(identical(read_ids,c('live','final','live')),retry$matches$live$refresh_incomplete,
  !isTRUE(attr(retry,'complete')),isTRUE(all.equal(retry$matches$live$observed_at,batch$matches$live$observed_at)),
  isTRUE(all.equal(retry$matches$final,batch$matches$final)))
saved_sheet <- retry
now <- now+6*3600;bad_live <- FALSE;set_context()
updated <- get_details(auth,'league')
stopifnot(setequal(tail(read_ids,2),c('live','final')),isTRUE(attr(updated,'complete')),
  !isTRUE(updated$matches$live$refresh_incomplete))
saved_sheet <- fm_worker_decode(jsonlite::fromJSON(fm_worker_json(fm_worker_encode(updated)),simplifyVector=FALSE))
now <- now-6*3600;set_context()
original_rounds <- rounds
backfill <- league_fixture_matches(list(list(`_id`='started',matches=lapply(1:8,
  function(i)make_game(paste0('backfill-',i),now-10000,'F')))))
attr(rounds,'fixture_calendar')$matches <- backfill
mvp_api_answer <- function(login,url,query,request_answer){
  stopifnot(as.character(jsonlite::toJSON(request_answer))=='{}')
  read_ids <<- c(read_ids,query$matchId)
  list(status='unavailable')
}
read_ids <- character()
saved_sheet <- NULL
saved_sheet <- get_details(auth,'league')
stopifnot(length(read_ids)==6L,length(saved_sheet$attempts)==6L)
now <- now+120
invisible(get_details(auth,'league'))
stopifnot(identical(read_ids[7:8],c('backfill-7','backfill-8')),length(read_ids)==12L)
rounds <- original_rounds
cat('PASS final and in-progress contract, official role/custom arithmetic, zero and missing points, replay and retry\n')

# Open the real Lineup modal with a delayed stored-data read.
fm_worker_configured <- function()TRUE
worker <- fm_worker_account_state(ctx$account_id)
worker$bootstrap_complete <- TRUE;worker$known <- TRUE
worker$account <- list(enabled=TRUE,auth_status='active')
descriptor <- fm_worker_descriptor('get_lineup_match_details',list(championship_id='league'),ctx)
wire <- charToRaw(fm_worker_json(fm_worker_encode(batch)))
compressed <- history_baseline_compress(wire)
record <- list(key=descriptor$resource_key,manifest=list(account_id=ctx$account_id,resource_key=descriptor$resource_key,
  handler=descriptor$handler,context=descriptor$context,version='match-fixture',
  json_bytes=length(wire),parts=1L,sha256=paste0(openssl::sha256(compressed)),
  observed_at=stamp(now-10),checked_at=stamp(now-10),valid_until=stamp(now+100),
  status='ok',completeness='complete'),chunks=list(jsonlite::base64_enc(compressed)))
source_requests <- 0L;db_match_requests <- 0L;held <- NULL
fm_worker_rpc <- function(name,payload,owner=''){
  stopifnot(name=='read')
  if(!descriptor$resource_key%in%names(payload$p_versions))return(promises::promise_resolve(list(account=worker$account)))
  db_match_requests <<- db_match_requests+1L
  promises::promise(function(resolve,reject)held<<-resolve)
}
fm_async_http <- fm_async_read_http <- futmondo_post <- mvp_api_answer <- function(...){
  source_requests <<- source_requests+1L
  stop('Unexpected network acquisition')
}
# Exercise the worker-only fallback and calendar while the interactive source is unavailable.
real_match_store <- lineup_match_store
real_match_fetch <- lineup_match_fetch
lineup_match_store <- function(...)promises::promise_resolve(NULL)
lineup_match_fetch <- function(...)promises::promise_reject(simpleError('Offline fixture'))
# This delayed worker fixture serves only the match sheet. The championship
# lineup reader has its own populated fixture below.
real_factual_read_adapter <- factual_read_adapter
factual_read_adapter <- function(session,handler,...){
  if(handler=='get_round_lineup_snapshot')return(function(...)list(data=NULL))
  real_factual_read_adapter(session,handler,...)
}
# Current round also restores the pitch from its separate saved lineup record.
saved_round_reads <- 0L
fetch_adapter <- async_adapter_fetch
async_adapter_fetch <- function(fn,...) {
  if(identical(fn,'read_saved_round_lineup')){
    saved_round_reads <<- saved_round_reads+1L
    return(promises::promise_resolve(NULL))
  }
  fetch_adapter(fn,...)
}
recent_player_points_source <- function(...)list(history=shiny::reactive(data.frame()),
  status=shiny::reactive(list(pending=0L,remaining=0L,saving=0L,failed=0L)))
lineup_snapshot_store <- function(context,target_round,payload=NULL,owner='')
  promises::promise_resolve(if(is.null(payload))NULL else TRUE)
lineup_fetch_bundle <- function(...)promises::promise_resolve(list(version=1L,roster=list(),official=lineup_empty(),
  rules=list(allowed='4-4-2',multiposition=TRUE,bench_enabled=TRUE,captain_enabled=FALSE),
  source=list(wire=list(strategy='4-4-2',players=list()),locked=list()),
  observed_at=stamp(now),expires_at=stamp(now+60)))
settle <- function(session)for(i in 1:25){later::run_now(0);session$flushReact()}
current_calendar <- shiny::reactiveVal(rounds)
shiny::testServer(lineup_Server,args=list(is_module_active=function()TRUE,login_token=function()auth,
  championship_id=function()'league',user_team_id=function()'team',round_catalog=current_calendar,
  clause_transfers_source=function()list(outgoing_status='ok',outgoing_records=outgoing_clause_empty())),{
  settle(session);before<-draft();stopifnot(!length(history_choices()))
  cards<-xml2::read_html(output$fixtures$html)
  card<-function(id)xml2::xml_text(xml2::xml_find_first(cards,paste0('.//li[@data-match-id="',id,'"]')))
  stopifnot(grepl('1 – 0',card('final')),grepl('Finished',card('final')),
    grepl('0 – 0',card('live')),grepl('14′',card('live')),
    grepl('vs',card('future-id')),grepl('Latest started round',output$fixtures$html),db_match_requests==0L)
  session$setInputs(match_open=list(id='future-id',round='future'));settle(session)
  stopifnot(grepl('Scheduled',output$match_header$html),db_match_requests==0L)
  session$setInputs(match_open=list(id='foreign',round='started'));settle(session)
  stopifnot(match_pick()$row$match_id=='future-id')
  session$setInputs(match_open=list(id='final',round='started'));settle(session)
  stopifnot(is.function(held),is.null(match_detail()$detail),db_match_requests==1L)
  held(list(account=worker$account,resources=list(record),jobs=list(),health=NULL));settle(session)
  stopifnot(grepl('Finished',output$match_header$html),grepl('0 – 1',output$match_header$html),
    grepl('Home 1',output$match_players$html),grepl('Away 1',output$match_players$html),
    grepl('>-1<',output$match_players$html),identical(draft(),before))
  session$setInputs(match_close=1);settle(session)
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(grepl('31′',output$match_header$html),db_match_requests==1L,saved_round_reads==1L,source_requests==0L)
  session$setInputs(view='current',live_round='started');settle(session)
  html<-output$fixtures$html
  stopifnot(is.null(match_pick()),grepl('Current-round matches · Round 13',html),
    grepl('data-match-id="final"',html,fixed=TRUE),!grepl('future-id',html))
  session$setInputs(match_open=list(id='final',round='started'));settle(session)
  stopifnot(grepl('Finished',output$match_header$html),db_match_requests==1L)
  session$setInputs(live_round='future');settle(session)
  html<-output$fixtures$html
  stopifnot(live_round()$id=='started',grepl('Current-round matches · Round 13',html),
    !grepl('future-id',html),source_requests==0L)
  revised<-rounds
  rows<-attr(revised,'fixture_calendar')$matches$rows
  rows$status[rows$match_id=='live']<-'suspended'
  revised$partially_played[1]<-TRUE
  attr(revised,'fixture_calendar')$matches$rows<-rows
  current_calendar(revised);settle(session)
  stopifnot(is.null(live_round()),is.null(match_pick()),is.null(output$fixtures),
    grepl('No round is confirmed in progress',output$current_round$html),
    grepl('role="status"',output$current_round$html,fixed=TRUE))
  # The rescheduled match still belongs to the original fantasy round.
  rows$kickoff[rows$match_id=='final']<-stamp(now-30*86400)
  rows$kickoff[rows$match_id=='live']<-stamp(now+600)
  rows$status[rows$match_id=='live']<-'scheduled'
  attr(revised,'fixture_calendar')$matches$rows<-rows
  current_calendar(revised);settle(session)
  stopifnot(is.null(live_round()))
  now <<- now+601
  stopifnot(!length(lineup_current_groups(revised,ctx,now)))
  rows$status[rows$match_id=='live']<-'First Half'
  attr(revised,'fixture_calendar')$matches$rows<-rows
  stopifnot(!length(lineup_current_groups(revised,ctx,now)))
  attr(revised,'fixture_calendar')$observed_at<-now
  current_calendar(revised);settle(session)
  stopifnot(live_round()$id=='started',grepl('Fixture group 2 of 2',output$current_round$html),
    grepl('data-match-id="live"',output$fixtures$html),!grepl('data-match-id="final"',output$fixtures$html),
    fm_message_text('lineup.current_group',list(round=13,group=2,groups=2),'es-ES')=='Jornada 13 · Grupo de partidos 2 de 2')
  overlap<-revised
  other<-which(rows$match_id=='future-id')
  attr(overlap,'fixture_calendar')$matches$rows$kickoff[other]<-stamp(now-60)
  attr(overlap,'fixture_calendar')$matches$rows$status[other]<-'live'
  current_calendar(overlap);settle(session)
  stopifnot(length(live_rounds())==2L,live_round()$id=='future',grepl('type="radio"',output$current_round$html))
  session$setInputs(live_round='started');settle(session)
  stopifnot(live_round()$id=='started',!grepl('future-id',output$fixtures$html))
  between<-revised
  attr(between,'fixture_calendar')$matches$rows$kickoff[rows$match_id=='final']<-stamp(now-86400)
  attr(between,'fixture_calendar')$matches$rows$kickoff[rows$match_id=='live']<-stamp(now+86400)
  attr(between,'fixture_calendar')$matches$rows$kickoff[other]<-stamp(now+5*86400)
  attr(between,'fixture_calendar')$matches$rows$status[rows$match_id=='live']<-'Not Started'
  current_calendar(between);settle(session)
  stopifnot(identical(live_round()$id,'started'),grepl('data-match-id="live"',output$fixtures$html,fixed=TRUE))
  stopifnot(isTRUE(lineup_current_groups(between,ctx,now)$started$groups==1L),
    !length(lineup_current_groups(between,utils::modifyList(ctx,list(championship_id='other')),now)))
  rows$status[rows$match_id=='live']<-'F'
  attr(revised,'fixture_calendar')$matches$rows<-rows
  current_calendar(revised);settle(session)
  stopifnot(is.null(live_round()),is.null(output$fixtures),source_requests==0L)
  now <<- now-601
})
cat('PASS worker fallback restores durable observations and reuses the rolling sheet across cards\n')

# Open an archived fixture without an editable lineup. Resolve the league settings
# and our round lineup independently, including a fantasy XI player who was a club sub.
clear_league_contexts(ctx$account_id)
set_context('custom',custom)
round_sheet <- list(round_id='started',answer=list(players=list(list(id='Home12')),
  bench=list(players=list(list(id='Away1')))),valid_until=as.numeric(now)+300)
match_data <- batch
match_data$matches$final$home[[2]]$points <- match_data$matches$final$home[[2]]$points[0,]
match_data$matches$final$home[[3]]$statistics <- list(goals=2L,goal_assist=1L,att_pen_goal=1L,
  att_pen_miss=1L,penalty_save=1L,red_card=1L,yellow_card=1L,saves=0L)
match_data$matches$final$home[[1]]$name <- match_data$matches$final$home[[3]]$name
factual_read_adapter <- function(session,handler,...) function(...)list(data=switch(handler,
  get_lineup_match_details=match_data,get_round_lineup_snapshot=round_sheet,NULL))
shiny::testServer(lineup_Server,args=list(is_module_active=function()TRUE,login_token=function()auth,
  championship_id=function()'league',user_team_id=function()'team',round_catalog=function()rounds,
  clause_transfers_source=function()list(outgoing_status='ok',outgoing_records=outgoing_clause_empty())),{
  settle(session)
  open<-function(id){session$setInputs(match_open=list(id=id,round='started'));settle(session)}
  rows<-function()xml2::xml_find_all(xml2::read_html(output$match_players$html),'(//table)[1]/tbody/tr')
  score<-function()xml2::xml_text(xml2::xml_find_all(rows(),'td[2]'))
  control<-function()xml2::xml_attr(xml2::xml_find_first(xml2::read_html(output$match_mode_control$html),
    '(//select)[1]/option[@selected]'),'value')
  open('final')
  stopifnot(control()=='custom',score()[1]=='4.7',score()[2]=='—',
    identical(which(xml2::xml_attr(rows(),'class') %in% 'fm-match-own-xi'),12L),
    grepl('Your bench',output$match_players$html),grepl('Minutes played',output$match_players$html))
  icons<-xml2::xml_find_all(rows()[3],".//*[@class='fm-match-event']")
  stopifnot(length(icons)==7L,all(nzchar(xml2::xml_attr(icons,'aria-label'))),
    any(xml2::xml_text(icons,trim=TRUE)=='⚽×2'),length(xml2::xml_find_all(rows()[1],".//*[@class='fm-match-event']"))==0L)
  seq<-match_pick()$sequence
  session$setInputs(match_mode=list(sequence=seq,value='stats'),match_order=list(sequence=seq,value='high'));settle(session)
  stopifnot(score()[1]=='10',tail(score(),1)=='—',xml2::xml_attr(rows()[1],'class')=='fm-match-own-xi')
  session$setInputs(match_order=list(sequence=seq,value='low'));settle(session)
  stopifnot(score()[1]=='-1',tail(score(),1)=='—')
  open('live')
  stopifnot(control()=='custom',score()[1]=='4.7')
  session$setInputs(match_close=1);settle(session)
  set_context('press');settle(session);open('final')
  stopifnot(control()=='press',all(score()=='—'))
  session$setInputs(match_close=2);settle(session)
})
set_context()
cat('PASS league default, manual sort within clubs, missing scores last, round-specific XI and bench, per-player statistics\n')

round_state <- shiny::reactiveVal(rounds)
factual_read_adapter <- function(...)function(...)list(data=NULL)
shiny::testServer(lineup_Server,args=list(is_module_active=function()TRUE,login_token=function()auth,
  championship_id=function()'league',user_team_id=function()'team',round_catalog=round_state,
  clause_transfers_source=function()list(outgoing_status='ok',outgoing_records=outgoing_clause_empty())),{
  settle(session)
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(grepl('14′',output$match_header$html),grepl('0 – 0',output$match_header$html))
  past<-make_game('previous',now-7*86400,'F');past$h$score<-3L;past$a$score<-1L
  newer<-records;newer[[1]]$matches[[2]]$h$score<-1L;newer[[1]]$matches[[2]]$info$min<-22L
  revised<-dplyr::bind_rows(round_state(),data.frame(round_id='prior',round_number=12L,begin_process=stamp(now-7*86400),is_finished=TRUE))
  calendar<-attr(round_state(),'fixture_calendar');calendar$observed_at<-now
  calendar$matches<-league_fixture_matches(c(newer,list(list(`_id`='prior',matches=list(past)))))
  attr(revised,'fixture_calendar')<-calendar
  round_state(revised);settle(session)
  stopifnot(grepl('22′',output$match_header$html),grepl('1 – 0',output$match_header$html),grepl('Round 12',output$fixture_history_control$html))
  session$setInputs(match_close=1,results_round='prior');settle(session)
  stopifnot(grepl('Past results · Round 12',output$fixtures$html),grepl('3 – 1',output$fixtures$html),source_requests==0L)
})
cat('PASS calendar displays live, final, historical and scoreless fixtures while match detail is unavailable\n')

# Exercise the real on-open HTTP envelope, persistence encoder and UI controls.
lineup_match_store <- real_match_store
lineup_match_fetch <- real_match_fetch
get_sb_url <- function()'https://offline.invalid'
get_sb_key <- function()'synthetic'
reads <- writes <- fetches <- 0L
stored <- NULL
release_match <- NULL
fail_write <- FALSE
fm_async_read_http <- function(url,method,headers,owner,priority,timeout){
  q <- httr::parse_url(url)$query
  stopifnot(method=='GET',q$match_id=='eq.live',q$round_id=='eq.started',
    q$account_id==paste0('eq.',ctx$account_id),q$competition_id=='eq.competition',
    q$season=='eq.source-season',q$championship_id=='eq.league',q$scoring_version==paste0('eq.',ctx$scoring_version))
  reads <<- reads+1L
  rows <- if(is.null(stored))list()else list(list(payload=stored$payload))
  promises::promise_resolve(list(content=charToRaw(fm_worker_json(rows))))
}
fm_async_http <- function(url,method,body,headers,owner,priority,before_dispatch=NULL,timeout=15){
  payload <- jsonlite::fromJSON(body,simplifyVector=FALSE)
  if(startsWith(url,'https://api.futmondo.com/')){
    stopifnot(method=='POST',url=='https://api.futmondo.com/2/match/fetchmatch',
      identical(payload$query,list(matchId='live')),identical(payload$header$token,'synthetic'),
      grepl('"answer":{}',body,fixed=TRUE),priority=='interactive',before_dispatch())
    fetches <<- fetches+1L
    return(promises::promise(function(resolve,reject)release_match<<-function(minute){
      game <- raw_game('live',TRUE);game$info$min <- minute
      resolve(list(content=charToRaw(fm_worker_json(list(answer=list(match=game))))))
    }))
  }
  stopifnot(method=='POST',grepl('/rest/v1/lineup_match_details',url,fixed=TRUE),
    identical(payload$match_id,'live'),isTRUE(payload$complete),!grepl('synthetic',body,fixed=TRUE))
  writes <<- writes+1L
  if(fail_write)return(promises::promise_reject(simpleError('Test write unavailable')))
  stored <<- payload
  promises::promise_resolve(list(content=raw()))
}
shiny::testServer(lineup_Server,args=list(is_module_active=function()TRUE,login_token=function()auth,
  championship_id=function()'league',user_team_id=function()'team',round_catalog=function()rounds,
  clause_transfers_source=function()list(outgoing_status='ok',outgoing_records=outgoing_clause_empty())),{
  settle(session)
  session$setInputs(match_open=list(id='future-id',round='future'));settle(session)
  stopifnot(reads==0L,fetches==0L)
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(fetches==1L,reads==1L,match_busy())
  session$setInputs(match_update=as.double(match_pick()$sequence));settle(session)
  stopifnot(fetches==1L)
  release_match(51L);settle(session)
  stopifnot(!match_busy(),writes==1L,grepl('51′',output$match_header$html),
    grepl('0 – 1',output$match_header$html),grepl('Home 1',output$match_players$html),
    grepl('51′',output$fixtures$html),grepl('Update now',output$match_update_control$html))
  now <<- now+1
  session$setInputs(match_close=1);settle(session)
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(!match_busy(),reads==2L,fetches==1L,checked_match()$minute==51L)
  session$setInputs(match_update=as.double(match_pick()$sequence));settle(session)
  stopifnot(match_busy(),fetches==2L,reads==2L)
  fail_write <<- TRUE
  release_match(55L);settle(session)
  stopifnot(checked_match()$minute==55L,writes==2L,grepl('Retry save',output$match_update_control$html))
  fail_write <<- FALSE
  session$setInputs(match_update=as.double(match_pick()$sequence));settle(session)
  stopifnot(writes==3L,fetches==2L,!isTRUE(attr(checked_match(),'save_failed')))
  session$setInputs(match_update=as.double(match_pick()$sequence));settle(session)
  session$setInputs(match_close=2);settle(session)
  session$setInputs(match_open=list(id='future-id',round='future'));settle(session)
  release_match(57L);settle(session)
  stopifnot(match_pick()$row$match_id=='future-id',is.null(checked_match()),writes==4L,fetches==3L)
  now <<- now+31
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(match_busy(),checked_match()$minute==57L,reads==3L,fetches==4L)
  release_match(58L);settle(session)
  stopifnot(!match_busy(),checked_match()$minute==58L,writes==5L)
  session$setInputs(match_close=3);settle(session)
  legacy<-fm_worker_decode(stored$payload)
  legacy$has_stat_fields<-NULL
  legacy$home[[1]]$statistics<-NULL
  stored$payload <<- fm_worker_encode(legacy)
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(match_busy(),fetches==5L)
  release_match(59L);settle(session)
  stopifnot(writes==6L,isTRUE(fm_worker_decode(stored$payload)$home[[1]]$statistics$goals==0))
  now <<- now+1
  session$setInputs(match_close=4);settle(session)
  session$setInputs(match_open=list(id='live',round='started'));settle(session)
  stopifnot(!match_busy(),fetches==5L,checked_match()$minute==59L)

})
cat('PASS targeted async check, fresh durable replay, forced refresh, duplicate suppression, retry save and late completion\n')

# The split fixture list and editable XI advance independently in the module.
base_time <- now
split_days <- base_time+c(1,3,3.1,6,66)*86400
split_rounds <- data.frame(round_id=c('r14','r15','r23'),round_number=c(14,15,23),
  begin_process=stamp(split_days[c(1,4,2)]),is_finished=FALSE)
split_games <- league_fixture_matches(list(
  list(`_id`='r23',matches=list(make_game('feb',split_days[5],'scheduled'),
    make_game('dec-a',split_days[2],'scheduled'),make_game('dec-b',split_days[3],'scheduled'))),
  list(`_id`='r14',matches=list(make_game('regular-14',split_days[1],'scheduled'))),
  list(`_id`='r15',matches=list(make_game('regular-15',split_days[4],'scheduled')))))
attr(split_rounds,'fixture_calendar') <- list(matches=split_games,status='ok',scope=ctx,
  observed_at=now-60,valid_until=as.numeric(now)+3600)
attr(split_rounds,'fixture_windows') <- lineup_fixture_windows(split_rounds,split_games)
attr(split_rounds,'lineup_active') <- list(target=list(id='r14',number=14,starts_at=split_days[1]))
split_state <- shiny::reactiveVal(split_rounds)
factual_read_adapter <- function(...)function(...)list(data=NULL)
shiny::testServer(lineup_Server,args=list(is_module_active=function()TRUE,login_token=function()auth,
  championship_id=function()'league',user_team_id=function()'team',round_catalog=split_state,
  clause_transfers_source=function()list(outgoing_status='ok',outgoing_records=outgoing_clause_empty())),{
  settle(session)
  html <- output$fixtures$html
  stopifnot(target()$id=='r14',grepl('Upcoming split round',html),grepl('Select a full XI',html),
    grepl('data-match-id="dec-a"',html,fixed=TRUE),grepl('data-match-id="dec-b"',html,fixed=TRUE),
    !grepl('data-match-id="feb"',html,fixed=TRUE))
  updated <- split_state()
  updated$begin_process[updated$round_id=='r14'] <- stamp(now-86400)
  attr(updated,'fixture_calendar')$matches$rows$kickoff[split_games$rows$round_id=='r14'] <- stamp(now-86400)
  attr(updated,'fixture_windows') <- lineup_fixture_windows(updated,attr(updated,'fixture_calendar')$matches)
  attr(updated,'lineup_active') <- list(target=list(id='r23',number=23,starts_at=split_days[2]))
  split_state(updated);settle(session)
  stopifnot(grepl('Next scheduled round 23',output$heading$html),target()$id=='r23',
    !isTRUE(target()$reopened),source_requests==0L)
  event_league <- '504e4f584d8bec9a67000079'
  event_round <- '6a4af7f2ae633549bd0f0471'
  # The replay fixture above already observed membership six hours ahead.
  now <<- base_time+7*3600
  publish_active_league_contexts(auth,list(championships=list(list(id='league',league=event_league,ps='stats')),
    leagues=list(list(`_id`=event_league,season='2025-2026'))))
  updated$round_id[3] <- event_round
  updated$first_kickoff <- updated$begin_process
  updated$first_kickoff[3] <- stamp(now-86400)
  attr(updated,'lineup_active') <- list(target=list(id=event_round,number=23,starts_at=split_days[5]))
  split_state(updated);settle(session)
  heading <- output$heading$html
  stopifnot(isTRUE(target()$reopened),grepl('10:00 Madrid time',heading),grepl('earns 0 points',heading),
    grepl('retain their points',heading),source_requests==0L)
})
cat('PASS Lineup shows two advanced fixtures during the preceding round and changes the full-XI editor only when Futmondo activates their round\n')
