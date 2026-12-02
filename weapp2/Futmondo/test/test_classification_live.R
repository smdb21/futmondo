#!/usr/bin/env Rscript
# Source-derived request/row contracts, synthetic transport/storage, no accounts.
options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source('global.R'))
auth<-c(userid='classification-test',token='synthetic');cid<-'league'
ctx<-resource_context(auth,cid,'a',season='unknown',session_id='live-test')
answer<-list(metadata=list(status='playing'),ranking=lapply(seq_along(c(26,18,15,9,8,6,2,0,0)),function(i)
  list(id=letters[i],name=paste('Team',i),position=i,points=c(26,18,15,9,8,6,2,0,0)[i],live=c(9,7,5,3,1,0,2,4,6)[i],bench=2,starting=11)))
requests<-0L;writes<-list();saved<-list(evidence=list(),complete=TRUE)
classification_saved_ranking_evidence<-function(...)saved
persist_rival_finance_evidence<-function(evidence,context){writes<<-c(writes,evidence);TRUE}
fm_async_read_http<-function(url,method='GET',body=NULL,...){
  stopifnot(identical(url,'https://api.futmondo.com/1/ranking/round'),method=='POST')
  p<-jsonlite::fromJSON(body);stopifnot(p$query$roundNumber%in%c('r12','r13'),identical(p$query$championshipId,cid),identical(p$query$userteamId,'a'))
  stopifnot(grepl('"answer":{}',body,fixed=TRUE))
  requests<<-requests+1L
  response<-if(p$query$roundNumber=='r13')list(metadata=list(status='next'),ranking=list())else answer
  promises::promise_resolve(list(status_code=200L,content=charToRaw(jsonlite::toJSON(list(answer=response),auto_unbox=TRUE,null='null',na='null')),times=c(total=0)))
}
await<-function(p){done<-FALSE;out<-err<-NULL;promises::then(p,function(x){out<<-x;done<<-TRUE},function(e){err<<-e;done<<-TRUE});deadline<-Sys.time()+3;while(!done&&Sys.time()<deadline)later::run_now(.001);stopifnot(done);if(!is.null(err))stop(err);out}
args<-list(login=auth,championship_id=cid,user_team_id='a',round_id='r12',round_number=12)
clear_api_cache();live<-await(async_adapter_fetch('get_classification_round_ranking',args,ctx))
stopifnot(identical(live$rows$points,c(26,18,15,9,8,6,2,0,0)),all(live$rows$score_status=='provisional'),identical(live$rows$players_left,c(9,7,5,3,1,0,2,4,6)),requests==1L,length(writes)==1L)
e<-writes[[1]]
stopifnot(e$evidence_type=='eligibility',e$source_id=='classification:r12',e$payload$kind=='classification_round_ranking',
  length(rival_evidence_rows(list(e),'round_ranking'))==0L,length(rival_evidence_rows(list(e),'team_rounds'))==0L,
  nrow(rival_saved_rounds(list(e)))==0L,nrow(rival_round_ranking_rows(list(round_id='r12',round_number=12,status='playing',ranking=answer$ranking)))==0L)
invisible(await(async_adapter_fetch('get_classification_round_ranking',args,ctx)));stopifnot(requests==1L,length(writes)==1L)
# Fresh persisted source survives a cleared process cache; reopening doesn't save it again.
saved$evidence<-list(e);clear_api_cache();again<-await(async_adapter_fetch('get_classification_round_ranking',args,ctx))
stopifnot(identical(again$rows,live$rows),requests==1L,length(writes)==1L,
  identical(as.numeric(attr(again,'observed_at')),as.numeric(fm_time(e$observed_at))))
# Remaining values survive database-shaped JSON and a cleared process cache.
saved$evidence[[1]]$payload <- jsonlite::fromJSON(jsonlite::toJSON(e$payload,auto_unbox=TRUE,null='null',na='null'))
clear_api_cache();json_reopen<-await(async_adapter_fetch('get_classification_round_ranking',args,ctx))
stopifnot(identical(json_reopen$rows$players_left,live$rows$players_left),requests==1L,length(writes)==1L)
invalid <- answer
bad <- list(NULL,-1,2.5,Inf,TRUE,list(3),'unknown')
for(i in seq_along(bad))invalid$ranking[[i]]$live <- bad[[i]]
stopifnot(all(is.na(classification_ranking_rows(invalid,'r12',12)$players_left[seq_along(bad)])))
missing<-answer;missing$ranking[[1]]$points<-NULL;missing$ranking[[2]]$points<--2
rows<-classification_ranking_rows(missing,'r12',12)
stopifnot(is.na(rows$points[1]),rows$points[2]==-2,rows$points[8]==0)
future_args<-args;future_args$round_id<-'r13';future_args$round_number<-13
future<-await(async_adapter_fetch('get_classification_round_ranking',future_args,ctx))
stopifnot(isTRUE(future$not_started),nrow(future$rows)==0L,length(writes)==1L,requests==2L)
# An explicit page check must beat an otherwise fresh saved ranking.
clicked <- ctx
clicked$refresh_after <- rival_finance_stamp()
answer$ranking[[1]]$points <- 31
clear_api_cache()
updated <- await(async_adapter_fetch('get_classification_round_ranking',args,clicked))
stopifnot(updated$rows$points[1]==31,requests==3L,length(writes)==2L)
saved$evidence <- writes[2]
clear_api_cache()
restored <- await(async_adapter_fetch('get_classification_round_ranking',args,clicked))
stopifnot(restored$rows$points[1]==31,requests==3L,length(writes)==2L)
answer$ranking[[1]]$points <- 26
original_catalog<-get_award_round_catalog;original_metadata<-get_award_round_metadata
get_award_round_catalog<-function(...)list(league_id='competition',current_round_id='r13',current_round_number=13,
  rounds=data.frame(round_id=paste0('r',11:13),round_number=11:13,is_finished=c(TRUE,FALSE,FALSE),status=c('done','next','future')))
get_award_round_metadata<-function(...)list(status='ok',rows=data.frame(round_id=c('r13','r12','r11'),round_number=c(13,12,11),status=c('next','running','closed')))
hydrated<-get_classification_round_catalog(auth,cid)
stopifnot(hydrated$current_round_number==13,hydrated$rounds$status[hydrated$rounds$round_number==12]=='running')
get_award_round_catalog<-original_catalog;get_award_round_metadata<-original_metadata
ledger<-data.frame();attr(ledger,'round_bonus_totals')<-data.frame(round_number=12,bonus_type=c('points','mvp','dreamteam','ranking'),amount=1)
bonus<-classification_bonus_table(data.frame(team_id='a'),live$rows,list(cash_ledgers=list(a=ledger)),c(12,12))
stopifnot(all(is.na(bonus[,c('points_bonus','mvp_bonus','best_xi_bonus','position_bonus')])))
cat('PASS live request/parser: 26/18/15 known answers, missing/negative/zero, one cold and zero warm/reopen HTTP reads, display-only persistence\n')
# Team identity, rather than current rank/order, controls the remaining count.
projection <- data.frame(team_id=c('b','absent','a'))
observed <- data.frame(team_id=c('a','b'),round=12,score_status='provisional',players_left=c(3,0))
calendar <- data.frame(round_number=12,is_finished=FALSE,status='running')
projected <- classification_remaining_table(projection,observed,'12',calendar)
stopifnot(identical(projected$players_left,c(0,NA_real_,3)),
  !'players_left'%in%names(classification_remaining_table(projection,observed,'all',calendar)))
closed <- calendar;closed$is_finished <- TRUE
stopifnot(!'players_left'%in%names(classification_remaining_table(projection,observed,'12',closed)))
final <- observed;final$score_status <- 'final'
stopifnot(!'players_left'%in%names(classification_remaining_table(projection,final,'12',calendar)))
old <- observed;old$players_left <- NULL
stopifnot(all(is.na(classification_remaining_table(projection,old,'12',calendar)$players_left)))
stopifnot(identical(classification_points_cell(72,3),'72 (3)'),
  identical(classification_points_cell(0,0),'0 (0)'),
  identical(classification_points_cell(-2,1),'-2 (1)'),
  identical(classification_points_cell(72),'72'),
  identical(classification_points_cell(NA_real_,3),'-'))
unknown <- as.character(classification_points_cell(72,NA_real_))
stopifnot(grepl('72 (?)',unknown,fixed=TRUE),grepl('players left unavailable',unknown,fixed=TRUE))
cat('PASS remaining-player projection: ID mapping, zero, absent teams/legacy snapshots unknown, hidden for completed rounds and partial ranges\n')

# Delayed catalog/live publications exercise real preset observers and totals.
bind_factual_reads<-function(...)invisible(NULL)
shared_mvp_source<-function(...)reactive(list())
display_finances <- reactiveVal(list())
shared_rival_finance_source<-function(...)display_finances
fail_live<-reactiveVal(FALSE)
catalog<-reactiveVal(list(rounds=data.frame()))
ranking<-reactiveVal(NULL)
history<-reactiveVal(list())
get_classification_round_catalog<-function(...)catalog()
get_classification_round_ranking<-function(login,championship_id,user_team_id,round_id,round_number){
  if(round_number==13)return(list(rows=data.frame(),not_started=TRUE))
  stopifnot(round_id=='r12',round_number==12)
  if(fail_live())stop('Synthetic source unavailable')
  ranking()
}
get_user_team_rounds<-function(...)history()
get_user_team_info<-function(...)list(configuration=list())
get_round_dreamteam<-function(...)list()
teams<-data.frame(teamid=letters[1:9],teamname=paste('Team',1:9),points=100:108)
shiny::testServer(classification_Server,args=list(is_module_active=reactive(TRUE),login_token=reactive(auth),
  championship_id=reactive(cid),user_team_id=reactive('a'),user_teams_RV=reactive(teams)),{
  messages<-list();root<-session$rootScope();root$sendInputMessage<-function(inputId,message)messages[[sub('^.*-','',inputId)]]<<-message
  session$setInputs(classification_view='rounds',round_range_slider=c(1,38))
  stopifnot(is.null(picked_round_RV()))
  catalog(list(current_round_id='r13',current_round_number=13,rounds=data.frame(round_id=paste0('r',11:13),round_number=11:13,is_finished=c(TRUE,FALSE,FALSE),status=c('closed','next','future'))))
  session$flushReact()
  stopifnot(max(round_numbers_RV())==11,is.null(picked_round_RV()))
  session$setInputs(round_range_slider=c(11,11))
  ranking(live);session$flushReact()
  stopifnot(selected_round_RV()==12,max(round_numbers_RV())==12,
    identical(session$returned$refresh_selection(),list(round_id='r12',history=FALSE)))
  session$setInputs(round_range_slider=c(12,12))
  stopifnot(identical(standings_RV()$points,c(26,18,15,9,8,6,2,0,0)),all(is.na(standings_RV()$points_bonus)),
    !grepl('provisional|confirmed|complete round',output$classification_status$html),is.null(picked_round_RV()),
    identical(standings_RV()$players_left,c(9,7,5,3,1,0,2,4,6)),
    grepl('Points (left)',output$classification_table,fixed=TRUE),
    grepl('26 (9)',output$classification_table,fixed=TRUE),
    grepl('6 (0)',output$classification_table,fixed=TRUE),
    !grepl('\"players_left\"',output$classification_table,fixed=TRUE))
  widget <- function()jsonlite::fromJSON(output$classification_table,simplifyVector=FALSE)$x$tag$attribs
  column <- function(id)Filter(function(c)identical(c$id,id),widget()$columns)[[1]]
  stopifnot(identical(column('rounds')$show,FALSE),
    all(vapply(c('points_bonus','mvp_bonus','best_xi_bonus','position_bonus'),function(id)
      identical(column(id)$show,FALSE),logical(1))),
    !grepl('Points and reconstructed bonus totals|Some selected round scores are missing',output$classification_status$html))
  # A settled latest round with genuine zero bonuses must reveal the columns.
  settled <- live;settled$rows$score_status <- 'final'
  settled_ledger <- data.frame();attr(settled_ledger,'round_bonus_totals') <- data.frame(
    round_number=12,bonus_type=c('points','mvp','dreamteam','ranking'),amount=0)
  display_finances(list(cash_ledgers=setNames(rep(list(settled_ledger),9),letters[1:9])))
  ranking(settled);session$flushReact()
  stopifnot(!identical(column('points_bonus')$show,FALSE),
    all(standings_RV()$points_bonus==0),identical(column('rounds')$show,FALSE))
  display_finances(list())
  missing_live <- live;missing_live$rows$points[1] <- NA_real_
  ranking(missing_live);session$flushReact()
  shown <- widget()
  stopifnot(tail(unlist(shown$data$team_name),1)=='Team 1',
    !is.finite(suppressWarnings(as.numeric(tail(unlist(shown$data$points),1)))),
    !is.finite(suppressWarnings(as.numeric(tail(unlist(shown$data$rank),1)))),
    identical(column('rank')$na,'-'),isTRUE(column('rank')$sortNALast),isTRUE(column('points')$sortNALast),
    !grepl('Some selected round scores are missing',output$classification_status$html))
  # Identical scores retain the source positions and only published participants.
  tied <- live
  tied$rows <- tied$rows[1:6,]
  tied$rows$points <- c(43,28,16,14,8,8)
  tied$rows$position <- 1:6
  tied$rows$players_left <- c(8,8,9,10,10,9)
  tied$rows <- tied$rows[c(1:4,6,5),]
  ranking(tied);session$flushReact()
  shown <- widget()$data
  stopifnot(identical(unlist(shown$rank),1:6),identical(as.numeric(unlist(shown$points)),c(43,28,16,14,8,8)),
    grepl("43 (8)",output$classification_table,fixed=TRUE),
    identical(fm_message_text("classification.points_left",language="es-ES"),"Puntos (pendientes)"))
  ranking(live);session$flushReact()
  # Empty history is not permission to call current-only points General.
  session$setInputs(classification_view='partial',round_range_slider=c(11,12))
  stopifnot(!'players_left'%in%names(standings_RV()),!grepl('Points (left)',output$classification_table,fixed=TRUE),identical(standings_RV()$points,as.numeric(100:108)),identical(as.numeric(standings_RV()$rank),as.numeric(9:1)))
  stopifnot(!identical(column('points_bonus')$show,FALSE),!any(vapply(widget()$columns,function(c)identical(c$id,'rounds')&&!identical(c$show,FALSE),logical(1))))
  session$setInputs(round_range_slider=c(11,11));stopifnot(all(is.na(standings_RV()$points)),partial_view_RV())
  # A background publication cannot override a deliberate manual selection.
  history(list(list(round=11,points=7)));session$flushReact()
  stopifnot(partial_view_RV(),standings_RV()$points[standings_RV()$team_id=='a']==7)
  # A same-round history snapshot is replaced, never added to the live value.
  history(list(list(round=11,points=7),list(round=12,points=999)))
  session$setInputs(classification_view='rounds');session$flushReact()
  stopifnot(standings_RV()$points[standings_RV()$team_id=='a']==26,
    sum(round_rows_RV()$team_id=='a'&round_rows_RV()$round==12)==1L)
  history(list(list(round=11,points=7)))
  history(list(list(round=12,points=999)))
  fail_live(TRUE)
  catalog(list(current_round_id='r12',current_round_number=12,rounds=data.frame(round_id=paste0('r',11:13),
    round_number=11:13,is_finished=c(TRUE,FALSE,FALSE),status=c('closed','playing','next'))))
  session$flushReact()
  stopifnot(max(round_numbers_RV())==12,all(is.na(standings_RV()$points)),all(is.na(standings_RV()$players_left)),
    grepl('unavailable',output$classification_status$html,fixed=TRUE))
})
cat('PASS known-live failure retains12/unavailable; active12/future13, delayed Latest convergence, General cumulative100, missing whole-round coverage, manual selection, no live double count\n')

# December 2 opens J23 before J15. Both can have published scores when J15 starts.
schedule <- data.frame(round_id=paste0('r',14:23),round_number=14:23,
  status=c('closed','playing',rep('future',7),'next'),is_finished=c(TRUE,rep(FALSE,9)),
  partially_played=c(rep(FALSE,9),TRUE),
  begin_process=c('2026-11-27T20:00:00Z','2026-12-04T20:00:00Z',rep('',7),'2026-12-02T18:00:00Z'))
catalog(list(rounds=schedule,current_round_id='r15',current_round_number=15))
history(list(list(number=14,points=10,status='closed'),list(number=16,points=0,status='future'),
  list(number=23,points=5,status='running')))
rank_reads <- character()
get_classification_round_ranking <- function(login,championship_id,user_team_id,round_id,round_number){
  rank_reads <<- c(rank_reads,round_id)
  score <- switch(round_id,r15=0,r23=-2,stop('Unplayed round requested'))
  list(round_id=round_id,round_number=round_number,rows=data.frame(team_id='a',team_name='Alpha',
    round=round_number,points=score,score_status=if(round_number==23)'final'else'provisional',players_left=8))
}
shiny::testServer(classification_Server,args=list(is_module_active=reactive(TRUE),login_token=reactive(auth),
  championship_id=reactive(cid),user_team_id=reactive('a'),user_teams_RV=reactive(teams[1,,drop=FALSE])),{
  session$setInputs(classification_view='rounds')
  stopifnot(identical(sort(rank_reads),c('r15','r23')),identical(round_numbers_RV(),c(14,15,23)),
    selected_round_RV()==15,standings_RV()$points==0)
  session$setInputs(round_button=list(number=23,context=round_buttons_context_RV()))
  stopifnot(standings_RV()$points== -2,standings_RV()$players_left==8,
    identical(attr(standings_RV(),'bonus_pending_rounds'),23))
  session$setInputs(classification_view='partial',round_range_slider=c(15,23))
  stopifnot(standings_RV()$points== -2, length(rank_reads)==2L)
})
cat('PASS published J14, J15 and J23 only, two scoped ranking reads, signed partial scores, J23 settlement pending and no navigation reads\n')

evidence <- list(rows=schedule[,c('round_id','round_number','status','is_finished')],
  fixture_matches=list(rows=data.frame(round_id=c('r23','r15','r23'),status=c('F','F',''),
    kickoff=c('2026-12-02T18:00:00Z','2026-12-04T20:00:00Z','2027-02-07T16:00:00Z'))))
attr(evidence,'observed_at') <- fm_time('2026-12-05T00:00:00Z')
december <- award_join_calendar(schedule,evidence)$rounds
attr(evidence,'observed_at') <- fm_time('2027-02-07T16:05:00Z')
february <- award_join_calendar(schedule,evidence)$rounds
stopifnot(identical(classification_round_order(c(15,23),december),c(15,23)),
  identical(classification_round_order(c(15,23),february),c(23,15)))
cat('PASS resumed J23 follows J15 only once the February kickoff is reached in the source observation\n')
