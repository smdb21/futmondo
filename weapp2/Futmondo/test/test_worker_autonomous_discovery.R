options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source('global.R'))
for(expr in parse('worker/helper.R'))if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&
 as.character(expr[[2]])=='fm_worker_discover')eval(expr,.GlobalEnv)
auth<-c(userid='discovery-fixture',token='synthetic')
ctx<-resource_context(auth,'league','mine',competition_id='competition',season='season',scoring_version='score')
champ<-list(id='league',userteam=list(id='mine'))
active<-list(championships=list(champ))
get_active_championships<-function(login)active
get_classification_round_catalog<-function(login,championship_id)list(user_team_id='mine',current_round_id='live',
 rounds=data.frame(round_id=c('closed','live','future'),round_number=1:3,is_finished=c(TRUE,FALSE,FALSE)))
roster<-observed_data(data.frame(id=c('outgoing','stay')),observed_at=Sys.time())
history<-observed_data(data.frame(player_id=c('incoming','outgoing'),buyer_team_id=c('mine','other'),seller_team_id=c('other','mine'),created=c('2026-11-10T00:00:00Z','2026-11-11T00:00:00Z')),observed_at=Sys.time())
get_players_from_team<-function(login,championship_id,user_team_id)roster
get_championship_pressroom<-function(login,championship_id)history
source_calls<-0L
fm_worker_saved_resource<-function(handler,args,context)switch(handler,
 get_active_championships=active,get_classification_round_catalog=get_classification_round_catalog(auth,'league'),
 get_players_from_team=roster,get_championship_pressroom=history,NULL)
# Seed metadata exactly as an authoritative active-league acquisition does.
remember_league_context(list(account_id=ctx$account_id,championship_id=ctx$championship_id,
 competition_id=ctx$competition_id,season=ctx$season,scoring_version=ctx$scoring_version,
 observed_at=rival_finance_stamp(),expires_at=rival_finance_stamp(Sys.time()+300),complete=TRUE,payload=list()))
handlers<-function(plan)vapply(plan,function(d)d$handler,character(1))
league_ctx<-ctx;league_ctx$user_team_id<-''
# An ongoing fixture plus a nearby kickoff is one active group in a split round.
clock <- Sys.time()
match_record <- function(id,status,offset)list(`_id`=id,st=status,h=list(id='home',name='Home'),
 a=list(id='away',name='Away'),info=list(date=rival_finance_stamp(clock+offset)))
calendar <- data.frame(round_id='live',round_number=23L,is_finished=FALSE,begin_process=rival_finance_stamp(clock-5400))
attr(calendar,'fixture_calendar') <- list(status='ok',scope=league_ctx,observed_at=clock,
 matches=league_fixture_matches(list(list(`_id`='live',matches=list(
 match_record('earlier','live',-5400),match_record('upcoming','P',1800))))))
plan <- fm_worker_discover('get_finished_rounds',calendar,league_ctx,auth)
stopifnot(length(plan)==1L,isTRUE(plan[[1]]$live_owned_lineup),plan[[1]]$args$user_team_id=='mine',
 plan[[1]]$args$round_id=='live',plan[[1]]$context$user_team_id=='mine')
outside <- calendar
attr(outside,'fixture_calendar')$matches$rows$kickoff[2] <- rival_finance_stamp(clock+7200)
stopifnot(!length(fm_worker_discover('get_finished_rounds',outside,league_ctx,auth)))
plan<-fm_worker_discover('get_active_championships',active,resource_context(auth),auth)
stopifnot(all(c('get_resolved_league_context','get_notifications','get_notification_unread','get_teams',
 'get_market_players','get_players_from_team','get_user_team_moneymovements','fm_worker_finances')%in%handlers(plan)),
 !anyDuplicated(vapply(plan,function(d)d$resource_key,character(1))),
 !grepl('synthetic',fm_worker_json(plan),fixed=TRUE))
resolved<-fm_worker_discover('get_resolved_league_context',ctx,ctx,auth)
stopifnot(all(vapply(resolved,function(d)identical(d$context$season,'season')&&identical(d$context$scoring_version,'score'),logical(1))))
cat('PASS account enrollment and resolved context create core schedules without browser demand or credentials\n')
plan<-fm_worker_discover('get_teams',data.frame(teamid=c('mine','rival')),league_ctx,auth)
stopifnot(length(plan)==8L,all(c('mine','rival')%in%vapply(plan,function(d)d$args$user_team_id,character(1))))
catalog<-get_classification_round_catalog(auth,'league')
plan<-fm_worker_discover('get_classification_round_catalog',catalog,league_ctx,auth)
stopifnot(length(plan)==5L,!grepl('future',fm_worker_json(plan),fixed=TRUE),
 all(c('get_classification_round_ranking','get_round_dreamteam','get_official_dreamteam_result')%in%handlers(plan)))
rival<-ctx;rival$user_team_id<-'rival'
plan<-fm_worker_discover('get_user_team_rounds',list(),rival,auth)
stopifnot(length(plan)==2L,all(handlers(plan)=='get_round_lineup_snapshot'),
 all(vapply(plan,function(d)d$args$user_team_id=='rival',logical(1))),
 sort(vapply(plan,function(d)d$interval_seconds,integer(1)))==c(300L,86400L))
cat('PASS rival data, historical lineups and award/ranking views are discovered from authoritative team/round identities; future rounds excluded\n')
ordinary_catalog<-catalog
catalog<-list(user_team_id='mine',current_round_id='main',rounds=data.frame(
 round_id=c('main','unplayed','split'),round_number=c(15,16,23),status=c('running','future','running'),
 is_finished=FALSE,partially_played=c(FALSE,FALSE,TRUE)))
for(state in c('running','closed')){
 catalog$rounds$status[3]<-state
 details<-fm_worker_discover('get_classification_round_catalog',catalog,league_ctx,auth)
 ids<-vapply(details,function(d)fm_scalar(d$args$round_id %||% d$args$reference,''),character(1))
 stopifnot(length(details)==4L,setequal(ids,c('main','split')),
  !any(handlers(details)=='get_official_dreamteam_result'),
  all(vapply(details[ids=='split'],function(d)d$interval_seconds==if(state=='running')300L else 86400L,logical(1))))
 original_saved<-fm_worker_saved_resource
 fm_worker_saved_resource<-function(...)catalog
 lineups<-fm_worker_discover('get_user_team_rounds',list(),rival,auth)
 stopifnot(length(lineups)==2L,setequal(vapply(lineups,function(d)d$args$round_id,character(1)),c('main','split')))
 fm_worker_saved_resource<-original_saved
}
catalog$rounds$status[3]<-'running'
catalog$rounds$slow_from<-c(NA,NA,as.numeric(Sys.time())-3600)
catalog$rounds$resume_at<-c(NA,NA,as.numeric(Sys.time())+60*86400)
split_interval<-function(){
 details<-fm_worker_discover('get_classification_round_catalog',catalog,league_ctx,auth)
 ranking<-Filter(function(d)d$handler=='get_classification_round_ranking'&&d$args$round_id=='split',details)
 ranking[[1]]$interval_seconds
}
stopifnot(split_interval()==86400L)
catalog$rounds$status[3]<-'closed';catalog$rounds$resume_at[3]<-as.numeric(Sys.time())-3600
stopifnot(split_interval()==300L)
catalog<-ordinary_catalog
cat('PASS two playing rounds and a closed split phase retain distinct ranking and lineup keys without final awards or intervening queries\n')
players<-data.frame(id=c('p1','p2','p2'))
plan<-fm_worker_discover('get_championship_players',players,league_ctx,auth)
stopifnot(length(plan)==6L,all(vapply(plan,function(d)if(d$handler=='get_player_summary')d$args$user_team_id=='mine'else TRUE,logical(1))),
 !any(handlers(plan)%in%c('get_player_recent_points','get_clause_transfer_summary','get_player_card_history')))
cat('PASS catalog resolves the account team and creates one source summary per player, with no independent derived-view acquisition jobs\n')
plan<-fm_worker_discover('get_championship_pressroom',history,league_ctx,auth)
stopifnot(length(plan)==2L,all(handlers(plan)=='get_player_summary'),
 setequal(vapply(plan,function(d)d$args$player_id,character(1)),c('incoming','outgoing')),
 all(vapply(plan,function(d)d$args$user_team_id=='mine'&&d$interval_seconds==300L,logical(1))))
plan<-fm_worker_discover('get_players_from_team',roster,ctx,auth)
stopifnot(length(plan)==3L,!anyDuplicated(vapply(plan,function(d)d$resource_key,character(1))))
stopifnot(!length(fm_worker_discover('get_players_from_team',roster,rival,auth)))
own_roster <- roster
own_roster$name <- c('Outgoing','Stay')
own_roster$value <- c(75,25)
writes <- list()
save_roster <- function(table,rows,conflict,ignore){
 stopifnot(table=='rival_finance_evidence',ignore)
 writes <<- c(writes,rows)
 TRUE
}
invisible(fm_worker_discover('get_players_from_team',own_roster,ctx,auth,save_roster=save_roster))
invisible(fm_worker_discover('get_players_from_team',own_roster,rival,auth,save_roster=save_roster))
stopifnot(length(writes)==1L,writes[[1]]$account_id==ctx$account_id,
 writes[[1]]$payload$roster[[1]]$name=='Outgoing',
 inherits(try(fm_worker_discover('get_players_from_team',own_roster,ctx,auth,save_roster=function(...)FALSE),silent=TRUE),'try-error'))
cat('PASS roster/history discover incoming and outgoing candidates and do not create redundant rival-team summary scopes\n')

fm_worker_saved_resource<-function(handler,args,context)switch(handler,
 get_active_championships=active,get_players_from_team=roster,get_championship_pressroom=history,
 get_championship_players=data.frame(id=c('p1','p2')),NULL)
plan<-fm_worker_discover('get_championship_players',rbind(players,data.frame(id='new')),league_ctx,auth,league_refresh=TRUE)
stopifnot(length(plan)==3L,all(vapply(plan,function(d)identical(d$context$player_id,'new'),logical(1))))
plan<-fm_worker_discover('get_championship_pressroom',history,league_ctx,auth,league_refresh=TRUE)
stopifnot(length(plan)==2L,all(vapply(plan,function(d)isTRUE(d$transfer_candidate),logical(1))))
cat('PASS explicit refresh limits catalog rediscovery and marks only pending transfer summaries for follow-up
')

for(handler in c('get_active_championships','get_notifications','get_notification_unread')){
 a<-fm_worker_descriptor(handler,list(login=auth),ctx)
 b<-fm_worker_descriptor(handler,list(),resource_context(auth))
 stopifnot(identical(a,b))
 foreign<-ctx;foreign$account_id<-'another-account'
 stopifnot(!identical(a$resource_key,fm_worker_descriptor(handler,list(),foreign)$resource_key))
}
cat('PASS account-only source identities ignore page league context while preserving account isolation\n')

# Missing bootstrap inputs do not start extra source requests or invent jobs.
fm_worker_saved_resource<-function(...)NULL
stopifnot(!length(fm_worker_discover('get_championship_pressroom',history,league_ctx,auth)),
 !length(fm_worker_discover('get_user_team_rounds',list(),rival,auth)))
cat('PASS missing discovery dependencies wait for autonomous schedules without starting another source query\n')

ref<-list(round_id='closed',round_number=1,is_finished=TRUE)
plain<-fm_worker_descriptor('get_official_dreamteam_result',list(championship_id='league',reference=ref),ctx)
hinted<-fm_worker_descriptor('get_official_dreamteam_result',list(championship_id='league',reference=c(ref,list(user_team_id='mine',current_round_number=2,current_round_id='live'))),ctx)
stopifnot(identical(plain,hinted))
cat('PASS completed award queries ignore GUI-only selection hints while retaining authoritative round identity and finality\n')
