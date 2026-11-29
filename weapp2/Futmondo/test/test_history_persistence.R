#!/usr/bin/env Rscript
options(futmondo.offline=TRUE)
suppressPackageStartupMessages({source('futmondo_functions.R');source('supabase_connector.R');source('background_runtime.R');source('factual_helpers.R');source('Modules/Notifications_Module.R')})
n<-0L
check<-function(name,code){force(code);n<<-n+1L;cat('PASS',name,'\n')}


check('UTC, SQL and millisecond timestamps agree',{
  t<-fm_time(c('2026-09-01T12:00:00Z','2026-09-01 12:00:00+00:00','2026-09-01T14:00:00+02:00'))
  stopifnot(length(unique(as.numeric(t)))==1L,as.numeric(fm_time(as.numeric(t[1])*1000))==as.numeric(t[1]))
})
check('typed transfer timestamps retain their instant and precision on the database wire',{
  instant <- as.POSIXct('2026-11-01 01:30:04', tz='America/Los_Angeles') + 0.123456
  encoded <- pressroom_transaction_dates(c(instant, as.POSIXct(NA)))
  stopifnot(identical(pressroom_transaction_dates(c('2026-11-01 01:30:04.123456','2026-11-01T01:30:04-08:00','2026-11-01', NA)),
    c('2026-11-01 01:30:04.123456Z','2026-11-01T01:30:04-08:00','2026-11-01T00:00:00Z', NA)))
  stopifnot(endsWith(encoded[1], '.123456Z'), is.na(encoded[2]),
    as.numeric(fm_time(encoded[1])) == as.numeric(instant),
    identical(pressroom_transaction_dates(as.numeric(instant)*1000), encoded[1]))
})
check('history excludes unknown/provisional/future scores and changed scoring before deduplication',{
  old<-supabase_read_all
  supabase_read_all<-function(...)data.frame(championship_id='c',player_id='p',round=c(1,1,1,2,2,3,2),points=c(1,3,9,0,100,50,200),
    score_status=c('final','final','final','final','provisional','final','unknown'),season='2026',
    scoring_version=c('old','new','new','new','new','new','new'),observed_at=c('2026-08-01T00:00:00Z','2026-08-02T00:00:00Z','2026-08-03T00:00:00Z','2026-08-04T00:00:00Z','2026-08-05T00:00:00Z','2026-09-01T00:00:00Z','2026-08-06T00:00:00Z'))
  d<-read_player_match_history('c',as.POSIXct('2026-08-10',tz='UTC'),season='2026',scoring_version='new')
  stopifnot(nrow(d)==2L,identical(d$points,c(9,0)),all(d$is_final),all(d$scoring_version=='new'))
  supabase_read_all<-old
})




check('background status cannot disclose another account failures',{
  .persistence_state$errors<-list(a='failure-a',b='failure-b')
  .persistence_state$queue<-list(list(owner='a'),list(owner='b'))
  stopifnot(background_sync_status('a')$error=='failure-a',background_sync_status('a')$pending==1,
    is.null(background_sync_status('c')$error),background_sync_status('c')$pending==0)
  .persistence_state$queue<-list();.persistence_state$errors<-list()
})
check('league rules preserve activated roles, optional bench and configured weights',{
  rules<-normalize_league_rules(list(configuration=list(cpt=TRUE)),
    list(multiposition=TRUE,bench=list(config=list(enabled=TRUE,mode='automatic')),
      custom=list(media=list(list(pct=80),list(pct=70)))))
  stopifnot(rules$multiposition,rules$captain_multiplier==2,rules$bench_size==4,
    rules$scoring$media[[1]]$pct==80,!rules$verified,!rules$solvency_verified)
})


check('unknown commitments and stale snapshots cannot authorize spending',{
  old_info<-get_user_team_info;old_cap<-get_acquisition_capacity;old_lineup<-get_lineup_from_team
  get_user_team_info<-function(...)list(budget=1000,withheld=0,maxBid=2000,configuration=list())
  get_lineup_from_team<-function(...)list(multiposition=FALSE)
  get_acquisition_capacity<-function(...)list(status='partial',roster=list(count=15,cap=20),
    outstanding=list(count=NA,total_amount=NA,completeness='partial'))
  clear_api_cache();fin<-get_financial_snapshot(c(token='t',userid='u'),'c','t')
  stopifnot(is.na(fin$spendable_budget),fin$status=='partial')
  fetch<-function(login,fail=FALSE,ttl=300)get_cached_data('stale-finance',{
    if(fail)stop('failure');list(status='ok',spendable_budget=1000)},ttl,context=resource_context(login))
  fetch(c(token='t',userid='u'));stale<-fetch(c(token='t',userid='u'),TRUE,-1)
  stopifnot(stale$status=='partial',is.na(stale$spendable_budget),
    !evaluate_acquisition_preflight(stale,'buy',100)$ok)
  get_user_team_info<-old_info;get_acquisition_capacity<-old_cap;get_lineup_from_team<-old_lineup
})
check('league-specific seasons and ratings never overwrite shared player identity',{
  stopifnot(league_season_context('a',configured='{"a":"2026-27","b":"2026"}')=='2026-27',
    league_season_context('b',configured='{"a":"2026-27","b":"2026"}')=='2026',
    league_season_context('c',configured='{"a":"2026-27"}')=='2025-2026')
  old<-supabase_post;rows<-list()
  supabase_post<-function(table_name,payload,...) {rows[[table_name]]<<-payload;TRUE}
  players<-data.frame(id='p',name='Player',slug='player',role='defensa',role2='delantero',
    primary_role='defensa',status='injured',rating=2,value=1000)
  attr(players,'observed_at')<-Sys.time()
  sync_players_to_supabase(players);log_player_daily_snapshots(players,'a')
  stopifnot(!any(c('role','role2','status','rating')%in%names(rows$players)),
    rows$player_daily_snapshots$championship_id=='a',rows$player_daily_snapshots$role=='defensa')
  supabase_post<-old
})
check('manual acquisition rejects an API ceiling even with cash available',{
  cap<-list(status='ok',roster=list(count=12,cap=20),outstanding=list(count=0),
    funds=list(spendable_budget=1000,api_bid_limit=100))
  stopifnot(!evaluate_acquisition_preflight(cap,'bid',200)$ok,
    evaluate_acquisition_preflight(cap,'bid',50)$ok)
  cap$funds$api_bid_limit<-NA_real_
  stopifnot(!evaluate_acquisition_preflight(cap,'bid',50)$ok)
})
cat(sprintf('HISTORY/PERSISTENCE: %d passed / 0 failed\n',n))
