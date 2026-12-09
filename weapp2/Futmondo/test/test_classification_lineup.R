#!/usr/bin/env Rscript
options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source('global.R'))
n<-0L
check<-function(name,expr){force(expr);n<<-n+1L;cat('PASS',name,'\n')}
player<-function(id,position,changed=FALSE,points=5)list(id=id,name=paste('Player',id),position=position,
  photo=paste0(id,'.png'),teamId='club',team='Fixture Club',logo='club.png',points=points,changed=changed)
raw<-list(strategy='3-6-1',status='done',negative=FALSE,points=-12.5,
  players=list(player('keeper',10),player('incoming',4,TRUE),player('striker',0,points=0),player('lastdef',9,points=-2)),
  bench=list(players=list(player('fourth',3),player('outgoing',1,TRUE),player('first',0,points=NA_real_))))
live_player<-player('unrated',2,points=0)
live_player$rated<-FALSE;live_player$role<-'centrocampista'
live_player$detailedPoints<-list(po=list(list(mode='stats',r='centrocampista',p=99),
  list(mode='press',r='defensa',p=11),list(mode='press',r='centrocampista',p=7,private='discard')),private='discard')
raw$pointSystem<-'press';raw$players<-c(raw$players,list(live_player))
raw$players[[4]]$rated<-TRUE;raw$players[[4]]$customPoints<-8
raw$bench$players[[2]]$customPoints<- -4
raw$bench$players[[1]]$rated<-FALSE;raw$bench$players[[1]]$role<-'delantero'
raw$bench$players[[1]]$detailedPoints<-list(po=list(list(mode='press',r='delantero',p=-4)))
auth<-c(userid='u',token='synthetic-private-token');ctx<-resource_context(auth,'league','a',season=league_season_context('league'))
check('round status and reported totals are distinct from displayed player scores and future fixtures',{
  catalog <- data.frame(round_id=c('parent','late'),round_number=c(2,2.1),
    status=c('closed','next'),is_finished=FALSE,partially_played=c(TRUE,FALSE))
  lineup <- normalize_round_lineup(raw)
  summary <- function(id, catalog, lineup, points=99) {
    htmltools::renderTags(round_lineup_summary_ui(lineup,catalog,id,points))$html
  }
  html <- summary('parent',catalog,lineup)
  stopifnot(grepl('Total round points · -12.5',html,fixed=TRUE),
    grepl('Round finished',html,fixed=TRUE),grepl('A later subround is pending',html,fixed=TRUE))
  html <- summary('parent',catalog[1,,drop=FALSE],lineup)
  stopifnot(grepl('Round finished',html,fixed=TRUE),grepl('Matches still to be played',html,fixed=TRUE))
  catalog$status[2] <- 'running'
  html <- summary('late',catalog,modifyList(lineup,list(points=NA_real_)),0)
  stopifnot(grepl('Round in progress',html,fixed=TRUE),grepl('Total round points · 0',html,fixed=TRUE),
    !grepl('Round finished',html,fixed=TRUE))
  html <- summary('unknown',catalog,modifyList(lineup,list(points=NA_real_,status='')),NA_real_)
  stopifnot(grepl('Total round points unavailable',html,fixed=TRUE),
    grepl('Round status unconfirmed',html,fixed=TRUE))
})
check('unrated pitch and bench points use the official scoring mode and chosen role instead of placeholder zero',{
  clean<-round_lineup_clean_answer(raw)
  stopifnot(clean$pointSystem=='press',round_lineup_player_score(clean$players[[2]],'press')$points==7,
    round_lineup_player_score(clean$bench$players[[3]],'press')$points== -4,
    !grepl('private|discard',jsonlite::toJSON(clean,auto_unbox=TRUE)))
  html<-htmltools::renderTags(round_lineup_pitch_ui(clean))$html
  stopifnot(grepl('title="Provisional points">7\\*</div>',html),grepl('title="Provisional points">-4\\*</div>',html))
  stats<-raw;stats$pointSystem<-'stats'
  stopifnot(grepl('title="Provisional points">99\\*</div>',htmltools::renderTags(round_lineup_pitch_ui(stats))$html))
})
check('position underlines follow pitch slots and only the main bench role, including saved JSON',{
  answer<-raw
  answer$players[[3]]$role<-'defensa';answer$players[[3]]$role2<-'delantero'
  answer$bench$players[[1]]$role<-'defensa';answer$bench$players[[1]]$role2<-'delantero'
  answer$bench$players[[2]]$role<-'centrocampista';answer$bench$players[[2]]$role2<-'defensa'
  position<-function(id)xml2::xml_attr(xml2::xml_find_first(nodes,paste0('//*[@data-player-id="',id,'"]/*[@class="fm-lineup-name"]')),'data-position')
  for(value in list(answer,jsonlite::fromJSON(jsonlite::toJSON(round_lineup_clean_answer(answer),auto_unbox=TRUE),simplifyVector=FALSE))){
    html<-htmltools::renderTags(round_lineup_pitch_ui(value))$html
    nodes<-xml2::read_html(html)
    stopifnot(position('striker')=='FWD',position('incoming')=='MID',position('lastdef')=='DEF',position('keeper')=='GK',
      position('fourth')=='DEF',position('outgoing')=='MID',position('first')=='',
      length(xml2::xml_find_all(nodes,'//*[contains(@class,"fm-lineup-empty")]/*[@data-position!=""]'))==0L,
      length(xml2::xml_find_all(nodes,'//*[@class="fm-lineup-position"]'))==0L,
      xml2::xml_text(xml2::xml_find_first(nodes,'//*[@data-player-id="striker"]//*[@class="fm-lineup-label"]'))=='P.striker',
      xml2::xml_attr(xml2::xml_find_first(nodes,'//*[@data-player-id="outgoing"]/*[@class="fm-lineup-name"]'),'title')=='Main position for substitutions: Midfielder',
      grepl('Substitutes can only cover their main position; secondary positions do not count.',html,fixed=TRUE))
  }
  for(strategy in c('4-3-3','4-6-0')){
    answer$strategy<-strategy
    nodes<-xml2::read_html(htmltools::renderTags(round_lineup_pitch_ui(answer))$html)
    stopifnot(position('incoming')=='MID',position('lastdef')=='DEF',position('keeper')=='GK')
  }
})
check('source crests render beside names on the pitch and bench, including saved JSON',{
  for(answer in list(raw,jsonlite::fromJSON(jsonlite::toJSON(round_lineup_clean_answer(raw),auto_unbox=TRUE),simplifyVector=FALSE))){
    nodes<-xml2::read_html(htmltools::renderTags(round_lineup_pitch_ui(answer))$html)
    crests<-xml2::xml_find_all(nodes,'//*[@class="fm-lineup-name"]/img[@class="fm-lineup-crest"]')
    stopifnot(length(crests)==8L,all(xml2::xml_attr(crests,'src')=='https://static02.mondocore.com/futmondo/img/teams/64/club.png'),
      all(xml2::xml_attr(crests,'alt')=='Fixture Club'),
      length(xml2::xml_find_all(nodes,'//*[@class="fm-lineup-portrait"]/img[@class="fm-lineup-crest"]'))==0L,
      length(xml2::xml_find_all(nodes,'//*[contains(@class,"fm-lineup-empty")]//img[@class="fm-lineup-crest"]'))==0L)
  }
})
check('nested display records and absolute source crest URLs remain compatible',{
  p<-player('nested',0);p$team<-list(id='club',name='Nested Club',logo='club.png');p$logo<-NULL
  clean<-round_lineup_slots(list(p),11L)[[1]]
  html<-htmltools::renderTags(round_lineup_player_ui(clean,index=1))$html
  stopifnot(grepl('/teams/64/club.png',html,fixed=TRUE),grepl('alt="Nested Club"',html,fixed=TRUE))
  p<-player('absolute',0);p$logo<-'https://static02.mondocore.com/futmondo/img/teams/64/club.png'
  html<-htmltools::renderTags(round_lineup_player_ui(p,index=1))$html
  stopifnot(grepl(p$logo,html,fixed=TRUE))
})
check('rated, reasoned zero, provisional zero and unavailable points remain distinct',{
  p<-live_player;p$rated<-TRUE;p$points<- -2
  stopifnot(round_lineup_player_score(p)$points== -2,!round_lineup_player_score(p)$provisional,
    round_lineup_player_score(p,status='running')$provisional)
  p$zeroPointsReason<-'notPlayed';stopifnot(round_lineup_player_score(p)$points==0)
  p<-live_player;p$detailedPoints$po[[3]]$p<-0
  stopifnot(round_lineup_player_score(p)$points==0,round_lineup_player_score(p)$provisional)
  p$detailedPoints<-NULL;stopifnot(is.na(round_lineup_player_score(p)$points))
  p<-live_player;p$role<-'portero';stopifnot(is.na(round_lineup_player_score(p)$points))
  p<-live_player;p$detailedPoints$po[[3]]$p<-NULL;stopifnot(is.na(round_lineup_player_score(p)$points))
  p<-live_player;p$detailedPoints$po[[4]]<-p$detailedPoints$po[[3]]
  stopifnot(is.na(round_lineup_player_score(p)$points))
})
check('custom league scores override raw points for live and past rounds without using other scoring modes',{
  p<-live_player;p$rated<-TRUE;p$points<-0;p$customPoints<-8
  stopifnot(round_lineup_player_score(p,'custom','running')$points==8,
    round_lineup_player_score(p,'custom','running')$provisional,
    round_lineup_player_score(p,'custom','done')$points==8,
    !round_lineup_player_score(p,'custom','done')$provisional,
    round_lineup_player_score(p,'press','done')$points==0)
  p$rated<-FALSE
  stopifnot(round_lineup_player_score(p,'custom','done')$points==8,round_lineup_player_score(p,'custom','done')$provisional)
  for(value in c(0,-4)){
    p$customPoints<-value;stopifnot(round_lineup_player_score(p,'custom')$points==value)
  }
  p$points<-99;p$customPoints<-NULL
  stopifnot(is.na(round_lineup_player_score(p,'custom')$points))
  p$zeroPointsReason<-'notPlayed';stopifnot(round_lineup_player_score(p,'custom')$points==0)
  custom<-raw;custom$pointSystem<-'custom';custom$status<-'running'
  html<-htmltools::renderTags(round_lineup_pitch_ui(custom))$html
  stopifnot(grepl('title="Provisional points">8\\*</div>',html),grepl('title="Provisional points">-4\\*</div>',html))
  custom$status<-'done'
  html<-htmltools::renderTags(round_lineup_pitch_ui(custom))$html
  stopifnot(grepl('title="Round points">8</div>',html),grepl('title="Round points">-4</div>',html))
})
check('official positions retain eleven places, 3-6-1 rows, holes and four ordered bench positions',{
  got<-normalize_round_lineup(raw)
  stopifnot(identical(got$rows,c(1L,6L,3L,1L)),length(got$players)==11L,length(got$bench)==4L,
    got$players[[1]]$id=='striker',is.null(got$players[[2]]),got$players[[5]]$id=='incoming',got$players[[11]]$id=='keeper',
    got$bench[[1]]$id=='first',got$bench[[2]]$id=='outgoing',is.null(got$bench[[3]]),got$bench[[4]]$id=='fourth',
    got$players[[1]]$points==0,got$players[[10]]$points==-2)
  html<-htmltools::renderTags(round_lineup_pitch_ui(raw))$html
  stopifnot(grepl('fm-lineup-in',html),grepl('fm-lineup-out',html),grepl('Empty position',html),
    grepl('https://static01.mondocore.com/futmondo/img/faces/64/incoming.png',html,fixed=TRUE),
    grepl('https://static02.mondocore.com/futmondo/img/teams/64/club.png',html,fixed=TRUE),
    got$players[[5]]$changed,got$bench[[2]]$changed)
})
# Known-answer pitch rows from the twelve formations in the supplied app image.
# Rows below are top-to-bottom (attack through goalkeeper), independent of roles.
check('all twelve official formations preserve their exact pitch rows, including 4-6-0',{
  expected<-list('4-4-2'=c(2L,4L,4L,1L),'4-3-3'=c(3L,3L,4L,1L),
    '4-5-1'=c(1L,5L,4L,1L),'3-4-3'=c(3L,4L,3L,1L),
    '3-5-2'=c(2L,5L,3L,1L),'5-4-1'=c(1L,4L,5L,1L),
    '5-3-2'=c(2L,3L,5L,1L),'3-6-1'=c(1L,6L,3L,1L),
    '4-2-4'=c(4L,2L,4L,1L),'3-3-4'=c(4L,3L,3L,1L),
    '4-6-0'=c(6L,4L,1L),'5-2-3'=c(3L,2L,5L,1L))
  for(strategy in names(expected)){
    answer<-raw;answer$strategy<-strategy
    html<-htmltools::renderTags(round_lineup_pitch_ui(answer))$html
    counts<-regmatches(html,gregexpr('--lineup-count:[0-9]+',html))[[1]]
    counts<-as.integer(sub('--lineup-count:','',counts,fixed=TRUE))
    slots<-regmatches(html,gregexpr('data-slot="[0-9]+"',html))[[1]]
    slots<-as.integer(gsub('[^0-9]','',slots))
    stopifnot(identical(counts,expected[[strategy]]),identical(slots,c(1:11,1:4)),
      normalize_round_lineup(answer)$players[[11]]$id=='keeper',
      normalize_round_lineup(answer)$players[[5]]$id=='incoming',
      normalize_round_lineup(answer)$bench[[2]]$id=='outgoing',
      grepl(paste('Formation',strategy),html,fixed=TRUE))
  }
})
check('empty lineups and zero-sized rows do not invent players; malformed slots fail',{
  blank<-list(strategy='5-5-0',players=list(),bench=list(players=list()))
  got<-normalize_round_lineup(blank)
  stopifnot(length(got$players)==11L,all(vapply(got$players,is.null,logical(1))),
    length(gregexpr('data-slot=',htmltools::renderTags(round_lineup_pitch_ui(blank))$html,fixed=TRUE)[[1]])==15L)
  for(bad in list(list(strategy='4-4-2'),list(strategy='broken',players=list()),
    list(strategy='4-4-2',players=list(player('x',11))),list(strategy='4-4-2',players=list(player('x',0),player('y',0)))))
    stopifnot(inherits(try(normalize_round_lineup(bad),silent=TRUE),'try-error'))
})
check('range endpoints alone define single-round selection and dropdown is removed',{
  stopifnot(classification_single_round(c(9,9))=='9',classification_single_round(c(1,9))=='all',
    classification_single_round(NULL)=='all',classification_single_round(c(NA,NA))=='all',
    !grepl('single_round_select|Inspect one round',htmltools::renderTags(classification_UI('classification'))$html))
})
check('rival evidence retains strategy, exact positions and changes alongside ownership IDs',{
  result<-rival_lineup_evidence(list(answer=raw,team_id='a',round_id='opaque-round',signature='revision'),'u','league',ctx$season)
  stopifnot(length(result)==1L,identical(result[[1]]$payload$raw_lineup,raw),
    'incoming'%in%unlist(result[[1]]$payload$players),'outgoing'%in%unlist(result[[1]]$payload$bench))
})
original_post<-futmondo_post
saved<-list();calls<-0L;db_reads<-0L
supabase_get<-function(table,query){
  db_reads<<-db_reads+1L
  stopifnot(table=='rival_finance_evidence_latest',query$account_id=='eq.u',query$championship_id=='eq.league',
    query$season==paste0('eq.',ctx$season),query$source_id==paste0('eq.',round_lineup_snapshot_id(ctx,'opaque-round')),query$limit==1L)
  if(!length(saved))return(data.frame())
  jsonlite::fromJSON(as.character(jsonlite::toJSON(saved,auto_unbox=TRUE,null='null',na='null',digits=NA)))
}
defer_persistence<-function(fn,args,context,...){
  stopifnot(fn=='supabase_post_direct',args[[1]]=='rival_finance_evidence');saved<<-args[[2]];TRUE
}
futmondo_post<-function(url,...){
  request<-jsonlite::fromJSON(list(...)$body,simplifyVector=FALSE);calls<<-calls+1L
  stopifnot(url=='https://api.futmondo.com/1/userteam/roundlineup',
    identical(request$query,list(championshipId='league',userteamId='a',round='opaque-round')))
  structure(list(status_code=200L,headers=list('Content-Type'='application/json; charset=utf-8'),
    content=charToRaw(jsonlite::toJSON(list(code=API_CODE_OK,answer=raw),auto_unbox=TRUE,null='null',na='null')),url=url),class='response')
}
check('first retrieval uses opaque round ID and persists full success without authentication',{
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round')
  stopifnot(calls==1L,db_reads==1L,length(saved)==1L,saved[[1]]$payload$completeness=='complete',
    saved[[1]]$payload$version==4L,grepl('round-lineup-v4:',saved[[1]]$source_id,fixed=TRUE),
    !grepl('synthetic-private-token',jsonlite::toJSON(saved,auto_unbox=TRUE)),normalize_round_lineup(got$answer)$players[[5]]$id=='incoming')
})
check('memory reuse and persisted JSON reuse avoid repeat API calls after memory clears',{
  got<-get_round_lineup_snapshot(auth,'league','a','opaque-round');stopifnot(calls==1L,db_reads==1L,got$answer$points== -12.5)
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round')
  stopifnot(got$answer$points== -12.5)
  stopifnot(calls==1L,db_reads==2L,isTRUE(got$from_saved),normalize_round_lineup(got$answer)$bench[[2]]$id=='outgoing',
    normalize_round_lineup(got$answer)$players[[5]]$logo=='club.png',
    normalize_round_lineup(got$answer)$players[[5]]$teamId=='club',normalize_round_lineup(got$answer)$players[[5]]$team=='Fixture Club')
  html<-htmltools::renderTags(round_lineup_pitch_ui(got$answer))$html
  stopifnot(grepl('title="Provisional points">7\\*</div>',html),grepl('title="Provisional points">-4\\*</div>',html))
})
check('version-4 custom snapshots render eight points after memory clears with no source request or rewrite',{
  original<-saved
  saved[[1]]$payload$answer$pointSystem<-'custom';saved[[1]]$payload$answer$status<-'running'
  custom_saved<-saved;clear_api_cache()
  got<-get_round_lineup_snapshot(auth,'league','a','opaque-round')
  html<-htmltools::renderTags(round_lineup_pitch_ui(got$answer))$html
  stopifnot(isTRUE(got$from_saved),got$answer$pointSystem=='custom',calls==1L,identical(saved,custom_saved),
    grepl('title="Provisional points">8\\*</div>',html),grepl('title="Provisional points">-4\\*</div>',html))
  saved<-original
})
check('lossy version-2 snapshots are replaced with flat crest fields and reused durably',{
  saved[[1]]$payload$version<-2L
  saved[[1]]$source_id<-sub('round-lineup-v4:','round-lineup-v2:',saved[[1]]$source_id,fixed=TRUE)
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round')
  stopifnot(calls==2L,!isTRUE(got$from_saved),saved[[1]]$payload$version==4L,
    saved[[1]]$payload$answer$players[[1]]$logo=='club.png')
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round')
  stopifnot(calls==2L,isTRUE(got$from_saved),got$answer$players[[1]]$logo=='club.png')
})
check('wrong scope and expired snapshots refetch; failures preserve truthful stale data',{
  original<-saved;saved[[1]]$payload$scope$user_team_id<-'other'
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round');stopifnot(calls==3L,!isTRUE(got$from_saved))
  saved<-original;old<-Sys.time()-600
  saved[[1]]$observed_at<-saved[[1]]$payload$source_observed_at<-rival_finance_stamp(old)
  saved[[1]]$payload$valid_until<-rival_finance_stamp(old+300)
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round');stopifnot(calls==4L)
  saved[[1]]$observed_at<-saved[[1]]$payload$source_observed_at<-rival_finance_stamp(old)
  saved[[1]]$payload$valid_until<-rival_finance_stamp(old+300)
  futmondo_post<-function(...)stop('Connection failed')
  clear_api_cache();got<-get_round_lineup_snapshot(auth,'league','a','opaque-round')
  stopifnot(identical(attr(got,'fetch_status'),'stale'),!is.null(attr(got,'fetch_error')),normalize_round_lineup(got$answer)$players[[11]]$id=='keeper')
})
check('real async adapter replays one database read then one API read and persists only the successful result',{
  clear_api_cache();saved<-list();transport<-character();futmondo_post<-original_post
  get_sb_url<-function()'https://fixture.invalid';get_sb_key<-function()'synthetic-db-key'
  fm_async_http<-function(url,method='GET',body=NULL,headers=character(),...){
    transport<<-c(transport,method)
    response<-if(method=='GET')'[]'else as.character(jsonlite::toJSON(list(code=API_CODE_OK,answer=raw),auto_unbox=TRUE,null='null',na='null'))
    promises::promise_resolve(list(status_code=200L,content=charToRaw(response),times=list(total=0)))
  }
  done<-FALSE;answer<-NULL;failure<-NULL
  promises::then(async_adapter_fetch('get_round_lineup_snapshot',list(auth,'league','a','opaque-round'),ctx),
    function(value){answer<<-value;done<<-TRUE},function(error){failure<<-error;done<<-TRUE})
  deadline<-Sys.time()+5
  while(!done&&Sys.time()<deadline)later::run_now(0.01)
  stopifnot(done,is.null(failure),identical(transport,c('GET','POST')),length(saved)==1L,
    normalize_round_lineup(answer$answer)$players[[5]]$id=='incoming')
})
cat('LINEUP:',n,'passed / 0 failed\n')
