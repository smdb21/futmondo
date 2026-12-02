#!/usr/bin/env Rscript
options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source("global.R"))
now <- Sys.time()
auth <- c(userid="xi-fixture",token="synthetic")
comp <- "504e4f584d8bec9a67000079"
ctx <- resource_context(auth,"league",competition_id=comp,season="2026",scoring_version="stats")
stamp <- function(x)format(x,"%Y-%m-%dT%H:%M:%SZ",tz="UTC")
games <- league_fixture_matches(list(list(`_id`="round",matches=list(list(`_id`="fixture",st="P",
  h=list(`_id`="home",name="Atlético de Madrid"),a=list(`_id`="away",name="Athletic Club"),
  info=list(date=stamp(now+1800)))))))
fixtures <- games$rows
roster <- data.frame(id=c("f1","f12","f13","a1","who"),teamId=c("home","home","home","away","away"),
  name=c("Angel Garcia 1","Angel Garcia 12","Angel Garcia 13","Angel Garcia 1","unknown"),number=c(1,12,13,1,NA))
args <- list(championship_id="league",manual_only=TRUE)
request <- as.list(fixtures[1,c("match_id","round_id","kickoff")])
rounds <- data.frame(round_id="round")
attr(rounds,"fixture_calendar") <- list(matches=games,status="ok",scope=ctx)
if("--wire" %in% commandArgs(TRUE)){
  cat(as.character(jsonlite::toJSON(list(descriptor=fm_worker_descriptor("get_club_lineups",args,ctx),
    request=request,rounds=fm_worker_encode(rounds),catalog=fm_worker_encode(roster)),auto_unbox=TRUE,na="null",null="null",digits=NA)))
  quit(save="no")
}
coverage <- paste(club_xi_competitions,collapse=",")
stopifnot(all(vapply(club_xi_competitions,function(id)club_xi_supported(id,coverage)=="ready",logical(1))),
  club_xi_supported("52026a62737b88c93700009e",coverage)=="unsupported",
  NROW(club_xi_checkable(list(status="unsupported"),list(),fixtures,now))==0L)
reads <- character()
saved <- function(fn,args,context){
  reads <<- c(reads,fn)
  switch(fn,get_championship_players=roster,get_player_full_profile=list(player=list(id=args$player_id),
    profile=list(name="With Fullname",dob="1999-01-01",number=33)),stop("unexpected read"))
}
checks <- 0
fetch <- function(m,players,clubs){
  checks <<- checks+1
  stopifnot(length(players)==5)
  if(checks==2)stopifnot(players[[5]]$full_name=="With Fullname",clubs$home$team_id==1)
  list(status="confirmed",observed=as.numeric(now),fixture_id=42,players=list(f1="starting",f12="benched",f13="absent"),
    clubs=list(home=list(team_id=1,season_id=77,links=list(f12=112))),unresolved=list("who"))
}
collect <- function(prior=NULL,clock=now,rows=fixtures,check=fetch)
  club_xi_collect(rows,prior,ctx,clock,saved,check,request)
player <- function(id)list(id=id,teamId="home")
badge <- function(f,id="f12",clock=now)club_xi_label(f,player(id),fixtures,clock)
unchecked <- list(status="ready",matches=list())
stopifnot(is.null(badge(unchecked)))
# A database UTC reply and an offset calendar entry can refer to the same fixture.
request$kickoff <- paste0(format(fm_time(fixtures$kickoff) + 3600, "%Y-%m-%dT%H:%M:%S", tz="UTC"), "+01:00")
result <- collect()
stopifnot(identical(reads,"get_championship_players"),checks==1,
  identical(badge(result)$text,"On club bench"),badge(result)$warning,badge(result,"f13")$warning,
  !badge(result,"f1")$warning,!badge(result,"missing")$warning,badge(result,clock=now+1600)$warning)
# The two pitches use the persisted count and deadline; older snapshots retain their existing buttons.
pending <- result
pending$matches$fixture$status <- "pending"
available <- function(feed,holds=list())club_xi_checkable(feed,list(bench=list(player("f12"))),fixtures,now,holds)$available_at
stopifnot(available(pending)==0)
pending$matches$fixture$checks <- 1
pending$matches$fixture$retry_at <- as.numeric(now)+900
stopifnot(available(pending)==as.numeric(now)+900)
pending$matches$fixture$checks <- 2
stopifnot(is.infinite(available(pending)), !length(available(result)))
restore <- function(x)fm_worker_decode(jsonlite::fromJSON(fm_worker_json(fm_worker_encode(x)),simplifyVector=FALSE))
settled <- result
settled$matches$fixture$unresolved <- list()
replayed <- collect(restore(settled),now+90)
stopifnot(isTRUE(all.equal(replayed$matches,settled$matches)),checks==1,length(reads)==1)
replayed <- restore(result)
retry <- collect(replayed,now+181)
stopifnot(checks==2,length(reads)==3,retry$profiles$who$number==33)
outage <- collect(retry,now+365,check=function(...)list(status="unavailable"))
stopifnot(!badge(outage)$warning,identical(outage$matches$fixture$observed,retry$matches$fixture$observed))
future <- fixtures;future$kickoff <- stamp(now+86400)
empty <- collect(result,rows=future)
stopifnot(!length(empty$matches),checks==2)
season <- future[rep(1,380),];season$match_id <- paste0("match",seq_len(nrow(season)))
season$kickoff <- stamp(now+86400+seq_len(nrow(season))*7200)
reads <- character()
elapsed <- system.time(for(i in 1:20)invisible(collect(rows=season)))[["elapsed"]]
stopifnot(!length(reads))
cat(sprintf("PASS verified, unresolved, stale and rescheduled XIs, profile reuse and durable replay. Quiet 380-fixture calendar %.1f ms/pass with zero reads.\n",elapsed*50))

# The 28 November Elche team sheet has separate fantasy and provider IDs.
ids <- c("6a97485245b9f5051107c1e9","607b5df9e292620d106cbb8e")
saved_sheet <- list(teams=list(home="3751",away="atleti"),rows=list(
  `3751`=list(list(id="323286",verdict="starting"),list(id="265995",verdict="starting")),
  atleti=list()))
elche <- list(home_id="51b889b1e401a15f2c0000f0",away_id="away",status="confirmed",
  evidence=as.character(jsonlite::toJSON(saved_sheet,auto_unbox=TRUE)),players=list(),unresolved=as.list(ids))
repair <- function(m)club_xi_restore_links(list(matches=list(game=m)))$matches$game
resolved <- repair(elche)
stopifnot(identical(unname(unlist(resolved$players)),rep("starting",2)),!length(resolved$unresolved),
  identical(repair(resolved),resolved))
saved_sheet$rows[["3751"]][[1]]$verdict <- "benched"
saved_sheet$rows$atleti <- list(list(id="265995",verdict="starting"))
elche$evidence <- as.character(jsonlite::toJSON(saved_sheet,auto_unbox=TRUE))
stopifnot(identical(repair(elche)$players[[ids[1]]],"benched"),is.null(repair(elche)$players[[ids[2]]]))
elche$home_id <- "other"
stopifnot(!length(repair(elche)$players))
cat("PASS Elche provider identity replay, changing verdict, conflicting sides and club isolation\n")
