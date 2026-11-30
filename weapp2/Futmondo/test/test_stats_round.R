options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source("global.R"))
side <- function(prefix) list(ps=lapply(1:13,function(i) list(p=list(`_id`=paste0(prefix,i)),s=list(
  st=if(i<=11) "st" else if(i==12) "b" else "nc",
  data=if(i<=12) list(goals=0L,goal_assist=0L,yellow_card=0L,red_card=0L,att_pen_miss=0L,own_goals=0L,penalty_conceded=0L)))))
m <- list(st="F",h=side("h"),a=side("a"))
m$h$ps[[1]]$s$data <- list(goals=2L,goal_assist=1L,yellow_card=1L,red_card=1L,att_pen_miss=1L,own_goals=1L,penalty_conceded=1L)
m$a$ps[[12]]$s$data$yellow_card <- 2L
for (i in 0:3) {
  obs <- stat_match_counts(m,i)
  stopifnot(obs$complete,sum(obs$players$h1[i+1],obs$players$a12[i+1])==c(2,1,15,7)[i+1],
    obs$players$h13[i+1]==0)
}
m$h$ps[[1]]$s$data$penalty_missed <- 2L
stopifnot(stat_match_counts(m,2)$players$h1[3]==15L)
m$h$ps[[1]]$s$data$penalty_missed <- 1L
stopifnot(stat_match_counts(m,2)$players$h1[3]==13L)
m$h$ps[[1]]$s$data$att_pen_miss <- NULL
stopifnot(stat_match_counts(m,2)$players$h1[3]==13L)
m$h$ps[[1]]$s$data$penalty_missed <- NULL
stopifnot(!stat_match_counts(m,2)$complete,stat_match_counts(m,3)$complete)
m$h$ps[[1]]$s$data$att_pen_miss <- 1L
m$h$ps[[2]]$s$data$goal_assist <- NULL
stopifnot(!stat_match_counts(m,1)$complete,stat_match_counts(m,2)$complete)
booking <- m
booking$h$ps[[1]]$s$data <- list(goals=0L,goal_assist=0L,own_goals=0L,penalty_conceded=0L,
  att_pen_miss=0L,yellow_card=1L,red_card=1L,second_yellow=1L)
stopifnot(stat_match_counts(booking,2)$players$h1[3]==2L)
booking$h$ps[[1]]$s$data$yellow_card <- 2L
stopifnot(stat_match_counts(booking,2)$players$h1[3]==2L)
booking$h$ps[[1]]$s$data$second_yellow <- NULL
stopifnot(stat_match_counts(booking,2)$players$h1[3]==2L)
m$a$ps <- m$a$ps[-1]
stopifnot(is.null(stat_match_counts(m,3)))
cat("PASS weighted own goal, penalties, direct red, two yellows, bench booking, explicit zeroes, missing counts and incomplete teams\n")

ctx <- list(account_id="tester",championship_id="league",season="26",competition_id="comp",scoring_version="s")
id <- "future"
now <- Sys.time()
kickoff <- pick_stamp(now+86400)
calendar <- data.frame(round_id=id,round_number=1L,is_finished=FALSE,partially_played=FALSE,first_kickoff=kickoff)
facts <- list(rows=data.frame(round_id=id,match_id="fixture",kickoff=kickoff),rounds=data.frame(round_id=id,complete=TRUE))
attr(calendar,"fixture_calendar") <- list(status="ok",matches=facts,scope=ctx,valid_until=as.numeric(now+3600))
attr(calendar,"catalog_complete") <- TRUE
snapshot <- function(data) {
  attr(data,"complete") <- TRUE
  attr(data,"snapshot_observed_at") <- pick_stamp(now-5)
  attr(data,"snapshot_valid_until") <- pick_stamp(now+3600)
  data
}
calendar <- snapshot(calendar)
catalog <- snapshot(data.frame(id=letters[1:5],name=c("Ana","Berta","Celia","Diana","Elena"),
  teamId=c("home","away","home","away","home"),role="forward"))
clubs <- snapshot(data.frame(teamId=c("home","away"),team=c("Real Madrid","Barcelona"),logo=""))
reads <- 0L
saved <- function(handler,...) {
  reads <<- reads+1L
  switch(handler,get_championship_players=catalog,get_real_clubs=clubs,stop("Unexpected read"))
}
opened <- NULL
bridge <- function(action,data) {stopifnot(action=="open"); opened <<- data; list(ok=TRUE)}
invisible(stat_worker_calendar(calendar,list(open=TRUE),ctx,saved,bridge))
stopifnot(length(opened$pool)==5,opened$round==id,reads==2)
invisible(stat_worker_calendar(calendar,list(open=FALSE,rounds=list(future=opened)),ctx,saved,bridge))
stopifnot(reads==2)
cat("PASS automatic publication from scoped saved observations, catalog read only when opening\n")

# The rolling lineup window has moved on. One outstanding fixture brings the old
# match back into the same worker lane. A lost database acknowledgement replays
# the saved event projection on the next sweep without another source request.
local({
  e <- new.env(parent=globalenv())
  handler <- attr(get_lineup_match_details,"worker_original")
  environment(handler) <- e
  at <- now-4*86400
  fixture <- list(`_id`="m",st="F",h=list(`_id`="home",name="Home"),a=list(`_id`="away",name="Away"),
    info=list(date=pick_stamp(at)))
  games <- league_fixture_matches(list(list(`_id`="old",matches=list(fixture))))
  old_round <- snapshot(data.frame(round_id="old",round_number=1L,is_finished=TRUE,partially_played=FALSE,
    first_kickoff=pick_stamp(at)))
  attr(old_round,"fixture_calendar") <- list(status="ok",matches=games,scope=ctx,valid_until=as.numeric(now+3600))
  match <- list(`_id`="m",r=list(`_id`="old"),st="F",info=list(min=90),uAt=pick_stamp(now-5))
  for (club in c("h","a")) {
    players <- side(club)$ps
    for(i in seq_along(players)) {
      players[[i]]$p$name <- paste(club,i)
      players[[i]]$s$po <- list(list(mode="stats",r="forward",p=0L))
    }
    match[[club]] <- list(id=list(`_id`=fixture[[club]]$`_id`),score=0,ps=players)
  }
  match$h$ps[[12]]$s$data$red_card <- 1L
  requests <- 0L; records <- list(); prior <- NULL; ack <- FALSE
  e$resource_context <- function(...) ctx
  e$lineup_match_rounds <- function(...) list()
  e$fm_worker_saved_resource <- function(handler,...) switch(handler,get_finished_rounds=old_round,get_lineup_match_details=prior)
  e$fm_worker_stat_round <- function(action,data) {
    if (action=="work") return(list(matches=if(!ack) list(m=list(category=2L,recover=TRUE))))
    stopifnot(action=="record")
    records[[length(records)+1L]] <<- data$matches
    list(ok=ack)
  }
  e$mvp_api_answer <- function(...) {
    requests <<- requests+1L
    structure(list(status="ok",answer=list(match=match)),observed_at=now)
  }
  prior <- handler(NULL,"league")
  prior <- fm_worker_decode(jsonlite::fromJSON(fm_worker_json(fm_worker_encode(prior)),simplifyVector=FALSE))
  prior <- handler(NULL,"league")
  stopifnot(length(records)==2L,requests==1L,records[[2]][[1]]$players$h12[3]==3L,
    isTRUE(records[[2]][[1]]$complete),identical(records[[1]],records[[2]]))
  # A final pre-upgrade snapshot can be past the 48-hour correction window.
  # New scoring requires one source read before the old cards total can be reused.
  prior$matches$m$observed_at <- now-120
  prior$matches$m$game_stats$version <- NULL
  invisible(handler(NULL,"league"))
  stopifnot(requests==2L,length(records)==3L,records[[3]][[1]]$players$h12[3]==3L)
  ack <- TRUE
  invisible(handler(NULL,"league"))
  stopifnot(length(records)==3L,requests==2L)
})
cat("PASS old fixture recovery, lost-acknowledgement replay, no acquisition after settlement\n")

# Exercise navigation with a saved league role before the independent visit is acknowledged.
shiny::testServer(function(input,output,session) {
  selected <- reactiveVal(NULL)
  enrolled <- reactiveVal(NULL)
  calls <- reactiveVal(0L)
  store <- function(name,args,owner) {
    calls(isolate(calls())+1L)
    stopifnot(name=="stat_read", args$p_actor==ctx$account_id, args$p_season==ctx$season)
    value <- if (args$p_league=="new" && is.null(isolate(enrolled()))) list(error="permission")
      else list(admin=args$p_league=="league",enabled=FALSE,required=4L)
    promises::promise_resolve(value)
  }
  acknowledged <- function() enrolled(isolate(selected()))
  game <- stat_round_Server("game",reactive(input$tabs),selected,function()calendar,store,enrolled,acknowledged)
}, {
  flush <- function() { for (i in 1:5) { session$flushReact(); later::run_now(0) }; session$flushReact() }
  rendered <- function(key) as.character(output[[paste0("game-",key)]]$html)
  session$setInputs(tabs="games")
  selected(ctx)
  flush()
  stopifnot(calls()==0L)
  session$setInputs(tabs="stats_round")
  flush()
  stopifnot(calls()==1L,grepl("Game inactive",rendered("summary")),grepl("configuration",rendered("admin_tile")))
  changed <- ctx
  changed$scoring_version <- "updated"
  selected(changed)
  acknowledged()
  flush()
  stopifnot(calls()==1L)
  enrolled(NULL)
  selected(modifyList(ctx,list(championship_id="new")))
  flush()
  stopifnot(calls()==2L,grepl("membership",rendered("summary")),is.null(output[["game-admin_tile"]]))
  acknowledged()
  flush()
  stopifnot(calls()==3L,grepl("Game inactive",rendered("summary")),is.null(output[["game-admin_tile"]]))
  session$setInputs(tabs="games")
  selected(NULL)
  flush()
  session$setInputs(tabs="stats_round")
  flush()
  stopifnot(calls()==3L,grepl("Select a league",rendered("summary")))
})
cat("PASS saved league admin before enrollment, inactive game, fresh membership recovery and scoped read counts\n")

if ("--browser" %in% commandArgs(TRUE)) {
  ui <- fluidPage(fm_language_assets(),includeCSS("www/home.css"),includeScript("www/worker-state.js"),
    stat_round_UI("game"),textOutput("reads"))
  app <- shinyApp(ui,function(input,output,session) {
    count <- reactiveVal(0L); ids <- character(); required <- 4L; enabled <- TRUE
    store <- function(name,args,owner) {
      count(isolate(count())+1L)
      if (name=="stat_change") {
        if (args$p_action=="configure") {
          required <<- args$p_data$required
          enabled <<- args$p_data$enabled
        } else ids <<- union(ids,pick_ids(args$p_data$players))
        return(promises::promise_resolve(list(ok=TRUE)))
      }
      round <- list(id=id,category=if(identical(isolate(session$clientData$url_search),"?cards")) 2L else 0L,number=1L,kickoff=kickoff,required=4L,saved=length(ids),
        mine=as.list(ids),closed=FALSE,reveal=length(ids)==4L,pool=opened$pool,names=list(a="Ana"))
      promises::promise_resolve(list(enabled=enabled,admin=TRUE,required=required,round=round,upcoming=round,
        rounds=list(round),entries=if(round$reveal) list(list(label="Rival",players=list(a=NULL)))))
    }
    stat_round_Server("game",function()"stats_round",function()ctx,function()calendar,store)
    output$reads <- renderText(count())
  })
  runApp(app,host="127.0.0.1",port=as.integer(Sys.getenv("STAT_FIXTURE_PORT","17977")),launch.browser=FALSE)
}
