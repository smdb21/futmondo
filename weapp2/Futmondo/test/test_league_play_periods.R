options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source("global.R"))
league <- "synthetic-league"
ctx <- resource_context(account_id="account",championship_id=league,user_team_id="team",competition_id="competition",
  season="2025-2026",scoring_version="rules")
first <- list(season=ctx$season,effective_at="2026-02-01T12:00:00+00:00",first_round=20L,
  registered_at="2026-02-01T12:03:00+00:00")
now <- fm_time("2026-02-02T10:00:00Z")
stopifnot(is.null(league_restart_input("2026-02-30 10:00:00",20,now)),
  is.null(league_restart_input("2026-02-03 10:00:00",20,now)),
  is.null(league_restart_input("2026-02-01 12:00:00",2.5,now)),
  league_restart_input("2026-02-01 12:00:00",20,now)$first_round==20)
resource <- paste0("pressroom_",league)
original <- history_baseline_scope(resource,ctx)
original_snapshot <- rival_snapshot_id(rival_snapshot_scope(ctx))
old_key <- api_cache_key("get_user_team_rounds:args",context=ctx)
player_key <- api_cache_key("get_player_summary:args",context=ctx)
remember_league_periods(setNames(list(first),league))
stopifnot(is.null(league_play_period("other",ctx$season)),is.null(league_play_period(league,"older")),
  api_cache_key("get_user_team_rounds:args",context=ctx)!=old_key,
  api_cache_key("get_player_summary:args",context=ctx)==player_key,
  !identical(original,history_baseline_scope(resource,ctx)),
  !identical(original_snapshot,rival_snapshot_id(rival_snapshot_scope(ctx))))
cut <- c("2026-02-01T11:59:59.999Z","2026-02-01T13:00:00+01:00","2026-02-01T12:01:00Z")
tx <- data.frame(id=c("old","buy","sell"),created=cut,player_id="p",seller_team_id=c("","","team"),
  buyer_team_id=c("team","team",""),price=c(900,20,5))
selected <- period_dated_rows(tx,first,"created")
stopifnot(identical(selected$id,c("buy","sell")),nrow(tx)==3)
rounds <- list(list(id="r19",number=19,points=80,status="done",negative=FALSE),
  list(id="r20",number=20,points=-3,status="done",negative=FALSE))
source_env <- new.env(parent=globalenv())
source_env$get_cached_data <- function(key,expr,...)force(expr)
source_env$futmondo_post <- function(url,...) {
  records <- if(endsWith(url,"/rounds"))rounds else list(
    list(id="previous",date=cut[1],money=1000,type="budget"),list(id="new",date=cut[2],money=80,type="budget"))
  fm_httr_response(list(content=charToRaw(fm_worker_json(list(answer=records))),status_code=200L,times=list()),url)
}
read_source <- function(handler) {
  fn <- get(handler)
  fn <- attr(fn,"worker_original") %||% fn
  environment(fn) <- source_env
  fn(c(userid="account",token="synthetic"),league,"team")
}
stopifnot(identical(read_source("get_user_team_moneymovements")$id,"new"),
  read_source("get_user_team_rounds")[[1]]$points== -3)
round_evidence <- rival_finance_evidence("account",league,ctx$season,"team_rounds","team",
  list(team_id="team",rounds=rounds),now,competition_id="unknown")
money <- function(id,date,amount) rival_finance_evidence("account",league,ctx$season,"movements",id,
  list(team_id="team",id=id,type="budget",date=date,money=amount),now,competition_id="unknown")
facts <- list(round_evidence,money("old-opening",cut[1],1000),money("new-opening",cut[2],80))
scoped <- period_finance_evidence(facts,first)
stopifnot(length(scoped)==2L,rival_saved_rounds(scoped)$points== -3,length(facts[[1]]$payload$rounds)==2L)
ledger <- build_rival_cash_dataset(data.frame(teamid="team",teamname="Club"),league,facts,
  pressroom=tx,rules=list(initial_budget=999,money_per_point=0,ranking_pool=0,mvp_reward=0,dreamteam_reward=0),
  account_id="account",season=ctx$season,now=now)
stopifnot(ledger$team_finances$estimated_cash==65,tail(ledger$cash_ledgers$team$running_balance,1)==65)
first$opening_cash <- 100
remember_league_periods(setNames(list(first),league))
common <- build_rival_cash_dataset(data.frame(teamid="team",teamname="Club"),league,list(round_evidence),
  pressroom=tx,rules=list(initial_budget=999,money_per_point=0,ranking_pool=0,mvp_reward=0,dreamteam_reward=0),
  account_id="account",season=ctx$season,now=now)
stopifnot(common$team_finances$estimated_cash==85,
  is.null(league_restart_input("2026-02-01 12:00:00",20,now,opening_cash=-1)))

# The normalized store retains each period's compressed baseline across restarts.
attr(tx,"fetch_status") <- "ok"
attr(tx,"observed_at") <- attr(tx,"full_history_at") <- attr(tx,"source_latest_at") <- now
record <- NULL
defer_persistence <- function(fn,args,context,on_complete) {
  stopifnot(args[[1]]=="rival_finance_evidence")
  record <<- args[[2]]
  on_complete(TRUE)
  TRUE
}
stopifnot(persist_completed_history_baseline(resource,tx,ctx))
supabase_get <- function(table,query) {
  stopifnot(table=="rival_finance_evidence_latest",query$source_id==paste0("eq.",record[[1]]$source_id))
  jsonlite::fromJSON(jsonlite::toJSON(record,auto_unbox=TRUE))
}
restored <- read_persisted_history_baseline(resource,ctx)
stopifnot(identical(restored$id,tx$id))
snapshot <- period_mark_snapshot("get_user_team_rounds",ctx,rounds)
second <- first
second$effective_at <- "2026-02-02T01:00:00+00:00"
second$first_round <- 21L
remember_league_periods(setNames(list(second),league))
remember_league_periods(setNames(list(first),league))
stopifnot(!period_snapshot_matches("get_user_team_rounds",ctx,snapshot),
  period_snapshot_matches("get_player_recent_points",ctx,rounds),
  !length(period_team_rounds(rounds,league_play_period(league,ctx$season))))

# Restoring the worker manifest and reading the period concurrently must wait for both.
get_sb_url <- function()"https://db.invalid"
get_sb_key <- function()"synthetic"
rpc_reads <- period_reads <- 0L
fm_async_http <- function(...) {
  rpc_reads <<- rpc_reads+1L
  promises::promise_resolve(list(content=charToRaw('{"jobs":[]}')))
}
fm_async_read_http <- function(...) {
  period_reads <<- period_reads+1L
  promises::promise_resolve(list(content=charToRaw(fm_worker_json(list(second)))))
}
rpc <- function(){
  value <- err <- NULL
  descriptors <- list(list(context=ctx),list(context=ctx))
  promises::then(fm_worker_rpc("read",list(p_descriptors=descriptors)),
    function(result)value<<-result,function(error)err<<-error)
  for(i in seq_len(100L)){later::run_now(0.01);if(!is.null(value)||!is.null(err))break}
  if(!is.null(err))stop(err)
  stopifnot(identical(value$jobs,list()))
}
rpc();rpc()
stopifnot(rpc_reads==2L,period_reads==1L)

# An identical registration is acknowledged, a conflicting duplicate is rejected,
# and a backdated confirmation cannot replace the latest registered restart.
registration <- function(amount){
  row <- list(championship_id=league,season=ctx$season,effective_at=first$effective_at,
    first_round=first$first_round,opening_cash=amount)
  result <- NULL
  promises::then(save_league_restart(row,"synthetic"),function(ok)result<<-ok,function(error)result<<-FALSE)
  for(i in seq_len(100L)){later::run_now(0.01);if(!is.null(result))break}
  result
}
fm_async_http <- function(url,method,...){
  promises::promise_resolve(list(content=if(method=="GET")charToRaw(fm_worker_json(list(first)))else raw()))
}
stopifnot(isTRUE(registration(100)),identical(registration(101),FALSE),
  identical(league_play_period(league,ctx$season)$effective_at,second$effective_at))
allowed <- shiny::reactiveVal(TRUE)
fm_admin_access <- fm_admin_worker_monitor <- function(...)NULL
shared_mvp_source <- function(...)shiny::reactiveVal(list(coverage=data.frame(),loading=FALSE))
league_context_metadata <- function(...)list(complete=TRUE,season=ctx$season,competition_id=ctx$competition_id,
  scoring_version=ctx$scoring_version,payload=list(championship_name="Synthetic league"))
writes <- list()
save_league_restart <- function(row,owner){
  writes[[length(writes)+1L]] <<- row
  promises::promise_resolve(TRUE)
}
shiny::testServer(admin_Server,args=list(is_module_active=function()TRUE,
  login_token=function()c(userid="account",token="synthetic"),championship_id=function()league,
  user_team_id=function()"team",user_teams_RV=function()data.frame(),is_admin=allowed),{
  session$flushReact()
  stopifnot(grepl(second$effective_at,output$active_restart$html,fixed=TRUE))
  session$setInputs(restart_time="2026-02-03 10:00:00",restart_round=22,restart_cash=0,review_restart=1)
  stopifnot(pending_restart()$first_round==22,length(writes)==0L)
  allowed(FALSE)
  session$setInputs(confirm_restart=1)
  stopifnot(length(writes)==0L)
  allowed(TRUE)
  session$setInputs(review_restart=2,confirm_restart=2)
  session$setInputs(confirm_restart=3)
  stopifnot(length(writes)==1L,writes[[1]]$championship_id==league,writes[[1]]$opening_cash==0)
})
cat("PASS two restarts, exact UTC cutoff, late evidence, preserved scores and transfers, 80 - 20 + 5 ledger, scoped durable baseline, stale result rejection\n")
