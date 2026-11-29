options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source("global.R"))
ctx <- resource_context(account_id="viewer",championship_id="league",competition_id="competition",
  user_team_id="new-team",season="season",scoring_version="new-rules")
markers <- lapply(c("2026-02-01T12:00:00+00:00","2026-01-02T12:00:00+00:00"),function(x)list(effective_at=x))
choices <- archive_periods(markers,ctx)
stopifnot(is.null(choices[[2]]$start),choices[[1]]$start==choices[[2]]$end)
row <- function(id,score,value,complete=TRUE)list(team_id=id,team_name=id,points=score,squad_value=value,
  complete_standings=complete,standings_at="2026-01-01T08:00:00Z",spent=15,sales=0)
standings <- archive_standings(list(row("Alpha",-2,40),row("Beta",-2,90)))
stopifnot(identical(standings$winners,"Beta"),
  !length(archive_standings(list(row("Alpha",1,NULL),row("Beta",1,90)))$winners),
  !length(archive_standings(list(row("Alpha",1,10,FALSE)))$winners),
  length(archive_standings(list(row("Alpha",0,10),row("Beta",0,10)))$winners)==2L)

# A changed account team ID and scoring scheme can still read their own original-period ledger.
old <- ctx;old$user_team_id<-"old-team";old$scoring_version<-"old-rules"
cache <- rival_calculation_cache()
calc <- build_rival_cash_dataset(data.frame(teamid="a",teamname="Alpha"),ctx$championship_id,
  rules=list(initial_budget=100,money_per_point=0,ranking_pool=0,mvp_reward=0,dreamteam_reward=0),
  account_id=ctx$account_id,season=ctx$season,cache=cache)
manifest <- rival_snapshot_payload(cache,calc,old)
old_scope <- rival_snapshot_scope(old)
supabase_get <- function(table,query){
  stopifnot(table=="rival_finance_evidence",query$observed_at==paste0("lt.",choices[[2]]$end),
    query$account_id=="eq.viewer")
  record <- data.frame(account_id="viewer",championship_id="league",season="season",competition_id="competition",
    evidence_type="eligibility",source_id=rival_snapshot_id(old_scope),observed_at="2026-01-01T08:00:00Z")
  cbind(record,as.data.frame(manifest[c("kind","encoding","data","sha256","json_bytes")]))
}
args <- unclass(ctx)[c("account_id","championship_id","season","user_team_id","competition_id","scoring_version")]
saved <- do.call(read_rival_calculation_snapshot,c(args,list(summary_only=TRUE,archive=choices[[2]])))
stopifnot(identical(saved$scope$user_team_id,"old-team"),saved$team_finances$estimated_cash==100)

query_ctx <- ctx
query_ctx$period_start <- choices[[1]]$start
query_ctx$period_end <- choices[[1]]$end
query_ctx$archive_offset <- "25"
archive_get_rows <- function(table,query,owner){
  stopifnot(query$championship_id=="eq.league",query$competition_id=="eq.competition",query$season=="eq.season")
  if(table=="market_transactions"){
    stopifnot(query$limit==26L,query$offset==25L,query$transaction_date==paste0("lt.",query_ctx$period_end),
      query$and==paste0("(transaction_date.gte.",query_ctx$period_start,")"))
    rows <- rep(list(list(transaction_date="2026-01-11T12:00:00Z",player=list(name="One"),buyer_team_id="a",
      buyer=list(name="Alpha"),seller_team_id=NULL,price=0)),26L)
  }else{
    stopifnot(query$account_id=="eq.viewer",query$limit==1L,query$observed_at==paste0("lt.",query_ctx$period_end))
    rows <- if(table=="team_lineup_snapshots")list(list(observed_at="2026-01-10T12:00:00Z",
      roster=list(list(name="Earlier",value=45))))else list(list(observed_at="2026-01-11T12:00:00Z",
      roster=list(list(name="Later",value=50))))
  }
  promises::promise_resolve(rows)
}
read_fixture <- function(view){
  query_ctx$archive_view <- view
  result <- NULL
  done <- promises::then(archive_read(query_ctx),function(x)result<<-x)
  for(i in seq_len(12))later::run_now(0)
  result
}
transfers <- read_fixture("league_transfers")
squad <- read_fixture("yourteam")
stopifnot(nrow(transfers$transactions)==25L,transfers$more,all(transfers$transactions$buyer=="Alpha"),
  all(transfers$transactions$seller==""),all(transfers$transactions$price==0),squad$players$player=="Later")

settle <- function(session)for(i in seq_len(12)){later::run_now(0);session$flushReact()}
requests <- character()
pending <- NULL
archive_read <- function(ctx){
  requests <<- c(requests,paste(ctx$archive_view,ctx$period_end))
  if(ctx$archive_view=="results" && ctx$period_end==choices[[1]]$end)
    return(promises::promise(function(resolve,reject)pending<<-resolve))
  result <- switch(ctx$archive_view,results=standings,rivals=list(summary=calc$team_finances,at=markers[[2]]$effective_at),
    yourteam=list(at=markers[[2]]$effective_at,players=data.frame(player="Former player",value=42)),
    league_transfers=list(transactions=data.frame(date=markers[[2]]$effective_at,player="Former player",price=10,buyer="Alpha",seller=""),
      more=identical(ctx$archive_offset,"0")))
  promises::promise_resolve(result)
}
auth <- reactiveVal(c(userid="viewer",token="synthetic"))
cid <- reactiveVal("league")
league_context_metadata <- function(...)list(complete=TRUE,competition_id="competition",season="season",scoring_version="new-rules")
.fm_period_catalogues[["league|season"]] <- markers
shiny::testServer(function(input,output,session){
  archive <- league_archive_server(input,output,session,auth,cid,function()"new-team")
},{
  session$setInputs(tabs="classification")
  settle(session)
  stopifnot(!archive$historical(),length(requests)==0L,grepl("Current period",output$period_selector$html))
  session$setInputs(period_choice=choices[[1]]$id)
  settle(session);stopifnot(archive$historical(),!is.null(pending))
  session$setInputs(period_choice=choices[[2]]$id)
  settle(session)
  stopifnot(grepl("Beta",output$period_archive$html),grepl("Winner",output$period_archive$html))
  pending(archive_standings(list(row("Wrong period",999,120))))
  settle(session);stopifnot(!grepl("Wrong period",output$period_archive$html))
  session$setInputs(tabs="rivals");settle(session)
  stopifnot(grepl("Recorded balance",output$period_archive$html),sum(startsWith(requests,"results "))==2L)
  session$setInputs(tabs="yourteam");settle(session)
  stopifnot(grepl("Former player",output$period_archive$html))
  session$setInputs(tabs="league_transfers");settle(session)
  stopifnot(grepl("Market",output$period_archive$html),grepl("Older transfers",output$period_archive$html))
  session$setInputs(period_next=1);settle(session)
  stopifnot(grepl("Newer transfers",output$period_archive$html),!grepl("Older transfers",output$period_archive$html))
  cid("elsewhere");settle(session)
  stopifnot(!archive$historical())
  cid("league");session$setInputs(period_choice="current");settle(session)
  stopifnot(!archive$historical())
})
roster <- data.frame(id=c("p2","p1"),name=c("Two","One"),value=c(-3,0))
attr(roster,"fetch_status") <- "ok";attr(roster,"observed_at") <- fm_time(markers[[1]]$effective_at)
record <- archive_roster_record(roster,ctx)
stopifnot(record$account_id=="viewer",record$payload$roster[[1]]$name=="One",record$payload$roster[[2]]$value== -3)
attr(roster,"fetch_status") <- "partial"
stopifnot(is.null(archive_roster_record(roster,ctx)))
cat("PASS historical winner, ties, private ledger after ID changes, original and middle periods, shared selector, page navigation, late response isolation and recorded squad\n")
