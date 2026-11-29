#!/usr/bin/env Rscript
options(futmondo.offline=TRUE)
suppressPackageStartupMessages(library(shiny))
source("global.R")
auth <- c(userid="member", token="fixture")
ctx <- list(account_id="member", championship_id="league", season="26", competition_id="comp", scoring_version="stats")
resource_context <- function(...) ctx
league_context_revision <- function() NULL
rows <- data.frame(id=paste0("p",1:4), name=c("Alex","Bea","Chen","Diaz"),
  role=c("portero","defensa","centrocampista","3"), role2=c(NA,NA,NA,"delantero"),
  teamId=c("A","A","B","B"), team=c("East","East","West","West"))
attr(rows,"complete") <- TRUE
state <- list(status="ok",data=rows,observed_at=Sys.time(), freshness="fresh")
factual_read_adapter <- function(...) function(...) state
fixture <- data.frame(round_id=c("r1","r2","r3"), round_number=1:3,
  first_kickoff=pick_stamp(Sys.time()+c(-86400,86400,172800)), is_finished=c(TRUE,FALSE,FALSE))
lineup_fixture_view <- function(rounds,target,...) list(complete=TRUE,stale=FALSE,
  rows=data.frame(kickoff=rounds$first_kickoff[rounds$round_id==target$id]))
roles <- pick_catalog(state)$position
stopifnot(identical(roles,c("GK","DEF","MID","MID")))
pool <- setNames(lapply(seq_len(4),function(i) list(name=rows$name[i],position=roles[i],club=rows$teamId[i],club_label=rows$team[i])),rows$id)
stopifnot(pick_positions_valid(pool,c("p1","p2","p3")), !pick_positions_valid(pool,c("p3","p4")),
  !pick_positions_valid(pool,c("p1","unknown")))
unknown_role <- state; unknown_role$data$role[1] <- "unverified"
stopifnot(is.na(pick_catalog(unknown_role)$position[1]))
rule <- function(id,n,count) list(round_id=id,number=n,required=count,locked=n==1L,revision=1L,
  deadline=fixture$first_kickoff[n],clubs=list("A","B"),exclusions=list("p4"),count_override=3L)
members <- lapply(c("member","peer","other"), function(id) list(account=id,label=id,admin=id=="member",
  active=TRUE,joined="2025-01-01T00:00:00Z"))
past <- list(round="r1",players=list("p1","p2","p3"))
scores <- lapply(seq_len(3),function(i)list(round="r1",id=rows$id[i],points=c(8,0,-2)[i],status="final"))
history <- list(rounds=list(rule("r1",1,3)),members=members,scores=scores,
  entries=list(c(past,list(account="member")),c(past,list(account="peer"))))
report <- pick_report(history,fixture)
stopifnot(identical(unname(report$standings$Points),c(6,6,0)),all(report$standings$Rank==c(1,1,3)),
  setequal(report$rounds$r1$winners,c("member","peer")))
missing <- history
missing$scores[[1]]$points <- NULL
stopifnot(!pick_report(missing,fixture)$rounds$r1$final, sum(is.na(pick_report(missing,fixture)$standings$Points))==2)
missing$scores[[1]]$points <- -3
stopifnot(min(pick_report(missing,fixture)$standings$Points)== -5)
state_bad <- state; attr(state_bad$data,"complete") <- FALSE
stopifnot(nrow(pick_catalog(state))==4,is.null(pick_catalog(state_bad)),!pick_count_valid(2.5))
cat("PASS official totals, corrections, ties, missing scores, completeness\n")

# Drive the actual module with a synthetic storage boundary, including in Chromium.
run_game <- function(input, output, session) {
  admin <- !identical(isolate(session$clientData$url_search), "?member")
  default_positions <- FALSE
  rules <- c(history$rounds,list(rule("r2",2,3)))
  entry <- NULL; reads <- reactiveVal(0L); writes <- list()
  store <- function(name,args,owner) {
    if (name=="pick_change") {
      op <- args$p_action
      if (op=="default") default_positions <<- args$p_data$distinct_positions
      if (op=="entry") entry <<- list(players=as.list(args$p_data$players),revision=1L)
      if (op %in% c("draft","publish")) {
        p <- args$p_data; new <- rule(p$round_id,p$number,if(op=="publish") p$expected)
        new$clubs <- as.list(p$clubs); new$exclusions <- as.list(p$exclusions)
        new$distinct_positions <- p$expected_positions; new$count_override <- p$override; rules <<- c(Filter(function(x) x$round_id!=new$round_id,rules),list(new))
      }
      writes[[length(writes)+1L]] <<- list(op=op,data=args$p_data)
      return(promises::promise_resolve(list(ok=TRUE)))
    }
    reads(isolate(reads()) + 1L)
    id <- args$p_round %||% "r2"; r <- Filter(function(x) x$round_id==id, rules)
    current <- if(length(r)) r[[1]] else list()
    value <- c(current[c("round_id","number","required","deadline")],list(admin=admin,locked=id=="r1",default_positions=default_positions,
      distinct_positions=if(id=="r2") TRUE else isTRUE(current$distinct_positions),
      own=if(id=="r2") entry,pool=pool,rounds=rules,members=members,default_count=2L,
      scores=history$scores,entries=history$entries))
    promises::promise_resolve(value)
  }
  output$reads <- renderText(reads())
  game <- picks_Server("game", function() auth,function() "league",function() "team",function() "Manager",
    function() "picks",function() fixture,NULL,store)
}
# The directory reads one compact summary. Home and unrelated pages need no pick reads.
shiny::testServer(function(input, output, session) {
  counts <- new.env()
  counts$reads <- logical()
  store <- function(name, args, owner) {
    if (name == "pick_change") return(promises::promise_resolve(list(ok=TRUE)))
    counts$reads <- c(counts$reads, args$p_home)
    promises::promise_resolve(list())
  }
  game <- picks_Server("game", function() auth, function() "league", function() "team",
    function() "Manager", reactive(input$tabs), function() fixture, NULL, store)
}, {
  visit_page <- function(tab) {
    session$setInputs(tabs=tab)
    for (i in 1:5) { later::run_now(0); session$flushReact() }
  }
  visit_page("login")
  stopifnot(length(counts$reads) == 0L)
  visit_page("games")
  stopifnot(identical(counts$reads, TRUE), grepl("No published round", as.character(game$home()), ignore.case=TRUE))
  visit_page("picks")
  stopifnot(identical(counts$reads, c(TRUE, FALSE)))
  visit_page("login")
  stopifnot(identical(counts$reads, c(TRUE, FALSE)))
})
cat("PASS Home, Games summary and full game read counts\n")

if (identical(Sys.getenv("PICK_BROWSER_FIXTURE"),"true")) {
  shiny::runApp(shinyApp(fluidPage(tags$meta(name="viewport",content="width=device-width, initial-scale=1"),
    tags$style(HTML(fm_theme_css())), includeCSS("www/home.css"), picks_UI("game"),textOutput("reads")),run_game),host="127.0.0.1",port=as.integer(Sys.getenv("PICK_FIXTURE_PORT","17953")),launch.browser=FALSE)
}
