options(futmondo.offline=TRUE)
suppressPackageStartupMessages(library(shiny))
source("global.R")
duel_totals <- function(round) {
  scores <- setNames(vector("list",length(round$teams)),names(round$teams))
  for (pair in round$pairs) {
    ids <- pick_ids(pair)
    values <- duel_result(round,ids[1],ids[2])$total
    for (i in 1:2) scores[[ids[i]]] <- c(scores[[ids[i]]],values[i])
  }
  vapply(scores,mean,numeric(1))
}

duel_standings <- function(rounds) {
  totals <- dplyr::bind_rows(lapply(rounds,function(r) {
    scores <- duel_totals(r)
    data.frame(team=names(scores),name=unname(unlist(r$teams[names(scores)])),points=unname(scores))
  }))
  if (!nrow(totals)) return(data.frame())
  table <- dplyr::summarise(dplyr::group_by(totals,team),name=dplyr::first(name),
    played=sum(is.finite(points)),points=if(any(is.finite(points))) sum(points,na.rm=TRUE) else NA_real_,.groups="drop")
  table$rank <- rank(-table$points,ties.method="min",na.last="keep")
  table[order(table$rank,table$name),]
}

scope <- list(account_id="account",championship_id="league",season="26",competition_id="comp",scoring_version="s")
resource_context <- function(...) scope
league_context_revision <- function() NULL
r <- list(id="r1",number=1L,kickoff="2026-01-01T12:00:00Z",finished=TRUE,teams=list(a="Alpha",b="Beta",c="Gamma"),
  pairs=list(c("b","a"),c("a","c")),squads=list(),scores=list())
add <- function(team,points) {
  ids <- paste0(team,seq_along(points))
  r$squads[[team]] <<- as.list(setNames(paste(team,seq_along(points)),ids))
  for(i in seq_along(ids)) r$scores[[ids[i]]] <<- list(points=points[i],status="final")
}
add("a",c(14,7,-2,-3));add("b",c(10,7,0));add("c",c(1,2,3))
stopifnot(identical(duel_result(r,"a","b")$total,c(1.5,1.5)))
add("a",rep(7,14));add("b",c(rep(8,6),rep(6,8)));add("c",c(rep(8,7),7,rep(6,6)))
stopifnot(identical(duel_totals(r)[["a"]],7.25))
pending <- r
pending$scores$a1 <- NULL
stopifnot(!duel_result(pending,"a","b")$final,duel_result(pending,"b","c")$final)
pending$scores$a1 <- list(status="unscored")
stopifnot(duel_result(pending,"a","b")$final,tail(duel_result(pending,"a","b")$left$id,1)=="a1")
equal <- r
equal$pairs <- list(c("a","b"))
equal$teams <- equal$teams[c("a","b")]
equal$scores <- lapply(equal$scores,function(s) list(points=0,status="final"))
stopifnot(all(duel_standings(list(equal))$rank==1))
proof <- normalize_player_match_observations(list(points=list(list(round=1,points=NULL,st="nc"),
  list(round=2,points=0,st="b"),list(round=3,st="b"),list(round=4,points=NULL,st="bc"))),"p","l")
stopifnot(identical(proof$score_status,c("unscored","unknown","unavailable","unavailable")))
cat("PASS scores, 14-player squads, exact 7.25 average, shared place and unscored evidence\n")
instant <- as.POSIXct("2026-11-25 12:00:00",tz="UTC")
future <- list(rows=data.frame(id="r2",number=2L,kickoff=instant+51*3600),complete=TRUE)
message_html <- function(view) as.character(duel_summary_ui(view,instant))
draw <- list(round_id="r1",number=1L,kickoff=instant,teams=r$teams,pairs=r$pairs)
json_draws <- function(enabled,rounds) as.character(jsonlite::toJSON(list(list(enabled=enabled,rounds=rounds)),
  auto_unbox=TRUE,POSIXt="ISO8601"))
stopifnot(duel_summary_decode("[]")$status=="never",
  duel_summary_decode(json_draws(FALSE,list()))$status=="disabled",
  identical(duel_summary_decode(json_draws(TRUE,list(draw)))$rounds[[1]]$teams,draw$teams),
  inherits(try(duel_summary_decode("{}"),silent=TRUE),"try-error"))
view <- function(status,rounds=list(),team="a",now=instant) {
  duel_summary_view(list(status=status,rounds=rounds),team,future,now)
}
stopifnot(grepl("has not been activated",message_html(view("never"))),
  grepl("is deactivated",message_html(view("disabled"))),
  grepl("2d 03h",message_html(view("enabled"))),
  identical(view("enabled",list(draw))$current$rivals,c("Beta","Gamma")),
  identical(view("enabled",list(draw),"b")$current$rivals,"Alpha"),
  !is.null(view("disabled",list(draw))$current), is.null(view("enabled",list(draw),now=instant-1)$current),
  grepl("did not participate|not in this draw",message_html(view("enabled",list(draw),"absent"))))
# A skipped draw has no opponents. A future draw never displaces a live one.
skip <- list(round_id="r2",pairs=list())
upcoming <- modifyList(draw,list(round_id="r2",kickoff=instant+3600,number=2L))
overlap <- view("enabled",list(draw,upcoming))
before <- view("enabled",list(draw))
opens <- instant+27*3600
stopifnot(is.null(view("enabled",list(skip))$upcoming),isTRUE(view("enabled",list(skip))$complete),
  overlap$current$number==1L,overlap$upcoming$number==2L,isTRUE(overlap$upcoming$published),
  identical(before$upcoming$opens,opens),grepl("1d 03h",message_html(before)),
  grepl("awaiting publication",as.character(duel_summary_ui(before,opens))),
  !grepl("until the round 2 draw",as.character(duel_summary_ui(before,opens))),
  is.null(view("disabled",list(draw))$upcoming),is.null(view("never")$upcoming))
cat("PASS draw opening 24 hours before kickoff, pending publication, overlapping live and future draws and paused games\n")
testServer(function(input,output,session) {
  calls <- new.env()
  calls$reads <- 0L
  calls$writes <- logical()
  calls$summaries <- 0L
  summary_store <- function(scope,owner) {
    calls$summaries <- calls$summaries+1L
    status <- if (!length(calls$writes)) "never" else if (tail(calls$writes,1)) "enabled" else "disabled"
    promises::promise_resolve(list(status=status,rounds=list()))
  }
  store <- function(name,args,owner) {
    if (name == "duel_enable") {
      calls$writes <- c(calls$writes,args$p_enabled)
      return(promises::promise_resolve(list(ok=TRUE)))
    }
    stopifnot(name == "duel_read")
    calls$reads <- calls$reads+1L
    promises::promise_resolve(list(admin=isTRUE(input$admin),enabled=isTRUE(tail(calls$writes,1))))
  }
  duels_Server("game",function() c(userid="account",token="fixture"),function()"league",function()"a",
    reactive(input$tabs),reactive(input$admin),store,summary_store=summary_store)
}, {
  settle <- function() for(i in 1:5) { later::run_now(0); session$flushReact() }
  session$setInputs(tabs="games",admin=TRUE)
  settle()
  stopifnot(calls$reads==0L,calls$summaries==0L)
  session$setInputs(tabs="duels")
  settle()
  stopifnot(calls$reads==1L, output$`game-can_manage`=="TRUE")
  stopifnot(output$`game-section`=="mine",calls$summaries==1L,grepl("has not been activated",output$`game-summary`$html))
  session$setInputs(`game-toggle`=10L)
  settle()
  stopifnot(length(calls$writes)==0L)
  session$setInputs(`game-mode`="admin")
  settle()
  stopifnot(output$`game-section`=="admin", calls$reads==1L)
  session$setInputs(`game-toggle`=1L)
  settle()
  stopifnot(identical(calls$writes,TRUE),calls$reads==2L)
  session$setInputs(`game-toggle`=2L)
  settle()
  stopifnot(identical(calls$writes,c(TRUE,FALSE)),calls$reads==3L,calls$summaries==3L,
    grepl("is deactivated",output$`game-summary`$html))
  session$setInputs(admin=FALSE)
  settle()
  stopifnot(output$`game-can_manage`=="FALSE", output$`game-section`=="mine")
  session$setInputs(`game-mode`="admin")
  settle()
  stopifnot(output$`game-section`=="mine")
  session$setInputs(`game-toggle`=3L)
  settle()
  session$setInputs(tabs="games",admin=TRUE)
  settle()
  session$setInputs(`game-toggle`=4L)
  settle()
  stopifnot(length(calls$writes)==2L,calls$reads==4L)
})
cat("PASS game-only administration, role checks, enable and disable, zero directory reads\n")
if("--browser" %in% commandArgs(TRUE)) {
  app <- shinyApp(fluidPage(fm_language_assets(),includeCSS("www/home.css"),includeScript("www/worker-state.js"),duels_UI("game"),textOutput("reads"),textOutput("summary_reads")),
    function(input,output,session) {
      count <- reactiveVal(0L)
      enabled <- TRUE
      count_summary <- reactiveVal(0L)
      scenario <- sub("^\\?","",isolate(session$clientData$url_search) %||% "")
      kickoff <- Sys.time()+switch(scenario,clock=51*3600+10,window=86400+5,edge=4,-3600)
      fixture_calendar <- data.frame(round_id="next",round_number=2L,is_finished=FALSE,first_kickoff=kickoff)
      attr(fixture_calendar,"fixture_calendar") <- list(status="ok",scope=scope,valid_until=as.numeric(Sys.time())+3600,
        matches=list(rounds=data.frame(round_id="next",complete=TRUE)))
      summary_store <- function(scope,owner) {
        count_summary(isolate(count_summary())+1L)
        live <- draw
        live$kickoff <- if (scenario=="clock") Sys.time()-3600 else kickoff
        promises::promise_resolve(list(status=if (scenario=="never") "never" else if(enabled) "enabled" else "disabled",
          rounds=if (scenario %in% c("never","window")) list() else list(live)))
      }
      store <- function(name,args,owner) {
        if (name=="duel_enable") {
          enabled <<- args$p_enabled
          return(promises::promise_resolve(list(ok=TRUE)))
        }
        stopifnot(name=="duel_read")
        count(isolate(count())+1L)
        past <- r; past$id <- "old"; past$number <- 0L
        selected <- if(isTRUE(args$p_standings))list(r,past) else if(identical(args$p_round,"old"))list(past) else list(r)
        promises::promise_resolve(list(admin=TRUE,enabled=enabled,standings=if(isTRUE(args$p_standings)) list(list(name="Alpha",rank=1,points=14.5,played=2)),rounds=list(list(id="r1",number=1),list(id="old",number=0)),details=selected))
      }
      duels_Server("game",function() c(userid="account",token="fixture"),function()"league",function()"a",
        function()"duels",function()scope,store,calendar=function() fixture_calendar,summary_store=summary_store)
      output$reads <- renderText(count())
      output$summary_reads <- renderText(count_summary())
    })
  runApp(app,port=as.integer(Sys.getenv("DUEL_FIXTURE_PORT","17969")),launch.browser=FALSE)
}
