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
  teamId=c("A","A","B","B"), team=c("East","East","West","West"),
  logo=c("real-madrid","real-madrid","barcelona","barcelona"))
attr(rows,"complete") <- TRUE
state <- list(status="ok",data=rows,observed_at=Sys.time(), freshness="fresh")
directory <- list(status="ok", data=data.frame(teamId=c("A","B"), team=c("East","West")), freshness="fresh")
factual_read_adapter <- function(session, handler, ...) {
  if (handler == "get_real_clubs") function(...) directory else function(...) {
    snapshot <- state
    if (identical(session$clientData$url_search, "?four")) snapshot$data$role[snapshot$data$id=="p4"] <- "4"
    snapshot
  }
}
fixture <- data.frame(round_id=c("r1","r2","r3"), round_number=1:3,
  first_kickoff=pick_stamp(Sys.time()+c(-86400,86400,172800)), is_finished=c(TRUE,FALSE,FALSE))
attr(fixture,"catalog_complete") <- TRUE
attr(fixture,"fixture_calendar") <- list(status="ok",scope=ctx,valid_until=as.numeric(Sys.time())+3600,
  matches=list(rounds=data.frame(round_id=fixture$round_id,complete=TRUE)))
stopifnot(nrow(pick_future_calendar(fixture,ctx)$rows)==2L,pick_future_calendar(fixture,ctx)$complete,
  !pick_future_calendar(data.frame(),ctx)$complete)
lineup_fixture_view <- function(rounds,target,...) list(complete=TRUE,stale=FALSE,
  rows=data.frame(kickoff=rounds$first_kickoff[rounds$round_id==target$id]))
roles <- pick_catalog(state, directory)$position
stopifnot(identical(roles,c("GK","DEF","MID","MID")))
pool <- setNames(lapply(seq_len(4),function(i) list(name=rows$name[i],position=roles[i],club=rows$teamId[i],club_label=rows$team[i])),rows$id)
stopifnot(pick_positions_valid(pool,c("p1","p2","p3")), !pick_positions_valid(pool,c("p3","p4")),
  !pick_positions_valid(pool,c("p1","unknown")))
unknown_role <- state; unknown_role$data$role[1] <- "unverified"
stopifnot(is.na(pick_catalog(unknown_role, directory)$position[1]))
# A player record may reference a club outside this championship.
orphan <- rows[1,]; orphan$id <- "6866a463588465330dd378d1"; orphan$name <- "Rupérez"
orphan$teamId <- "51fbd40cb53862dd3e00001c"; orphan$team <- NA_character_
state$data <- rbind(rows, orphan); attr(state$data,"complete") <- TRUE
state$data$team[1] <- NA_character_
verified <- pick_catalog(state, directory)
stopifnot(identical(verified$id, rows$id), identical(verified$logo, rows$logo), verified$club_label[1] == "East",
  is.null(pick_catalog(state, list(status="loading"))),
  is.null(pick_catalog(state, list(status="ok", data=transform(directory$data,team=teamId)))))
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
stopifnot(nrow(pick_catalog(state, directory))==4,is.null(pick_catalog(state_bad, directory)),!pick_count_valid(2.5))
cat("PASS official totals, corrections, ties, missing scores, completeness\n")

# Drive the actual module with a synthetic storage boundary, including in Chromium.
run_game <- function(input, output, session) {
  variant <- isolate(session$clientData$url_search)
  admin <- !identical(variant, "?member")
  saved_draft <- reactiveVal("")
  policy <- "owner"
  fixed <- NULL
  policy_revision <- 0L
  default_positions <- FALSE
  league_count <- 2L
  rules <- c(history$rounds,list(rule("r2",2,3)))
  rules[[2]]$distinct_positions <- !identical(variant,"?legacy")
  match_pool <- pool
  city_clubs <- c("Real Madrid","Atlético de Madrid","Getafe","Rayo Vallecano","Barcelona")
  mapped <- lapply(seq_along(city_clubs), function(i) list(name=paste("Madrid fixture",i),
    club=paste0("city",i),club_label=city_clubs[i],position=c("GK","DEF","MID","FWD","GK")[i]))
  match_pool <- c(match_pool, setNames(mapped,paste0("m",seq_along(mapped))))
  if (identical(variant,"?large")) {
    names_by_club <- c(city_clubs, "Alavés","Athletic de Bilbao","Betis","Celta de Vigo","Deportivo de la Coruña",
      "Elche","Espanyol","Levante","Málaga","Osasuna","Racing","Real Sociedad","Sevilla","Valencia","Villarreal")
    match_pool <- setNames(lapply(seq_len(520), function(i) {
      j <- (i-1L) %% length(names_by_club) + 1L
      list(name=paste("Player", i), club=paste0("club",j), club_label=names_by_club[j],
        position=c("GK","DEF","MID","FWD")[((i-1L) %/% 20L) %% 4L + 1L],
        logo=get_team_image_name(names_by_club[j]))
    }), paste0("large",seq_len(520)))
  }
  legacy_pool <- lapply(pool, function(p) { p$position <- NULL; p })
  if (identical(variant,"?legacy")) {
    match_pool <- legacy_pool
    rules[[2]]$required <- 1L
  }
  own_entries <- list(); reads <- reactiveVal(0L); writes <- list()
  store <- function(name,args,owner) {
    if (name=="pick_change") {
      op <- args$p_action
      if (op=="policy") { policy <<- args$p_data$mode; fixed <<- args$p_data$account; policy_revision <<- policy_revision+1L }
      if (op=="default") { default_positions <<- args$p_data$distinct_positions; league_count <<- args$p_data$count }
      if (op=="entry") own_entries[[args$p_data$round_id]] <<- list(players=as.list(args$p_data$players),revision=args$p_data$revision+1L)
      if (op %in% c("draft","publish")) {
        p <- args$p_data; new <- rule(p$round_id,p$number,if(op=="publish") p$expected)
        if (op == "draft") saved_draft(jsonlite::toJSON(p[c("clubs","exclusions")], auto_unbox=FALSE))
        if (op == "publish") new$pool <- p$pool
        new$clubs <- as.list(p$clubs); new$exclusions <- as.list(p$exclusions)
        new$position_mode <- p$position_mode; new$distinct_positions <- p$expected_positions; new$count_override <- p$override; rules <<- c(Filter(function(x) x$round_id!=new$round_id,rules),list(new))
      }
      writes[[length(writes)+1L]] <<- list(op=op,data=args$p_data)
      return(promises::promise_resolve(list(ok=TRUE)))
    }
    reads(isolate(reads()) + 1L)
    id <- args$p_round %||% "r2"; r <- Filter(function(x) x$round_id==id, rules)
    current <- if(length(r)) r[[1]] else list()
    value <- c(current[c("round_id","number","required","deadline")],list(admin=admin,game_policy=policy,policy_revision=policy_revision,fixed_manager=fixed,
      assigned_rounds=if(admin) list("r3"),upcoming=list(id="r2",number=2,required=rules[[2]]$required,
        manager=fixed %||% "member",kickoff=fixture$first_kickoff[2],saved=!is.null(own_entries$r2),
        entries=as.integer(!is.null(own_entries$r2))),locked=id=="r1",default_positions=default_positions,
      distinct_positions=if(id=="r2") !identical(variant,"?legacy") else isTRUE(current$distinct_positions),
      own=own_entries[[id]],pool=if(id=="r2") match_pool else current$pool %||% legacy_pool,rounds=rules,members=members,default_count=league_count,
      scores=history$scores,entries=history$entries))
    promises::promise_resolve(value)
  }
  output$reads <- renderText(reads())
  output$saved_draft <- renderText(saved_draft())
  game <- picks_Server("game", function() auth,function() "league",function() "team",function() "Manager",
    function() "picks",function() fixture,NULL,store)
}
# Capture the real RPC adapter's JSON at an offline transport boundary.
shiny::testServer(function(input, output, session) {
  counts <- new.env()
  counts$reads <- logical()
  counts$visits <- list()
  counts$migrated <- FALSE
  get_sb_url <- function() "https://fixture.invalid"
  get_sb_key <- function() "fixture"
  fm_async_http <- function(url, method, body, ...) {
    stopifnot(identical(method, "POST"))
    args <- jsonlite::fromJSON(body, simplifyVector=FALSE)
    if (identical(url, "https://fixture.invalid/rest/v1/rpc/pick_change")) {
      counts$visits <- c(counts$visits, list(args))
      if (!counts$migrated) return(promises::promise_reject(simpleError("PGRST202")))
      response <- '{"ok":true}'
    } else {
      stopifnot(identical(url, "https://fixture.invalid/rest/v1/rpc/pick_read"))
      counts$reads <- c(counts$reads, args$p_home)
      counts$last_read <- args
      response <- '{"admin":true,"default_count":1}'
    }
    promises::promise_resolve(list(content=charToRaw(response)))
  }
  rpc <- pick_rpc
  environment(rpc) <- environment()
  store <- function(...) withr::with_options(list(futmondo.offline=FALSE), rpc(...))
  game <- picks_Server("game", function() auth, function() "league", function() "team",
    function() "Manager", reactive(input$tabs), function() fixture, NULL, store)
}, {
  flush <- function() {
    for (i in 1:8) { session$flushReact(); later::run_now(0) }
    session$flushReact()
  }
  session$setInputs(tabs="login"); flush()
  stopifnot(length(counts$reads) == 0L)
  session$setInputs(tabs="picks", `game-retry`=1L); flush()
  stopifnot(length(counts$visits)==2L, length(counts$reads)==0L,
    isTRUE(grepl("Game membership could not be loaded", output[["game-upcoming"]]$html, fixed=TRUE)))
  counts$migrated <- TRUE
  session$setInputs(`game-retry`=2L); flush()
  scope <- list(p_actor="member", p_league="league", p_season="26", p_super=FALSE)
  visit <- c(scope, list(p_action="visit", p_data=list(label="Manager")))
  config_tile <- output[["game-config_tile"]]$html
  stopifnot(identical(counts$visits, rep(list(visit),3L)), identical(counts$reads,FALSE),
    identical(counts$last_read[names(scope)],scope), is.null(counts$last_read$p_round),
    setequal(names(counts$last_read),c(names(scope),"p_round","p_home","p_calendar")),
    identical(counts$last_read$p_calendar[[1]], list(id="r2",number=2L,kickoff=fixture$first_kickoff[2])),
    isTRUE(grepl('data-section="config"',config_tile,fixed=TRUE)), !grepl("disabled",config_tile,fixed=TRUE))
  session$setInputs(`game-open_section`="config"); flush()
  stopifnot(identical(output[["game-section"]], "config"),
    isTRUE(grepl("League settings and admins", output[["game-settings"]]$html, fixed=TRUE)))
  session$setInputs(tabs="games"); flush()
  stopifnot(identical(counts$reads,c(FALSE,TRUE)), grepl("No published round", as.character(game$home()), ignore.case=TRUE))
  session$setInputs(tabs="login"); flush()
  stopifnot(identical(counts$reads,c(FALSE,TRUE)))
})
cat("PASS named visit and read requests, membership retry after migration, and page read counts\n")

# Exercise the real Admin inputs and callbacks across two managers and a nonmember super admin.
run_roles <- function(input,output,session) {
  actor <- reactive(req(input$actor))
  login <- reactive(c(userid=actor(),user_name=paste0(actor(),"@example.invalid"),token="fixture"))
  owner <- "first"; pending <- NULL; revision <- 0L
  members <- list(list(account="first",label="Leones"),list(account="second",label="Águilas"))
  remote_ctx <- list(championship_id="foreign",season="26",competition_id="comp",scoring_version="stats")
  storage <- function(name,args,request_owner) {
    if (name=="pick_setup_snapshot") {
      stopifnot(isolate(actor())=="site",args$p_league=="foreign")
      scope <- c(list(account_id="foreign-member"),remote_ctx)
      data <- switch(args$p_handler,get_finished_rounds=fixture,get_championship_players=state$data,get_real_clubs=directory$data)
      if (args$p_handler=="get_finished_rounds") attr(data,"fixture_calendar")$scope <- scope
      bytes <- charToRaw(fm_worker_json(fm_worker_encode(data)))
      path <- tempfile(); con <- gzfile(path,"wb"); writeBin(bytes,con); close(con)
      compressed <- readBin(path,"raw",file.size(path)); unlink(path)
      manifest <- list(account_id=scope$account_id,resource_key=args$p_handler,json_bytes=length(bytes),
        parts=1L,sha256=paste0(openssl::sha256(compressed)),context=scope,handler=args$p_handler,
        valid_until=pick_stamp(Sys.time()+3600),observed_at=pick_stamp(Sys.time()),checked_at=pick_stamp(Sys.time()),
        completeness="complete",status="ok")
      value <- list(key=args$p_handler,manifest=manifest,chunks=list(jsonlite::base64_enc(compressed)))
    } else if (name=="pick_read") {
      stopifnot(args$p_super,args$p_actor=="site",args$p_league=="foreign")
      value <- list(admin=TRUE,default_count=1L,policy_revision=0,game_policy="owner",members=members)
    } else if (name=="pick_admin") {
      action <- args$p_action
      value <- switch(action,
        directory={stopifnot(args$p_super); list(leagues=list(list(id="foreign",label="Liga visitante")))},
        read=list(owner=owner,nominee=pending,revision=revision,members=members,manage=args$p_actor==owner || args$p_super,
          context=if (args$p_super) remote_ctx),
        nominate={stopifnot(args$p_actor==owner,args$p_data$revision==revision)
          pending <<- args$p_data$account; revision <<- revision+1L; list(ok=TRUE)},
        accept={stopifnot(args$p_actor==pending,args$p_data$revision==revision)
          owner <<- pending; pending <<- NULL; revision <<- revision+1L; list(ok=TRUE)})
    } else stop("Unexpected fixture request")
    promises::promise_resolve(value)
  }
  admin_Server("roles",function() TRUE,login,function() "league",function() "team",function() data.frame(),
    enrolled=reactive(list(account_id=actor(),championship_id="league")),role_store=storage)
}
if (identical(Sys.getenv("PICK_BROWSER_FIXTURE"),"true")) {
  Sys.setenv(admin="site@example.invalid")
  ui <- fluidPage(tags$meta(name="viewport",content="width=device-width, initial-scale=1"),
    tags$head(fm_language_assets()),includeScript("www/worker-state.js"),tags$style(HTML(fm_theme_css())),includeCSS("www/home.css"),
    conditionalPanel("window.location.search !== '?roles'",picks_UI("game"),textOutput("reads"),textOutput("saved_draft")),
    conditionalPanel("window.location.search === '?roles'",selectInput("actor","Fixture account",c("first","second","site")),
      admin_UI("roles")))
  app <- shinyApp(ui,
    function(input,output,session) {
      if (identical(isolate(session$clientData$url_search),"?roles")) run_roles(input,output,session)
      else run_game(input,output,session)
    })
  shiny::runApp(app,host="127.0.0.1",port=as.integer(Sys.getenv("PICK_FIXTURE_PORT","17953")),launch.browser=FALSE)
}
