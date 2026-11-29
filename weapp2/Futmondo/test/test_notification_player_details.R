#!/usr/bin/env Rscript
source("Modules/Notifications_Module.R")
notice <- function(action="acceptBid",type="market",message="Offer accepted",player_id="p1")
  data.frame(action=action,type=type,message=message,player_id=player_id,stringsAsFactors=FALSE)
stopifnot(notification_has_player_details(notice()))
stopifnot(!notification_has_player_details(notice(action="roundClose",type="round",message="round close 4")))
stopifnot(!notification_has_player_details(notice(action="closed",type="round",message="Round closed: 4")))
stopifnot(!notification_has_player_details(notice(player_id="")))
stopifnot(!notification_has_player_details(notice(player_id=NA_character_)))
cat("NOTIFICATION PLAYER DETAILS: 5 passed / 0 failed\n")

options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source("global.R"))
bind_factual_reads <- function(...) NULL
selected_player_Server <- function(...) NULL
record_round_publication_signal <- function(...) NULL
auth <- c(userid="fixture-account",token="synthetic")
notification <- function(id, league="one", type="market", action="acceptBid") {
  list(`_id`=id, type=type, action=action, readed=FALSE, created="2026-11-28T01:01:01Z",
    context=list(id=league,name=league), directObject=list(id="p1",name="Player from notice"))
}
get_notifications <- function(...) normalize_notifications(list(notification("latest"),
  notification("earlier"), notification("foreign","two"), notification("membership","three","championship","newUser"),
  notification("round","three","rounds","close")))
get_notification_unread <- function(...) 5L
first <- shiny::reactiveVal(NULL)
foreign <- data.frame(id="p1", name="Foreign player", team="Other club", logo="other-crest.png")
memberships <- shiny::reactiveVal(list(status="loading"))
catalog_reads <- character()
league_reads <- 0L
factual_read_adapter <- function(session,handler,...) {
  if (handler == "get_championship_players") return(function(login,championship_id) {
    catalog_reads <<- c(catalog_reads,championship_id)
    list(data=if (championship_id == "one") first() else if (championship_id == "two") foreign)
  })
  stopifnot(handler == "get_active_championships")
  function(...) {league_reads <<- league_reads+1L; memberships()}
}
active <- shiny::reactiveVal(TRUE)
shiny::testServer(notifications_Server,args=list(is_module_active=active,login_token=shiny::reactive(auth),
  championship_id=shiny::reactive("one"),user_team_id=shiny::reactive("my-team"),user_teams_RV=shiny::reactive(NULL)),{
  session$setInputs(current_league=FALSE,read_filter="all",source_filter="All",event_filter="All")
  html <- output$items$html
  stopifnot(identical(catalog_reads,c("one","two")), league_reads==0L,
    length(xml2::xml_find_all(xml2::read_html(html),"//button[contains(@onclick,'open_player')]"))==3L,
    length(xml2::xml_find_all(xml2::read_html(html),"//img"))==1L,grepl("other-crest.png",html,fixed=TRUE))
  session$setInputs(open_player="latest")
  stopifnot(identical(selected()$name,"Player from notice"),isTRUE(attr(selected(),"award_identity_only")),
    identical(target()$league,"one"),identical(detail_team(),"my-team"),league_reads==0L)
  first(data.frame(id="p1",name="First player",team="First club",logo="first-crest.png"))
  session$flushReact()
  stopifnot(identical(selected()$name,"First player"), grepl("first-crest.png",output$items$html,fixed=TRUE))
  session$setInputs(card_closed=1L)
  stopifnot(is.null(target()),is.null(selected()))
  session$setInputs(open_player="foreign")
  stopifnot(is.null(detail_team()),is.null(selected()),grepl("Loading player",output$player_details$html,fixed=TRUE))
  memberships(list(status="ready",data=list(championships=list())))
  session$flushReact()
  stopifnot(is.null(selected()),grepl("unavailable",output$player_details$html,fixed=TRUE))
  memberships(list(status="ready",data=list(championships=list(list(id="two",userteam=list(id="other-team"))))))
  session$flushReact()
  stopifnot(identical(selected()$name,"Foreign player"),identical(detail_team(),"other-team"))
  session$setInputs(card_closed=1L)
  stopifnot(identical(selected()$id,"p1"))
  active(FALSE);session$flushReact()
  stopifnot(is.null(selection()),is.null(selected()))
})
cat("PASS scoped crests, one catalog lookup per visible player league, immediate and late player details, close and context isolation\n")
