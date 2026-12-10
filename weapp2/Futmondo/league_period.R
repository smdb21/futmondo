# A championship can restart within the same source football season.
.fm_league_periods <- new.env(parent=emptyenv())
.fm_period_revisions <- new.env(parent=emptyenv())
.fm_period_checks <- new.env(parent=emptyenv())
.fm_period_catalogues <- new.env(parent=emptyenv())

watch_league_period <- function(league) {
  session <- shiny::getDefaultReactiveDomain()
  if(is.null(session) || !nzchar(fm_scalar(league,""))) return(invisible(NULL))
  root <- session$rootScope()
  subscribed <- root$userData$period_subscriptions %||% character()
  entry <- .fm_period_revisions[[league]]
  if(is.null(entry))entry <- list(revision=shiny::reactiveVal(0L),count=0L)
  if(!league %in% subscribed){
    root$userData$period_subscriptions <- c(subscribed,league)
    entry$count <- entry$count+1L
    .fm_period_revisions[[league]] <- entry
    root$onSessionEnded(function(){
      current <- .fm_period_revisions[[league]]
      current$count <- current$count-1L
      if(current$count==0L)rm(list=league,envir=.fm_period_revisions) else .fm_period_revisions[[league]] <- current
    })
  }
  try(entry$revision(),silent=TRUE)
}

read_league_period <- function(context,owner) {
  league <- context$championship_id
  season <- fm_record_season(context$season)
  key <- paste(league,season,sep="|")
  now <- as.numeric(Sys.time())
  if (now < (.fm_period_checks[[key]] %||% 0)) return(promises::promise_resolve(NULL))
  query <- list(championship_id=paste0('eq.',league),season=paste0('eq.',season),
    select='season,effective_at,first_round,opening_cash,registered_at',order='effective_at.desc',limit=100L)
  headers <- c(apikey=get_sb_key(),Authorization=paste('Bearer',get_sb_key()))
  page <- function(before=NULL,previous=list()){
    if(!is.null(before))query$effective_at <- paste0("lt.",before)
    url <- httr::modify_url(paste0(get_sb_url(),'/rest/v1/league_play_periods'),query=query)
    promises::then(fm_async_read_http(url,'GET',NULL,headers,owner=owner),function(response){
      batch <- jsonlite::fromJSON(rawToChar(response$content),simplifyVector=FALSE)
      if(!is.list(batch)||length(batch)>100L)stop("Invalid play period response")
      rows <- c(previous,batch)
      if(length(batch)==100L)return(page(batch[[100L]]$effective_at,rows))
      rows
    })
  }
  promises::then(page(),function(rows){
    old <- .fm_period_catalogues[[key]]
    if(length(old)){
      stamps <- function(items)vapply(items,function(row)row$effective_at,character(1))
      # Overlapping polls can return out of order. Registered markers are append-only.
      missing <- !stamps(old)%in%stamps(rows)
      if(any(missing)){
        rows <- c(rows,old[missing])
        rows <- rows[order(fm_time(stamps(rows)),decreasing=TRUE)]
      }
    }
    .fm_period_catalogues[[key]] <- rows
    if (length(rows)) {
      previous <- .fm_league_periods[[key]]
      remember_league_periods(setNames(rows[1L],league))
      revision <- .fm_period_revisions[[league]]$revision
      if (!is.null(revision) && identical(previous,rows[[1]]) && !identical(old,rows))
        revision(shiny::isolate(revision())+1L)
    }
    if (length(.fm_period_checks)>=128L) {
      oldest <- names(which.min(unlist(as.list(.fm_period_checks))))
      rm(list=oldest,envir=.fm_period_checks)
      idle <- setdiff(ls(.fm_period_catalogues),c(key,ls(.fm_period_checks)))
      idle <- idle[!sub("[|][^|]+$","",idle)%in%ls(.fm_period_revisions)]
      if(length(idle))rm(list=idle,envir=.fm_period_catalogues)
    }
    .fm_period_checks[[key]] <- now+30
    NULL
  })
}

# Only process-local accelerators. PostgreSQL supplies the map with each
# worker claim and each existing browser bootstrap/poll.
remember_league_periods <- function(periods) {
  for (league in names(periods)) {
    row <- periods[[league]]
    key <- paste(league,row$season,sep="|")
    if (identical(.fm_league_periods[[key]], row)) next
    previous <- .fm_league_periods[[key]]
    if (!is.null(previous) && fm_time(previous$effective_at)>fm_time(row$effective_at)) next
    .fm_league_periods[[key]] <- row
    revision <- .fm_period_revisions[[league]]$revision
    if (!is.null(revision)) revision(shiny::isolate(revision()) + 1L)
  }
}

league_restart_input <- function(text,round,now=Sys.time(),opening_cash=NULL) {
  if (length(text)!=1L || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$",text) ||
      length(round)!=1L || !is.finite(round) || round!=floor(round) || round<1 || round>.Machine$integer.max) return(NULL)
  stamp <- as.POSIXct(text,format="%Y-%m-%d %H:%M:%S",tz="UTC")
  if (is.na(stamp) || stamp>now || format(stamp,"%Y-%m-%d %H:%M:%S",tz="UTC")!=text) return(NULL)
  row <- list(effective_at=format(stamp,"%Y-%m-%dT%H:%M:%SZ",tz="UTC"),first_round=as.integer(round))
  if(length(opening_cash) && !is.na(opening_cash)){
    if (!is.finite(opening_cash) || opening_cash<0 || opening_cash!=floor(opening_cash) || opening_cash>2^53-1) return(NULL)
    row$opening_cash <- opening_cash
  }
  row
}

save_league_restart <- function(row,owner) {
  url <- paste0(get_sb_url(),"/rest/v1/league_play_periods")
  headers <- c(apikey=get_sb_key(),Authorization=paste("Bearer",get_sb_key()),
    `Content-Type`="application/json",Prefer="resolution=ignore-duplicates,return=minimal")
  write <- fm_async_http(url,"POST",fm_worker_json(row),headers,owner=owner)
  # Read back the exact natural key, including on a double click or lost acknowledgement.
  query <- lapply(row[c("championship_id","season","effective_at")],function(x)paste0("eq.",x))
  query$select <- "season,effective_at,first_round,opening_cash,registered_at"
  promises::then(write,function(...) {
    promises::then(fm_async_http(httr::modify_url(url,query=query),"GET",NULL,headers,owner=owner),function(response) {
      saved <- jsonlite::fromJSON(rawToChar(response$content),simplifyVector=FALSE)
      if (length(saved)!=1L || !identical(as.integer(saved[[1]]$first_round),row$first_round) ||
          !identical(as.numeric(saved[[1]]$opening_cash),as.numeric(row$opening_cash)))
        stop("Restart acknowledgement differs")
      key <- paste(row$championship_id,row$season,sep="|")
      .fm_period_checks[[key]] <- 0
      promises::then(read_league_period(row,owner),function(...)TRUE)
    })
  })
}

league_play_period <- function(championship_id, season=NULL) {
  if (!length(championship_id) || is.na(championship_id) || !nzchar(championship_id)) return(NULL)
  if (is.null(season)) {
    request <- get0(".futmondo_request_context",inherits=TRUE)
    if (identical(championship_id,request$championship_id)) season <- request$season
    else season <- league_context_metadata(championship_id,allow_stale=TRUE)$season
  }
  season <- fm_record_season(season)
  .fm_league_periods[[paste(championship_id,season,sep="|")]]
}

period_snapshot_matches <- function(handler, context, value) {
  if (!league_period_sensitive(handler)) return(TRUE)
  period <- league_play_period(context$championship_id,context$season)
  identical(attr(value,"league_period",exact=TRUE),period$effective_at)
}

period_mark_snapshot <- function(handler, context, value) {
  if (!is.null(value) && league_period_sensitive(handler)) {
    period <- league_play_period(context$championship_id,context$season)
    attr(value,"league_period") <- period$effective_at
  }
  value
}

league_period_sensitive <- function(handler) {
  handler %in% c("get_championship_pressroom", "get_championship_transfer_amounts",
    "get_user_team_moneymovements", "get_user_team_rounds", "get_classification_round_catalog",
    "get_classification_round_ranking", "get_classification_general_ranking", "get_teams", "get_user_team_info",
    "get_financial_snapshot", "get_acquisition_capacity", "get_team_acquisition_capacity",
    "get_league_standings_history", "get_league_finances_history", "fm_worker_finances",
    "get_rival_finance_saved", "get_rival_finance_seed", "get_rival_team_finance_observation",
    "read_rival_bonus_snapshot", "read_rival_calculation_snapshot")
}

period_round_rows <- function(rows, period, column="round_number") {
  if (is.null(period) || !NROW(rows)) return(rows)
  number <- rows[[column]]
  if (is.null(number) || any(!is.finite(number))) stop("Missing source round number")
  rows[number >= period$first_round,,drop=FALSE]
}

period_team_rounds <- function(rounds, period) {
  if (is.null(period) || !length(rounds)) return(rounds)
  if (is.data.frame(rounds)) return(period_round_rows(rounds,period,"number"))
  numbers <- vapply(rounds, function(row) fm_number(row$number), numeric(1))
  if (any(!is.finite(numbers))) stop("Missing source round number")
  rounds[numbers >= period$first_round]
}

period_standing_query <- function(query,championship_id,scope) {
  period <- league_play_period(championship_id,scope$season)
  if (!is.null(period)) query$or <- paste0("(observed_at.gte.",period$effective_at,
    ",and(observed_at.is.null,recorded_at.gte.",period$effective_at,"))")
  query
}

period_dated_rows <- function(rows, period, column) {
  if (is.null(period) || !NROW(rows)) return(rows)
  dates <- fm_table_instants(rows[[column]])
  if (length(dates) != nrow(rows) || anyNA(dates)) stop("Missing event time in league history")
  rows[dates >= as.numeric(fm_time(period$effective_at)),,drop=FALSE]
}

# Source actions use their economic date. Observation time scopes mutable
# team facts. Round-only responses retain the official calendar numbering.
period_finance_evidence <- function(evidence,period) {
  if (is.null(period) || !length(evidence)) return(evidence)
  shared <- vapply(evidence,function(row) identical(row$payload$kind,"league_round_calendar") ||
    identical(row$evidence_type,"awards") || identical(row$source_id,"award-recipient-policy:field"),logical(1))
  stamps <- vapply(evidence[!shared],function(row) {
    p <- row$payload
    stamp <- switch(row$evidence_type,movements=p$date,notifications=if (identical(p$kind,"locker_transfer"))
      p$transfer$created else p$date %||% p$created %||% row$observed_at,row$observed_at)
    fm_scalar(stamp,NA_character_)
  },character(1))
  dates <- fm_table_instants(stamps)
  if (anyNA(dates)) stop("Missing event time in league accounting")
  keep <- shared
  keep[!shared] <- dates >= as.numeric(fm_time(period$effective_at))
  Filter(Negate(is.null),lapply(evidence[keep],function(row) {
    p <- row$payload
    if (identical(p$kind,"team_rounds")) row$payload$rounds <- period_team_rounds(p$rounds,period)
    if (!is.null(p$round_number) && isTRUE(fm_number(p$round_number)<period$first_round)) return(NULL)
    row
  }))
}
