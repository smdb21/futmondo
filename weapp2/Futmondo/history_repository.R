# Scoped factual history; unknown dates and context remain explicit.
source("player_valuation_history.R")
history_context_filter<-function(rows,context){
  if(!is.data.frame(rows)||!nrow(rows))return(data.frame())
  keep<-rep(TRUE,nrow(rows))
  for(field in c("championship_id","player_id","competition_id","season","scoring_version")){
    expected<-context[[field]] %||% ""
    if(!nzchar(expected))next
    if(!field%in%names(rows)){keep<-keep & expected=="unknown";next}
    actual<-as.character(rows[[field]]);actual[is.na(actual)|!nzchar(actual)]<-"unknown"
    keep<-keep & actual==expected
  }
  rows[keep,,drop=FALSE]
}
reconcile_player_points<-function(stored,live,context){
  normalize<-function(rows,source){
    rows<-history_context_filter(rows,context);if(!nrow(rows))return(data.frame())
    round<-suppressWarnings(as.numeric(rows$round %||% rows$round_number));pts<-suppressWarnings(as.numeric(rows$points))
    if(length(round)!=nrow(rows)||length(pts)!=nrow(rows))return(data.frame())
    value<-data.frame(round_number=round,points=pts,date=as.character(rows$occurred_at %||% rows$round_start_at %||% rep(NA_character_,nrow(rows))),score_status=as.character(rows$score_status %||% rep("unknown",nrow(rows))),observed_at=as.character(rows$observed_at %||% rep(NA_character_,nrow(rows))),source=source,stringsAsFactors=FALSE)
    value$source_round_number<-suppressWarnings(as.numeric(rows$source_round_number %||% rep(NA_real_,nrow(rows))))
    value$match_id<-as.character(rows$match_id %||% rep("",nrow(rows)));value$round_id<-as.character(rows$round_id %||% rep("",nrow(rows)))
    value$source_round_key<-as.character(rows$source_round_key %||% ifelse(!is.na(value$round_id)&nzchar(value$round_id),paste0("id:",value$round_id),paste0("number:",round)))
    value$score_status[is.na(value$score_status)|!value$score_status%in%c("final","provisional","unknown","unavailable")]<-"unknown"
    value[is.finite(value$round_number),,drop=FALSE]
  }
  rows<-dplyr::bind_rows(normalize(stored,"supabase"),normalize(live,"futmondo"))
  if(!nrow(rows))return(data.frame(round_number=numeric(),points=numeric(),date=character(),score_status=character(),observed_at=character(),source=character()))
  # Distinct official round identities may share a display number in cup phases.
  # Keep persisted facts intact; a numeric-only chart cannot silently choose one.
  ids<-split(rows$round_id,rows$round_number)
  if(any(vapply(ids,function(x)length(unique(x[!is.na(x)&nzchar(x)]))>1L,logical(1))))
    stop("Conflicting official round identities require source schedule reconciliation")
  stamp<-as.numeric(fm_time(rows$observed_at));stamp[is.na(stamp)]<--Inf
  rows<-rows[order(rows$round_number,stamp,rows$score_status=="final",rows$source=="futmondo"),,drop=FALSE]
  rows<-rows[!duplicated(rows$round_number,fromLast=TRUE),,drop=FALSE]
  rows[order(rows$round_number),,drop=FALSE]
}
history_read_pages<-function(table,query,max_rows=20000L,page_size=500L,cursor_fields=NULL){
  stopifnot(length(query$order)==1L,nzchar(query$order),max_rows>0,page_size>0)
  chunks<-list();offset<-0L;complete<-FALSE
  repeat{
    q<-query;q$limit<-min(as.integer(page_size),as.integer(max_rows-offset))
    if(is.null(cursor_fields))q$offset<-offset
    batch<-supabase_get(table,q)
    if(is.null(batch)){if(!length(chunks))return(NULL);break}
    if(!nrow(batch)){complete<-TRUE;break}
    chunks[[length(chunks)+1L]]<-batch;offset<-offset+nrow(batch)
    if(offset>=max_rows)break
    if(!is.null(cursor_fields)){
      if(!length(cursor_fields)||!all(cursor_fields%in%names(batch)))stop("History cursor columns are missing")
      last<-batch[nrow(batch),cursor_fields,drop=FALSE]
      values<-vapply(last,function(x)as.character(x[[1]]),character(1))
      if(anyNA(values))stop("History cursor is unavailable")
      literal<-function(value){
        if(!nzchar(value)||grepl('[,()"]',value))paste0('"',gsub('"','\\"',gsub('\\\\','\\\\\\\\',value)), '"')else value
      }
      values<-vapply(values,literal,character(1))
      clauses<-vapply(seq_along(cursor_fields),function(i){
        greater<-paste0(cursor_fields[i],".gt.",values[i])
        if(i==1L)greater else paste0("and(",paste(c(paste0(cursor_fields[seq_len(i-1L)],".eq.",values[seq_len(i-1L)]),greater),collapse=","),")")
      },character(1))
      query$or<-paste0("(",paste(clauses,collapse=","),")")
    }
  }
  rows<-dplyr::bind_rows(chunks);attr(rows,"complete")<-complete
  attr(rows,"fetch_status")<-if(complete)if(nrow(rows))"ok" else "empty" else "partial"
  rows
}
# Reuse only a complete, bounded baseline. The overlap catches recent source
# corrections; a periodic full read also repairs older delayed inserts/deletions.
# This uses the normal account-scoped cache, including its byte/entry/logout caps.
read_history_incremental <- function(table,query,context=NULL,identity_fields,watermark_fields,
  max_rows=20000L,page_size=500L,cursor_fields=NULL,overlap_days=1,full_refresh_after=86400) {
  if(is.null(context))return(history_read_pages(table,query,max_rows,page_size,cursor_fields))
  stopifnot(length(identity_fields)>0L,length(watermark_fields)>0L,
    is.finite(overlap_days),overlap_days>=0,is.finite(full_refresh_after),full_refresh_after>0)
  signature<-as.character(openssl::sha256(serialize(list(table,query,identity_fields,watermark_fields,
    max_rows,page_size,cursor_fields,overlap_days,full_refresh_after),NULL)))
  resource<-paste0("history_baseline_",table,"_",signature)
  key<-api_cache_key(resource,context=context)
  resource_cache_prune();entry<-api_cache_env[[key]];baseline<-entry$data
  usable<-is.data.frame(baseline)&&isTRUE(attr(baseline,"complete"))
  now<-Sys.time();full_at<-attr(baseline,"history_full_read_at")
  full_age<-if(length(full_at)==1L)as.numeric(difftime(now,full_at,units="secs"))else Inf
  incremental<-usable&&nrow(baseline)>0L&&is.finite(full_age)&&full_age<full_refresh_after
  newest_stamp<-function(rows){
    stamps<-unlist(lapply(intersect(watermark_fields,names(rows)),function(field)as.numeric(fm_time(unique(rows[[field]])))),use.names=FALSE)
    stamps<-stamps[is.finite(stamps)]
    if(length(stamps))max(stamps)else NA_real_
  }
  cutoff<-NULL;q<-query;watermark<-attr(baseline,"history_watermark")
  if(incremental){
    if(length(watermark)!=1L||!is.finite(watermark))watermark<-newest_stamp(baseline)
    if(!is.finite(watermark))incremental<-FALSE else{
      cutoff<-format(as.POSIXct(watermark-overlap_days*86400,origin="1970-01-01",tz="UTC"),"%Y-%m-%dT%H:%M:%OSZ",tz="UTC")
      clauses<-paste0(watermark_fields,".gte.",cutoff)
      # Keep cursor pagination's OR separate from the watermark alternatives.
      boundary<-if(length(clauses)==1L)clauses else paste0("or(",paste(clauses,collapse=","),")")
      q$and<-paste0("(",if(!is.null(q$and))paste0(sub("^\\((.*)\\)$","\\1",q$and),",")else "",boundary,")")
    }
  }
  failure<-NULL
  fresh<-tryCatch(history_read_pages(table,q,max_rows,page_size,cursor_fields),error=function(e){failure<<-e;NULL})
  if(is.null(fresh)){
    if(!usable){if(!is.null(failure))stop(failure);return(NULL)}
    fallback<-baseline;attr(fallback,"complete")<-FALSE;attr(fallback,"fetch_status")<-"stale"
    if(!is.null(failure))attr(fallback,"fetch_error")<-failure
    return(fallback)
  }
  if(nrow(fresh)&&!all(identity_fields%in%names(fresh)))stop("History identity columns are missing")
  complete<-isTRUE(attr(fresh,"complete"))
  rows<-if(usable&&(incremental||!complete))dplyr::bind_rows(baseline,fresh)else fresh
  if(nrow(rows)){
    rows<-rows[!duplicated(rows[identity_fields],fromLast=TRUE),,drop=FALSE]
    terms<-strsplit(query$order,",",fixed=TRUE)[[1]];fields<-sub("\\.(asc|desc).*$","",terms)
    if(all(fields%in%names(rows))){
      values<-lapply(seq_along(fields),function(i){v<-xtfrm(rows[[fields[i]]]);if(grepl("\\.desc",terms[i]))-v else v})
      rows<-rows[do.call(order,c(values,list(na.last=TRUE))),,drop=FALSE]
    }
  }
  if(nrow(rows)>max_rows){rows<-head(rows,max_rows);complete<-FALSE}
  rownames(rows)<-NULL
  attr(rows,"complete")<-complete
  attr(rows,"fetch_status")<-if(complete)if(nrow(rows))"ok"else "empty"else "partial"
  attr(rows,"history_incremental")<-incremental
  attr(rows,"history_cutoff")<-cutoff
  attr(rows,"history_full_read_at")<-if(incremental)full_at else now
  stamps<-c(if(incremental)watermark else NULL,newest_stamp(fresh));stamps<-stamps[is.finite(stamps)]
  attr(rows,"history_watermark")<-if(length(stamps))max(stamps)else NA_real_
  attr(rows,"source")<-"supabase"
  attr(rows,"fetch_error")<-NULL
  if(complete){
    rows<-resource_store(key,rows,context,resource)
    # Long-lived baselines are never returned without checking the source; the
    # existing global LRU/byte caps still evict them under memory pressure.
    cached<-api_cache_env[[key]]
    if(!is.null(cached)){
      cached$expires_at<-as.numeric(now)+7*86400
      api_cache_env[[key]]<-cached
    }
  }
  rows
}
read_card_price_history<-function(context,max_rows=5000L){
  rows<-read_history_incremental("player_history",list(championship_id=paste0("eq.",context$championship_id),player_id=paste0("eq.",context$player_id),
    competition_id=paste0("eq.",fm_scalar(context$competition_id,"unknown")),season=paste0("eq.",context$season),
    select="id,player_id,championship_id,competition_id,season,value,observed_at,recorded_at",order="recorded_at.asc,id.asc"),context=context,identity_fields="id",watermark_fields="recorded_at",max_rows=max_rows,cursor_fields=c("recorded_at","id"))
  saved<-read_player_valuation_profile(context)
  if(!is.null(saved)){if(is.null(rows))rows<-data.frame();attr(rows,"valuation_profile")<-saved}
  rows
}
read_card_round_history<-function(context,max_rows=5000L){
  read_history_incremental("player_match_observations",list(championship_id=paste0("eq.",context$championship_id),player_id=paste0("eq.",context$player_id),
    competition_id=paste0("eq.",fm_scalar(context$competition_id,"unknown")),season=paste0("eq.",context$season),scoring_version=paste0("eq.",context$scoring_version),
    select="player_id,championship_id,competition_id,season,scoring_version,round,source_round_number,source_round_key,round_id,match_id,points,score_status,round_start_at,occurred_at,observed_at",
    order="round.asc,source_round_key.asc,observed_at.asc"),context=context,
    identity_fields=c("player_id","championship_id","competition_id","season","scoring_version","round","source_round_key","observed_at"),
    watermark_fields="observed_at",max_rows=max_rows,cursor_fields=c("round","source_round_key","observed_at"))
}
normalize_card_valuation<-function(stored,summary,profile=NULL,context=NULL){
  live<-summary$prices
  if(is.list(live)&&!is.data.frame(live))live<-tryCatch(dplyr::bind_rows(live),error=function(e)data.frame())
  if(!is.data.frame(live))live<-data.frame()
  normalize<-function(rows,source){
    if(!is.data.frame(rows)||!nrow(rows))return(data.frame())
    date<-if("recorded_at"%in%names(rows))rows$recorded_at else rows$date;value<-if("value"%in%names(rows))rows$value else rows$price
    if(is.null(date)||is.null(value))return(data.frame())
    parsed<-player_valuation_time(date)
    out<-data.frame(recorded_at=fm_utc_microsecond_stamp(parsed),value=suppressWarnings(as.numeric(value)),source=source,
      observed_at=if("observed_at"%in%names(rows))as.character(rows$observed_at)else rep(NA_character_,nrow(rows)),stringsAsFactors=FALSE)
    out[!is.na(parsed)&is.finite(out$value),,drop=FALSE]
  }
  extended<-player_profile_valuation(summary,profile,attr(stored,"valuation_profile"),context)
  rows<-dplyr::bind_rows(normalize(stored,"supabase"),extended$rows,normalize(live,"futmondo"))
  if(!nrow(rows)){empty<-data.frame(recorded_at=character(),value=numeric(),source=character(),observed_at=character());attr(empty,"valuation_note")<-extended$note;return(empty)}
  rows<-rows[order(player_valuation_time(rows$recorded_at),rows$source=="futmondo"),,drop=FALSE]
  rows<-rows[!duplicated(rows$recorded_at,fromLast=TRUE),,drop=FALSE]
  attr(rows,"valuation_note")<-extended$note
  rows
}
get_player_card_history<-function(login,championship_id,user_team_id,player_id,refresh=FALSE,season=NULL,scoring_version=NULL){
  base<-resource_context(login,championship_id,user_team_id,player_id)
  if(refresh){invalidate_resources(base,pattern="^player_card_history$|^player_summary_");invalidate_resources(resource_context(login,championship_id,user_team_id),pattern="^lineup_")}
  summary<-tryCatch(get_player_summary(login,championship_id,user_team_id,player_id),error=function(e)NULL)
  api_season<-league_season_context(championship_id,summary$championship$season %||% summary$championship$seasonId,account_id=login[["userid"]])
  selected_season<-season %||% api_season
  lineup<-tryCatch(get_lineup_from_team(login,championship_id,user_team_id),error=function(e)NULL)
  api_scoring<-normalize_league_rules(list(),lineup,championship_id)$scoring_version
  ctx<-resource_context(login,championship_id,user_team_id,player_id,selected_season,scoring_version %||% api_scoring)
  get_cached_data("player_card_history",{
    stored<-tryCatch(read_card_round_history(ctx),error=function(e)NULL);prices<-tryCatch(read_card_price_history(ctx),error=function(e)NULL)
    live<-if(!is.null(summary))normalize_player_match_observations(summary,player_id,championship_id,scoring_version=api_scoring,season=api_season,observed_at=attr(summary,"observed_at") %||% Sys.time(),competition_id=fm_scalar(ctx$competition_id,"unknown"))else data.frame()
    previous_points<-reconcile_player_points(stored,data.frame(),ctx)
    points<-reconcile_player_points(stored,live,ctx);valuation<-normalize_card_valuation(prices,summary,context=ctx)
    known<-ctx$season!="unknown"&&ctx$scoring_version!="unknown"&&fm_scalar(ctx$competition_id,"unknown")!="unknown"
    complete<-known&&isTRUE(summary$history_complete)&&!identical(attr(summary,"fetch_status"),"stale")&&isTRUE(attr(stored,"complete"))&&isTRUE(attr(prices,"complete"))
    list(summary=summary,points=points,previous_points=previous_points,valuation=valuation,context=ctx,source=unique(c(points$source,valuation$source)),status=if(is.null(summary)&&is.null(stored)&&is.null(prices))"unavailable" else if(!nrow(points)&&!nrow(valuation))"empty" else if(complete)"ok" else "partial",freshness=if(any(vapply(list(summary,stored,prices),function(x)identical(attr(x,"fetch_status"),"stale"),logical(1))))"stale" else "fresh",completeness=if(complete)"complete" else "partial",coverage=list(database_rounds=if(is.data.frame(stored))nrow(stored)else 0L,live_rounds=nrow(live),season_known=ctx$season!="unknown",scoring_known=ctx$scoring_version!="unknown"),reason=if(!known)"Season or scoring context is unknown; this history is kept separate from known contexts." else if(!complete)"Historical coverage is partial." else "")
  },context=ctx)
}

# Pure assembly allows summary points to render before either stored history read.
assemble_player_card_history <- function(summary,lineup,stored,prices,context,profile=NULL) {
  api_season<-league_season_context(context$championship_id,summary$championship$season %||% summary$championship$seasonId,account_id=context$account_id,fallback=context$season)
  api_scoring<-normalize_league_rules(list(),lineup,context$championship_id)$scoring_version
  live<-if(!is.null(summary))normalize_player_match_observations(summary,context$player_id,context$championship_id,
    scoring_version=api_scoring,season=api_season,observed_at=attr(summary,"observed_at") %||% Sys.time(),competition_id=fm_scalar(context$competition_id,"unknown"))else data.frame()
  points<-reconcile_player_points(stored,live,context)
  # The numeric zero contributes to form even when the official round tile
  # shows a dash. Keep the display flag local to a matching summary score.
  source_points <- mvp_records(summary$points)
  absent <- vapply(source_points, function(row)
    identical(fm_scalar(row$st, ""), "nc") && isTRUE(fm_number(row$points) == 0), logical(1))
  absent_rounds <- vapply(source_points[absent], function(row) fm_number(row$round), numeric(1))
  points$without_appearance <- points$round_number %in% absent_rounds &
    points$round_number %in% history_context_filter(live,context)$round & points$points %in% 0
  valuation<-normalize_card_valuation(prices,summary,profile,context)
  list(summary=summary,points=points,previous_points=reconcile_player_points(stored,data.frame(),context),
    valuation=valuation,context=context,status=if(!nrow(points)&&!nrow(valuation))"empty"else "partial",
    freshness=if(any(vapply(list(summary,stored,prices),function(x)identical(attr(x,"fetch_status"),"stale"),logical(1))))"stale"else "fresh")
}

# Project the existing durable calendar into fixture identity and round-date
# evidence. The player endpoint's enclosing league season can be obsolete.
player_card_fixture_evidence <- function(answer, schedule, context, award = NULL) {
  matches <- normalize_player_matches(answer)
  result <- list(matches=matches, dates=data.frame())
  calendar <- attr(schedule, "fixture_calendar")
  if (!identical(calendar$status, "ok")) return(result)
  stamp <- fm_time(calendar$observed_at)
  if (length(stamp) != 1L || is.na(stamp) || stamp > Sys.time() ||
      !is.finite(fm_number(calendar$valid_until))) return(result)
  fields <- c("account_id", "championship_id", "competition_id", "season")
  if (!all(vapply(fields, function(field) {
    fm_context_known(context[[field]]) && identical(calendar$scope[[field]], context[[field]])
  }, logical(1)))) return(result)
  games <- calendar$matches$rows
  coverage <- calendar$matches$rounds
  if (!is.data.frame(games) || !all(c("match_id", "round_id", "kickoff") %in% names(games)) ||
      !is.data.frame(coverage) || !all(c("round_id", "complete") %in% names(coverage)) ||
      !is.data.frame(schedule) || !all(c("round_id", "round_number", "is_finished") %in% names(schedule))) return(result)

  # A calendar ID must identify a unique fixture/round. Explicit fixture-level
  # season, competition, and round-ID conflicts cannot be repaired by this join.
  unique_ids <- function(ids) !is.na(ids) & nzchar(ids) & !duplicated(ids) & !duplicated(ids, fromLast=TRUE)
  schedule <- schedule[unique_ids(schedule$round_id), , drop=FALSE]
  valid_games <- games[unique_ids(games$match_id), , drop=FALSE]
  game <- match(matches$match_id, valid_games$match_id)
  round <- match(valid_games$round_id[game], schedule$round_id)
  agrees <- function(actual, expected) is.na(actual) | !nzchar(actual) | actual == "unknown" | actual == expected
  verified <- which(!is.na(round) & agrees(matches$round_id, schedule$round_id[round]) &
    agrees(matches$competition_id, context$competition_id) & agrees(matches$fixture_season, context$season))
  matches$season[verified] <- context$season
  matches$competition_id[verified] <- context$competition_id
  matches$round_id[verified] <- schedule$round_id[round[verified]]
  official_number <- schedule$round_number[round[verified]]
  numbered <- is.finite(official_number)
  duplicate_numbers <- schedule$round_number[duplicated(schedule$round_number)]
  official_number[official_number %in% duplicate_numbers] <- NA_real_
  matches$round[verified[numbered]] <- official_number[numbered]
  undated <- verified[is.na(fm_time(matches$occurred_at[verified]))]
  matches$occurred_at[undated] <- valid_games$kickoff[game[undated]]
  # The Best XI can publish a player's exact match ID before /player/matches.
  # The scoped calendar verifies the round and supplies the original kickoff.
  if (is.list(award) && identical(award$player_id, context$player_id) &&
      nzchar(fm_scalar(award$match_id, "")) && !award$match_id %in% matches$match_id &&
      all(c("home_name", "away_name", "status") %in% names(valid_games))) {
    fixture <- valid_games[valid_games$match_id %in% award$match_id &
      valid_games$round_id %in% award$round_id, , drop=FALSE]
    number <- schedule$round_number[schedule$round_id %in% award$round_id]
    if (nrow(fixture) == 1L && length(number) == 1L && is.finite(number) &&
        !number %in% duplicate_numbers && isTRUE(fm_time(fixture$kickoff) <= stamp)) {
      matches <- dplyr::bind_rows(matches, data.frame(round=number, occurred_at=fixture$kickoff,
        home=fixture$home_name, away=fixture$away_name, home_score=NA_real_, away_score=NA_real_,
        status=fixture$status, match_id=fixture$match_id, round_id=fixture$round_id,
        season=context$season, competition_id=context$competition_id, fixture_season=context$season))
    }
  }
  result$matches <- matches

  # When a player has no associated fixture, use the last confirmed kickoff
  # of a fully dated completed round for the chart. This says nothing about
  # whether the player appeared in any of the fixtures.
  completed <- schedule[schedule$is_finished %in% TRUE &
    schedule$round_id %in% coverage$round_id[coverage$complete %in% TRUE], , drop=FALSE]
  dates <- fm_time(games$kickoff)
  by_round <- split(as.numeric(dates), games$round_id)
  # Duplicate display numbers remain usable only by exact round ID.
  completed$round_number[completed$round_number %in% duplicate_numbers] <- NA_real_
  completed$date <- vapply(completed$round_id, function(id) {
    times <- by_round[[id]]
    if (length(times) && all(is.finite(times)) && max(times) <= as.numeric(stamp)) max(times) else NA_real_
  }, numeric(1))
  result$dates <- completed
  result
}

# Fixture labels are joined only within verified competition/season context,
# or by an exact source identity without contradictory context. A player-only
# endpoint can move to another competition after a transfer.
build_player_recent_rounds <- function(points,matches,context,limit=5L,current_player_responses=FALSE) {
  if(!is.data.frame(points)||!all(c("round_number","points")%in%names(points)))points<-data.frame()
  if(!is.data.frame(matches)||!"round"%in%names(matches))matches<-data.frame()
  known<-function(x)length(x)==1L&&!is.na(x)&&nzchar(as.character(x))&&!identical(as.character(x),"unknown")
  field<-function(row,name)if(name%in%names(row))fm_scalar(row[[name]],"")else ""
  if(nrow(points)){
    points<-points[is.finite(suppressWarnings(as.numeric(points$round_number))),,drop=FALSE]
    points<-points[order(as.numeric(points$round_number),decreasing=TRUE),,drop=FALSE]
  }
  if(nrow(matches))matches<-unique(matches)
  match_ids<-if("match_id"%in%names(matches))as.character(matches$match_id)else rep("",nrow(matches))
  ambiguous_ids<-unique(match_ids[nzchar(match_ids)&!is.na(match_ids)&(duplicated(match_ids)|duplicated(match_ids,fromLast=TRUE))])
  column<-function(name,default="")if(name%in%names(matches))as.character(matches[[name]])else rep(default,nrow(matches))
  seasons<-column("season","unknown");competitions<-column("competition_id");round_ids<-column("round_id")
  numeric_rounds<-suppressWarnings(as.numeric(matches$round))
  expected_season<-context$season %||% "unknown";expected_competition<-context$competition_id %||% ""
  valid<-function(x)!is.na(x)&nzchar(x)&x!="unknown"
  compatible<-rep(TRUE,nrow(matches))
  if(known(expected_season))compatible<-compatible&(!valid(seasons)|seasons==expected_season)
  if(known(expected_competition))compatible<-compatible&(!valid(competitions)|competitions==expected_competition)
  compatible<-compatible&!match_ids%in%ambiguous_ids
  scoped<-if(known(expected_season)&&known(expected_competition))valid(seasons)&seasons==expected_season&valid(competitions)&competitions==expected_competition else rep(FALSE,nrow(matches))
  used<-rep(FALSE,nrow(matches));groups<-list()
  for(i in seq_len(nrow(points))){
    point<-points[i,,drop=FALSE]
    round<-as.numeric(point$round_number)
    exact_match<-if(known(field(point,"match_id")))match_ids==field(point,"match_id")else rep(FALSE,nrow(matches))
    exact_round<-if(known(field(point,"round_id")))round_ids==field(point,"round_id")else rep(FALSE,nrow(matches))
    round_agrees<-!is.finite(numeric_rounds)|numeric_rounds==round
    fallback_compatible<-rep(TRUE,nrow(matches))
    if(known(field(point,"match_id")))fallback_compatible<-fallback_compatible&(!valid(match_ids)|exact_match)
    if(known(field(point,"round_id")))fallback_compatible<-fallback_compatible&(!valid(round_ids)|exact_round)
    indices<-which(compatible&round_agrees&(exact_match|exact_round|
      (scoped&fallback_compatible&numeric_rounds==round)))
    # Conflicting duplicate point observations must not attach a fixture twice.
    indices<-indices[!used[indices]];used[indices]<-TRUE
    groups[[length(groups)+1L]]<-list(round_number=as.numeric(point$round_number),points=as.numeric(point$points),
      without_appearance=isTRUE(point$without_appearance),score_status=field(point,"score_status"),fixtures=matches[indices,,drop=FALSE])
  }
  unassociated<-matches[!used,,drop=FALSE]
  if(nrow(unassociated))unassociated<-head(unassociated[order(unassociated$round,decreasing=TRUE,na.last=TRUE),,drop=FALSE],limit)
  list(rounds=head(groups,limit),unassociated=unassociated)
}
