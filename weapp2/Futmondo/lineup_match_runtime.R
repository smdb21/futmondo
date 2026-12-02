# Browse fixture groups by kickoff independently of which XI can be saved.
lineup_match_rounds <- function(rounds, now=Sys.time()) {
  if(!is.data.frame(rounds)||!all(c('round_id','round_number','begin_process')%in%names(rounds)))
    return(list(next_round=NULL))
  windows <- lineup_calendar_windows(rounds,include_partial=TRUE)
  ref <- function(i){
    if(!length(i))return(NULL)
    x <- windows[i,,drop=FALSE]
    value <- list(id=x$round_id,number=x$number,starts_at=x$begin)
    if(x$partial)value$partial <- TRUE
    if(x$groups>1L){
      value$ends_at <- x$end
      value$group <- x$index
      value$groups <- x$groups
      value$later_start <- windows$begin[windows$round_id==x$round_id & windows$index==x$index+1L]
    }
    value
  }
  future <- which(windows$begin>now)
  result <- list(next_round=ref(head(future,1L)),latest=ref(tail(which(windows$begin<=now),1L)))
  # Let someone preparing the current matchday see an intervening split round
  # before the following regular matchday. This adds no editable target.
  if(length(future)>1L && windows$groups[future[1L]]==1L &&
     (windows$groups[future[2L]]>1L || (windows$partial[future[2L]] && length(future)>2L &&
       windows$number[future[2L]]>windows$number[future[3L]]))){
    result$upcoming_split <- ref(future[2L])
    if(isTRUE(result$upcoming_split$partial))result$upcoming_split$dated_only <- TRUE
  }
  result
}

# Calendar and round-fixture responses use both abbreviated and written statuses.
lineup_pending_statuses <- c('p','pending','scheduled','not started')

# Current round follows play within a fixture group. The official round ID
# still identifies the full fantasy pitch and its substitution preflight.
lineup_current_groups <- function(rounds,scope,now=Sys.time()) {
  calendar <- attr(rounds,'fixture_calendar',exact=TRUE)
  matches <- calendar$matches
  if(!is.data.frame(rounds)||!identical(calendar$status,'ok')||
     !all(vapply(c('account_id','championship_id','competition_id','season'),function(k)
       !is.null(scope[[k]]) && identical(calendar$scope[[k]],scope[[k]]),logical(1)))||
     !is.data.frame(matches$rows))return(list())
  games <- matches$rows
  phase <- tolower(games$status)
  scheduled <- phase %in% lineup_pending_statuses
  pending <- scheduled | phase==''
  suspended <- phase %in% c('postponed','suspended','cancelled','canceled','abandoned')
  final <- phase=='f'
  minute <- suppressWarnings(as.numeric(games$minute %||% rep('',nrow(games))))
  live <- phase %in% c('live','first half','second half','half time','half-time','extra time','running','started') |
    (!scheduled & is.finite(minute) & minute>0)
  live <- live & !suspended & !final
  candidates <- intersect(games$round_id[live|final],
    rounds$round_id[!(rounds$is_finished %||% rep(FALSE,nrow(rounds))) %in% TRUE |
      (rounds$partially_played %||% rep(FALSE,nrow(rounds))) %in% TRUE])
  candidates <- intersect(candidates,games$round_id[(live|pending) & nzchar(games$kickoff)])
  rows <- which(games$round_id %in% candidates & nzchar(games$kickoff) & !suspended)
  if(!length(rows)||!league_fixture_matches_valid(matches))return(list())
  observed <- fm_time(calendar$observed_at)
  if(length(observed)!=1L || is.na(observed) || observed>now)return(list())
  dates <- as.numeric(fm_time(games$kickoff[rows]))
  ids <- games$round_id[rows]
  windows <- attr(rounds,'fixture_windows',exact=TRUE)
  if(is.null(windows))windows <- lineup_fixture_windows(rounds,matches)
  groups <- league_fixture_date_groups(split(dates,ids),
    tapply(as.numeric(windows$begin),windows$round_id,min),
    tapply(as.numeric(windows$end),windows$round_id,max),max_gap=7*86400)
  result <- list()
  started <- groups[groups$begin<=now,,drop=FALSE]
  groups <- started[order(started$begin,decreasing=TRUE),,drop=FALSE]
  for(i in which(!duplicated(groups$round_id))){
    group <- groups[i,,drop=FALSE]
    inside <- ids==group$round_id & dates>=as.numeric(group$begin) & dates<=as.numeric(group$end)
    played <- inside & dates<=as.numeric(observed)
    underway <- any(played & live[rows])
    remaining <- inside & pending[rows] & dates>as.numeric(now)
    if(!underway && !(any(played & final[rows]) && any(remaining)))next
    result[[group$round_id]] <- list(id=group$round_id,number=rounds$round_number[match(group$round_id,rounds$round_id)],
      starts_at=group$begin,ends_at=group$end,group=group$index,groups=group$groups,
      changes_at=if(!underway && any(remaining))max(dates[remaining]),match_ids=games$match_id[rows[inside]])
  }
  result
}

# A first fixture supplies a cutoff for a local draft between editable rounds.
# Reuse the fixture view to validate the stored dates and league scope.
lineup_fixture_draft_round <- function(rounds,ref,scope,now=Sys.time()) {
  if(is.null(ref) || !isTRUE(ref$starts_at>now) || isTRUE(ref$group>1L))return(NULL)
  row<-which(rounds$round_id %in% ref$id)
  if(length(row)!=1L || isTRUE(rounds$is_finished[row]) || isTRUE(rounds$partially_played[row]) ||
     isTRUE(fm_time(rounds$first_kickoff[row])<=now))return(NULL)
  games<-lineup_fixture_view(rounds,ref,scope,now)$rows
  if(!nrow(games) || any(games$status %in% 'F') ||
     !any(fm_time(games$kickoff)==ref$starts_at,na.rm=TRUE))return(NULL)
  ref[c('id','number','starts_at')]
}

# Match-level player observations from fetchmatch h/a.ps[].s.data.
lineup_match_stat_labels <- c(mins_played='Minutes played',rating='Rating',goals='Goals',
  goal_assist='Assists',total_scoring_att='Shots',ontarget_scoring_att='Shots on target',
  hit_woodwork='Woodwork hit',big_chance_created='Big chances created',big_chance_missed='Big chances missed',
  total_att_assist='Chances created',total_pass='Passes attempted',accurate_pass='Passes completed',
  pass_percentage='Pass accuracy (%)',total_cross='Crosses',accurate_cross='Accurate crosses',
  total_contest='Dribbles attempted',won_contest='Successful dribbles',dispossessed='Dispossessed',
  total_duels='Duels',duel_won='Duels won',aerial_won='Aerial duels won',total_tackle='Tackles',
  won_tackle='Tackles won',interception='Interceptions',effective_clearance='Effective clearances',
  blocked_pass='Blocked passes',clearance_off_line='Goal-line clearances',last_man_tackle='Last-man tackles',
  error_lead_to_goal='Errors leading to goals',fouls='Fouls committed',was_fouled='Fouls drawn',
  total_offside='Offsides',yellow_card='Yellow cards',red_card='Red cards',own_goals='Own goals',
  penalty_won='Penalties won',penalty_conceded='Penalties conceded',att_pen_goal='Penalties scored',
  att_pen_miss='Penalties missed',saves='Saves',saved_ibox='Saves inside the box',penalty_save='Penalties saved',
  punches='Punches',good_high_claim='High claims',goals_conceded='Goals conceded',cleansheet='Clean sheet')

lineup_match_player_stats <- function(data) {
  fields <- intersect(names(lineup_match_stat_labels),names(data))
  Filter(function(x)length(x)==1L && ((is.numeric(x)&&is.finite(x)) || (is.logical(x)&&!is.na(x))),
    data[fields])
}

lineup_club_stat_fields <- c("possession_percentage", "accurate_pass", "total_pass", "total_scoring_att",
  "ontarget_scoring_att", "shot_off_target", "att_ibox_target", "att_obox_target", "blocked_scoring_att",
  "total_corners", "total_offside", "total_fouls", "saves", "total_yel_card", "redcard")

lineup_club_totals <- function(ts) {
  totals <- lapply(ts[intersect(lineup_club_stat_fields, names(ts))], function(stat) {
    if (!is.list(stat) || is.list(stat$total) || is.logical(stat$total)) return(NULL)
    value <- fm_number(stat$total)
    if (is.finite(value) && value >= 0) value
  })
  if (isTRUE(totals$possession_percentage > 100)) totals$possession_percentage <- NULL
  Filter(Negate(is.null), totals)
}

lineup_match_comparison <- function(stats, home, away) {
  if (!length(stats$home) && !length(stats$away)) return(NULL)
  value <- function(side, field) {
    x <- stats[[side]][[field]]
    if (is.null(x)) "—" else format(x, trim = TRUE)
  }
  row <- function(field, fields = field, suffix = "") {
    if (!any(fields %in% union(names(stats$home), names(stats$away)))) return(NULL)
    cell <- function(side) {
      values <- vapply(fields, function(key) value(side, key), character(1))
      if (all(values == "—")) return("—")
      paste0(paste(values, collapse = "/"), suffix)
    }
    shiny::tags$tr(shiny::tags$td(cell("home")), shiny::tags$th(scope="row", fm_msg(paste0("match.stat.", field))),
      shiny::tags$td(cell("away")))
  }
  h <- stats$home$possession_percentage
  a <- stats$away$possession_percentage
  bar <- length(h)==1L && length(a)==1L && h>=0 && a>=0 && abs(h+a-100)<0.001
  shiny::div(class="fm-match-comparison", shiny::h4(fm_msg("match.stats_heading")),
    shiny::tags$table(class="table table-sm", shiny::tags$thead(shiny::tags$tr(
      shiny::tags$th(scope="col",home), shiny::tags$th(scope="col",fm_msg("match.statistic")), shiny::tags$th(scope="col",away))),
      shiny::tags$tbody(row("possession_percentage", suffix="%"),
        if (bar) shiny::tags$tr(`aria-hidden`="true", shiny::tags$td(colspan=3,
          shiny::div(class="fm-possession-bar",shiny::span(style=sprintf("width:%f%%",h))))),
        row("passes",c("accurate_pass","total_pass")), lapply(tail(lineup_club_stat_fields,-3L), row))))
}

lineup_match_parse <- function(match, fixture, observed_at) {
  if(!is.list(match)||!all(vapply(match[c('r','h','a','info')],is.list,logical(1)))||
     !is.list(match$h$id)||!is.list(match$a$id)||!identical(mvp_text(match$`_id`),fixture$match_id)||
     !identical(mvp_text(match$r$`_id`),fixture$round_id)||
     !identical(mvp_text(match$h$id$`_id`),fixture$home_id)||
     !identical(mvp_text(match$a$id$`_id`),fixture$away_id))return(NULL)
  status <- mvp_text(match$st)
  minute <- fm_number(match$info$min)
  score <- c(home=fm_number(match$h$score),away=fm_number(match$a$score))
  players <- function(side) {
    if(!is.list(side$ps)||length(side$ps)>60L)return(NULL)
    rows <- lapply(side$ps,function(entry){
      if(!is.list(entry)||!is.list(entry$p)||!is.list(entry$s))return(NULL)
      p <- entry$p
      s <- entry$s
      id <- mvp_text(p$`_id`)
      name <- mvp_text(p$name)
      participation <- mvp_text(s$st)
      if(!nzchar(id)||!nzchar(name)||!nzchar(participation))return(NULL)
      if(!participation%in%c('st','bc'))return(list(id=id,participation=participation))
      stats <- mvp_records(s$po)
      if(length(stats)>100L)stats <- list()
      stats <- Filter(is.list,stats)
      points <- data.frame(
        mode=vapply(stats,function(x)mvp_text(x$mode),character(1)),
        role=vapply(stats,function(x)mvp_text(x$r),character(1)),
        value=vapply(stats,function(x)fm_number(x$p),numeric(1)))
      points <- points[nzchar(points$mode)&is.finite(points$value),,drop=FALSE]
      list(id=id,name=name,participation=participation,role=mvp_text(s$role),
        position=fm_number(s$pos),points=points,statistics=lineup_match_player_stats(s$data))
    })
    ids <- vapply(rows,function(x)mvp_text(x$id),character(1))
    if(any(!nzchar(ids))||anyDuplicated(ids))return(NULL)
    Filter(function(p)p$participation%in%c('st','bc'),rows)
  }
  home <- players(match$h)
  away <- players(match$a)
  has_points <- function(rows) {
    starter_count <- sum(vapply(rows,function(p)p$participation=='st',logical(1)))
    starter_count==11L && all(vapply(rows,function(p)nrow(p$points)>0L,logical(1)))
  }
  list(has_stat_fields=TRUE,club_totals=list(home=lineup_club_totals(match$h$ts),away=lineup_club_totals(match$a$ts)),status=status,minute=minute,score=score,kickoff=fixture$kickoff,
    home_id=fixture$home_id,away_id=fixture$away_id,round_id=fixture$round_id,
    home=home,away=away,observed_at=observed_at,source_updated_at=mvp_text(match$uAt),
    complete=nzchar(status)&&all(is.finite(score))&&has_points(home)&&has_points(away))
}

lineup_match_same_fixture <- function(detail, fixture) {
  is.list(detail)&&identical(detail$round_id,fixture$round_id)&&
    identical(detail$home_id,fixture$home_id)&&identical(detail$away_id,fixture$away_id)&&
    identical(detail$kickoff,fixture$kickoff)
}

# Use the saved fixture calendar and last acknowledged snapshot through the
# private worker bridge. A browser or standalone caller has no source path.
get_lineup_match_details <- function(login, championship_id) {
  saved <- get0('fm_worker_saved_resource',mode='function',inherits=TRUE)
  result <- list(status='unavailable',matches=list())
  if(is.null(saved))return(result)
  now <- Sys.time()
  ctx <- resource_context(login,championship_id)
  args <- list(championship_id=championship_id)
  rounds <- saved('get_finished_rounds',args,ctx)
  calendar <- attr(rounds,'fixture_calendar')
  if(!identical(calendar$status,'ok')||!league_fixture_matches_valid(calendar$matches)||
     !all(vapply(c('account_id','championship_id','competition_id','season'),
       function(field)identical(calendar$scope[[field]],ctx[[field]]),logical(1))))stop('Incomplete source acquisition')

  bridge <- get0('fm_worker_stat_round',mode='function',inherits=TRUE)
  refs <- lineup_match_rounds(rounds,now)
  fixtures <- calendar$matches$rows
  windows <- Filter(Negate(is.null),refs)
  kickoff <- fm_time(fixtures$kickoff)
  visible <- rep(FALSE,nrow(fixtures))
  for(ref in windows){
    selected <- fixtures$round_id==ref$id
    if(!is.null(ref$group))selected <- selected & !is.na(kickoff) & kickoff>=ref$starts_at & kickoff<=ref$ends_at
    visible <- visible | selected
  }
  game <- if (!is.null(bridge)) bridge('work',list(visible=as.list(fixtures$match_id[visible])))
  changes <- if (isTRUE(game$open) || length(game$rounds)) stat_worker_calendar(rounds,game,ctx,saved,bridge) else list()
  recovery <- names(Filter(function(x) isTRUE(x$recover),game$matches))
  fixtures <- fixtures[visible | fixtures$match_id %in% recovery,,drop=FALSE]
  fixtures <- fixtures[!duplicated(fixtures$match_id)&!duplicated(fixtures$match_id,fromLast=TRUE),,drop=FALSE]
  prior <- saved('get_lineup_match_details',args,ctx)
  old <- prior$matches
  result$status <- 'ok'
  result$attempts <- prior$attempts[intersect(names(prior$attempts),fixtures$match_id)] %||% list()
  due <- rep(Inf,nrow(fixtures))
  kickoff <- as.numeric(fm_time(fixtures$kickoff))
  for(i in seq_len(nrow(fixtures))){
    row <- fixtures[i,,drop=FALSE]
    id <- row$match_id
    previous <- old[[id]]
    if(!lineup_match_same_fixture(previous,row))previous <- NULL
    if(!is.null(previous))result$matches[[id]] <- previous
    if(is.na(kickoff[i])||kickoff[i]>as.numeric(now)||!nzchar(row$home_id)||!nzchar(row$away_id))next
    # Revisit finished results for provider corrections, then reuse indefinitely
    # while the round remains visible. Retry incomplete results on later sweeps.
    legacy_cards <- identical(as.integer(game$matches[[id]]$category),2L) && !isTRUE(previous$game_stats$version==3L)
    need_stats <- id %in% recovery && (!isTRUE(previous$game_stats$complete) || legacy_cards)
    if(!need_stats && !is.null(previous$club_totals)&&isTRUE(previous$has_stat_fields)&&isTRUE(previous$complete)&&identical(previous$status,'F')){
      observed <- as.numeric(fm_time(previous$observed_at))
      if(observed>=kickoff[i]+48*3600&&!isTRUE(previous$refresh_incomplete))next
      due[i] <- observed+6*3600
    }else{
      due[i] <- if(is.null(previous))kickoff[i] else as.numeric(fm_time(previous$observed_at))+60
    }
    last_attempt <- fm_number(result$attempts[[id]])
    if(is.finite(last_attempt))due[i] <- max(due[i],last_attempt+60)
  }
  # Give recent/live games priority over initial backfill. Oldest due first
  # within each group gives every simultaneous fixture a turn.
  eligible <- which(due<=as.numeric(now))
  recent <- kickoff[eligible]>=as.numeric(now)-3*3600
  for(i in head(eligible[order(!recent,due[eligible])],6L)){
    row <- fixtures[i,,drop=FALSE]
    id <- row$match_id
    response <- mvp_api_answer(login,'https://api.futmondo.com/2/match/fetchmatch',list(matchId=id),
      request_answer=structure(list(),names=character()))
    stamp <- attr(response,'observed_at') %||% now
    detail <- if(identical(response$status,'ok'))lineup_match_parse(response$answer$match,row,stamp)
    game_stats <- if(!is.null(detail) && id %in% names(game$matches))
      stat_match_counts(response$answer$match,game$matches[[id]]$category)
    previous <- result$matches[[id]]
    if(!is.null(detail)&&(!isTRUE(previous$complete)||isTRUE(detail$complete))){
      result$matches[[id]] <- detail
      result$attempts[[id]] <- NULL
    }else{
      result$attempts[[id]] <- as.numeric(now)
      if(!is.null(previous)){
        previous$refresh_incomplete <- TRUE
        result$matches[[id]] <- previous
      }
    }
    # Fantasy-point coverage is independent of event coverage, especially for bench bookings.
    if (!is.null(game_stats)) {
      game_stats$observed_at <- pick_stamp(stamp)
      game_stats$source_at <- detail$source_updated_at
      result$matches[[id]]$game_stats <- game_stats
    }
  }
  updates <- list()
  for (id in intersect(names(result$matches),names(game$matches))) {
    detail <- result$matches[[id]]
    stats <- detail$game_stats
    stored <- game$matches[[id]]$at
    if (is.null(stats) || (!is.null(stored) && isTRUE(fm_time(stored)>=fm_time(stats$observed_at)))) next
    source <- fm_time(stats$source_at)
    updates[[id]] <- c(list(id=id,round=detail$round_id,kickoff=detail$kickoff,
      observed_at=stats$observed_at,source_at=if(length(source) && !is.na(source)) pick_stamp(source)),
      stats[c('players','complete','final')])
  }
  if (length(updates) || length(changes)) {
    bridge('record',list(matches=unname(updates),calendar=unname(changes),
      calendar_at=attr(rounds,'snapshot_observed_at')))
  }
  attr(result,'complete') <- all(vapply(fixtures$match_id[!is.na(kickoff)&kickoff<=as.numeric(now)],
    function(id)isTRUE(result$matches[[id]]$complete)&&!isTRUE(result$matches[[id]]$refresh_incomplete),logical(1)))
  result
}

# An explicit match-card check is a foreground read. The normal round worker
# still publishes its independent rolling sheet for passive browsing.
lineup_match_expiry <- function(detail) {
  stamp <- as.numeric(fm_time(detail$observed_at))
  if(!isTRUE(detail$complete))return(stamp+15)
  if(!identical(detail$status,'F'))return(stamp+30)
  if(isTRUE(fm_time(detail$observed_at)>=fm_time(detail$kickoff)+48*3600))return(stamp+365*86400)
  stamp+6*3600
}

lineup_match_newer <- function(first,second) {
  if(is.null(first))return(second)
  if(is.null(second))return(first)
  if(isTRUE(fm_time(second$observed_at)>=fm_time(first$observed_at)))second else first
}

lineup_match_fetch <- function(auth,row,owner,current) {
  body<-jsonlite::toJSON(list(header=list(userid=auth[['userid']],token=auth[['token']]),
    query=list(matchId=row$match_id),answer=structure(list(),names=character())),auto_unbox=TRUE)
  stamp<-Sys.time()
  promises::then(fm_async_http('https://api.futmondo.com/2/match/fetchmatch','POST',body,
    c(`Content-Type`='application/json; charset=utf-8'),owner=owner,priority='interactive',before_dispatch=current),
    function(response){
      if(length(response$content)>4*1024^2)stop('Match response exceeds limit')
      answer<-lineup_api_answer(jsonlite::fromJSON(rawToChar(response$content),simplifyVector=FALSE))
      detail<-lineup_match_parse(answer$match,row,stamp)
      if(is.null(detail)||(!length(detail$home)&&!length(detail$away)&&!all(is.finite(detail$score))))
        stop('Missing match observation')
      detail$stat_events <- stat_match_counts(answer$match)
      detail
    })
}

lineup_match_store <- function(ctx,row,owner,detail=NULL) {
  scope<-as.list(ctx[c('account_id','championship_id','competition_id','season','scoring_version')])
  scope<-c(scope,list(round_id=row$round_id,match_id=row$match_id))
  url<-paste0(sub('/$','',get_sb_url()),'/rest/v1/lineup_match_details')
  headers<-c(apikey=get_sb_key(),Authorization=paste('Bearer',get_sb_key()),`Content-Type`='application/json')
  if(!nzchar(get_sb_url())||!nzchar(get_sb_key()))return(promises::promise_reject(simpleError('Match store unavailable')))
  if(is.null(detail)){
    url<-httr::modify_url(url,query=c(lapply(scope,function(x)paste0('eq.',x)),list(select='payload',limit='1')))
    return(promises::then(fm_async_read_http(url,'GET',headers=headers,owner=owner,priority='interactive',timeout=5),
      function(response){
        if(length(response$content)>1048576L)stop('Invalid stored match size')
        records<-jsonlite::fromJSON(rawToChar(response$content),simplifyVector=FALSE)
        if(!length(records))return(NULL)
        value<-fm_worker_decode(records[[1L]]$payload)
        if(!lineup_match_same_fixture(value,row))return(NULL)
        value
      }))
  }
  events <- detail$stat_events
  detail$stat_events <- NULL
  if (!is.null(events)) events$kickoff <- row$kickoff
  data<-c(scope,list(observed_at=rival_finance_stamp(detail$observed_at),
    valid_until=rival_finance_stamp(fm_time(lineup_match_expiry(detail))),
    complete=isTRUE(detail$complete),payload=fm_worker_encode(detail),stat_events=events,
    stat_source_at=if(length(events) && isTRUE(!is.na(fm_time(detail$source_updated_at)))) pick_stamp(detail$source_updated_at)))
  promises::then(fm_async_http(httr::modify_url(url,query=list(on_conflict=paste(names(scope),collapse=','))),
    'POST',fm_worker_json(data),c(headers,Prefer='resolution=merge-duplicates,return=minimal'),
    owner=owner,priority='interactive',timeout=8),function(response)TRUE)
}

lineup_match_check <- function(auth,ctx,row,owner,prior,force,current,show) {
  fresh<-function(detail)isTRUE(detail$has_stat_fields)&&!isTRUE(detail$refresh_incomplete)&&
    isTRUE(fm_time(detail$observed_at)<=Sys.time())&&isTRUE(lineup_match_expiry(detail)>as.numeric(Sys.time()))&&
    !(identical(row$status,'F')&&!identical(detail$status,'F'))
  if(!force&&isTRUE(prior$complete)&&fresh(prior))return(promises::promise_resolve(prior))
  # A failed cache read still permits the explicitly requested source check.
  read<-if(force)promises::promise_resolve(NULL) else
    promises::catch(lineup_match_store(ctx,row,owner),function(e)NULL)
  promises::then(read,function(saved){
    if(!current())return(NULL)
    best<-lineup_match_newer(prior,saved)
    if(!is.null(best))show(best)
    if(!force&&fresh(best)&&(isTRUE(best$complete)||identical(best,saved)))return(best)
    promises::then(lineup_match_fetch(auth,row,owner,current),function(detail){
      if(!is.null(best))for(side in c('home','away')){
        if(!length(detail[[side]])&&length(best[[side]])){
          detail[[side]]<-best[[side]]
          detail$points_observed_at<-best$points_observed_at %||% best$observed_at
        }
      }
      if(current())show(detail)
      promises::then(lineup_match_store(ctx,row,owner,detail),function(ok)detail,function(error){
        attr(detail,'save_failed')<-TRUE
        detail
      })
    })
  })
}

lineup_match_provisional <- function(detail) {
  phase <- tolower(mvp_text(detail$status))
  if (!nzchar(phase) || phase %in% c('f', lineup_pending_statuses, 'postponed', 'cancelled', 'abandoned')) return(FALSE)
  phase %in% c('live','first half','half time','half-time','second half','extra time','running','started') ||
    isTRUE(fm_number(detail$minute) > 0)
}

lineup_match_points <- function(player, mode, custom=NULL, provisional=FALSE) {
  points <- player$points
  if(!is.data.frame(points)||!nrow(points))return(NA_real_)
  lookup <- function(key, exact_role=TRUE) {
    rows <- points[points$mode==key,,drop=FALSE]
    if(exact_role)rows <- rows[rows$role==player$role,,drop=FALSE]
    if(!nrow(rows))return(NA_real_)
    if(exact_role&&length(unique(rows$value))>1L)return(NA_real_)
    rows$value[1L]
  }
  if(!identical(mode,'custom'))return(lookup(mode))
  stats_mode <- mvp_text(custom$stats)
  media <- mvp_records(custom$media)
  weights <- vapply(media,function(x)fm_number(x$pct),numeric(1))
  if(any(!is.finite(weights)|weights<0|weights>100))return(NA_real_)
  active <- which(weights>0)
  values <- vapply(media[active],function(x)lookup(mvp_text(x$media),FALSE),numeric(1))
  if(nzchar(stats_mode)){
    stats <- lookup(stats_mode)
    if(is.na(stats))stats <- lookup(stats_mode,FALSE)
    values <- c(values*weights[active]/100,stats)
  }else values <- values*weights[active]/100
  # The official match scorer sums the components already published in po.
  if (provisional) values <- values[is.finite(values)]
  if(!length(values)||anyNA(values))NA_real_ else sum(values)
}

# The official calendar card shows a score only for a final or a reported
# minute. Scheduled sides may already carry placeholder zeroes.
lineup_fixture_result <- function(row, observed_at, detail=NULL) {
  result <- function(status,minute,home,away,stamp) {
    minute <- league_fixture_count(minute)
    goals <- c(league_fixture_count(home),league_fixture_count(away))
    if(any(!nzchar(goals)))return(NULL)
    final <- identical(status,'F')
    phase <- tolower(mvp_text(status))
    playing <- phase %in% c('first half','second half','half time','half-time','extra time','live')
    if(!final){
      if(phase %in% lineup_pending_statuses || phase=='postponed' ||
         (!playing && !isTRUE(fm_number(minute)>0)) ||
         isTRUE(fm_time(row$kickoff)>fm_time(stamp)))return(NULL)
    }
    label <- if(final)'Finished' else if(nzchar(minute))paste0(minute,'′') else status
    list(score=paste(goals,collapse=' – '),label=label,
      final=final,observed_at=stamp)
  }
  calendar <- result(row$status,row$minute,row$home_score,row$away_score,observed_at)
  if(!lineup_match_same_fixture(detail,row)||length(detail$score)!=2L)return(calendar)
  other <- result(detail$status,detail$minute,detail$score[1L],detail$score[2L],detail$observed_at)
  if(is.null(other))return(calendar)
  if(is.null(calendar))return(if(identical(row$status,'F')&&!other$final)NULL else other)
  if(calendar$final!=other$final)return(if(calendar$final)calendar else other)
  if(isTRUE(fm_time(other$observed_at)>fm_time(calendar$observed_at)))other else calendar
}

lineup_match_status <- function(detail, fixture, now=Sys.time()) {
  status <- mvp_text(detail$status,mvp_text(fixture$status))
  if(!nzchar(status))status <- mvp_text(fixture$status)
  minute <- fm_number(detail$minute)
  if(status=='F')return('Finished')
  if(is.finite(minute)&&minute>0)return(paste0('Reported match minute · ',minute,'′'))
  if(isTRUE(fm_time(fixture$kickoff)>now))return('Scheduled')
  'Awaiting match status'
}
