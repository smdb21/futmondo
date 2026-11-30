# Additional projection for game fixtures in the existing six-request match lane.
stat_match_counts <- function(match, category=NULL) {
  fields <- c("goals","goal_assist","yellow_card","red_card","penalty_missed","own_goals","penalty_conceded")
  read_side <- function(side) {
    if (!is.list(side$ps) || length(side$ps)>60L) return(NULL)
    statuses <- vapply(side$ps,function(p) mvp_text(p$s$st),character(1))
    ids <- vapply(side$ps,function(p) mvp_text(p$p$`_id`),character(1))
    if (sum(statuses=="st")!=11L || !all(statuses %in% c("st","bc","b","nc")) ||
        any(!nzchar(ids)) || anyDuplicated(ids)) return(NULL)
    setNames(lapply(side$ps,function(p) {
      values <- vapply(fields,function(k) {
        x <- p$s$data[[k]]
        if (k=="penalty_missed" && is.null(x)) x <- p$s$data$att_pen_miss
        if (is.null(x) && identical(p$s$st,"nc")) return(0)
        if (length(x)==1L && is.numeric(x) && is.finite(x) && x>=0 && x==floor(x)) x else NA_real_
      },numeric(1))
      yellow <- values[["yellow_card"]]
      red <- values[["red_card"]]
      # Futmondo suppresses its separate red award for a second-yellow dismissal.
      # Some match sheets supply only the aggregate card counts.
      second <- p$s$data$second_yellow
      if (is.null(second)) second <- as.numeric(yellow>=2 && red>0)
      if (length(second)!=1L || !is.numeric(second) || !second %in% c(0,1)) second <- NA_real_
      yellows <- max(yellow,2*second)
      direct <- if (isTRUE(second==1)) 0 else if (isTRUE(second==0)) red else NA_real_
      missed <- values[["penalty_missed"]]
      own <- values[["own_goals"]]
      conceded <- values[["penalty_conceded"]]
      adverse <- 4*own + 3*direct + yellows + 3*conceded + 2*missed
      unname(c(values["goals"],values["goal_assist"],adverse,sum(values[1:4]),missed,own,conceded,direct,yellows))
    }),ids)
  }
  home <- read_side(match$h)
  away <- read_side(match$a)
  if (is.null(home) || is.null(away) || length(intersect(names(home),names(away)))) return(NULL)
  players <- c(home,away)
  result <- list(version=3L,players=players,final=identical(match$st,"F"))
  if (!is.null(category)) result$complete <- result$final &&
    all(vapply(players,function(x) is.finite(x[category+1L]),logical(1)))
  result
}

# Reuse the match lane's validation after a calendar, player or club feed is durably stored.
stat_published_feeds <- function(snapshots, ctx, work) {
  saved <- function(handler, ...) {
    snapshot <- snapshots[[handler]]
    if (is.null(snapshot$value)) return(NULL)
    value <- fm_worker_decode(snapshot$value)
    if (!period_snapshot_matches(handler,ctx,value)) return(NULL)
    attr(value,"snapshot_observed_at") <- snapshot$observed_at
    attr(value,"snapshot_valid_until") <- snapshot$valid_until
    value
  }
  rounds <- saved("get_finished_rounds")
  if (!league_fixture_matches_valid(attr(rounds,"fixture_calendar")$matches)) return(list(type="result"))
  opening <- NULL
  capture <- function(action, data) { opening <<- data }
  changes <- stat_worker_calendar(rounds,work,ctx,saved,capture)
  list(type="result",opening=opening,calendar=unname(changes),calendar_at=attr(rounds,"snapshot_observed_at"))
}

stat_worker_calendar <- function(rounds, work, ctx, saved, bridge) {
  calendar <- attr(rounds,"fixture_calendar")
  rows <- calendar$matches$rows
  verified <- calendar$matches$rounds
  if (!identical(calendar$status,"ok") || !is.data.frame(rows) || !is.data.frame(verified) ||
      !all(c("round_id","match_id","kickoff") %in% names(rows)) || !all(c("round_id","complete") %in% names(verified)) ||
      !all(vapply(c("account_id","championship_id","competition_id","season"),function(k)
        identical(calendar$scope[[k]],ctx[[k]]),logical(1)))) return(list())
  stamp <- attr(rounds,"snapshot_observed_at")
  fresh <- isTRUE(fm_time(attr(rounds,"snapshot_valid_until"))>Sys.time()) &&
    isTRUE(calendar$valid_until>as.numeric(Sys.time())) && !nzchar(fm_scalar(calendar$refresh_error,""))
  changes <- list()
  if (!fresh || !length(stamp)) return(changes)
  check <- function(id) {
    fixtures <- rows[which(rows$round_id==id),,drop=FALSE]
    if (!id %in% verified$round_id[verified$complete %in% TRUE] || !nrow(fixtures) ||
        anyNA(fm_time(fixtures$kickoff)) || anyNA(fixtures$match_id) ||
        any(!nzchar(fixtures$match_id)) || anyDuplicated(fixtures$match_id)) return(NULL)
    list(round=id,fixtures=as.list(sort(fixtures$match_id)),kickoff=as.character(fixtures$kickoff[which.min(fm_time(fixtures$kickoff))]))
  }
  for (id in names(work$rounds)) {
    fact <- check(id)
    old <- work$rounds[[id]]
    if (!is.null(fact) && (!setequal(pick_ids(old$fixtures),pick_ids(fact$fixtures)) ||
        (!isTRUE(fm_time(fact$kickoff)==fm_time(old$kickoff)) &&
         (fm_time(old$kickoff)>Sys.time() || fm_time(fact$kickoff)<fm_time(old$kickoff))))) changes[[id]] <- fact
  }
  if (!isTRUE(work$open) || !isTRUE(attr(rounds,"catalog_complete"))) return(changes)
  future <- pick_future_calendar(rounds,ctx)
  next_round <- stat_next_fixture(future$rows,work$preferred)
  if (!nrow(next_round)) return(changes)
  id <- next_round$id
  fact <- check(id)
  if (is.null(fact) || id %in% names(work$rounds) || !isTRUE(fm_time(fact$kickoff)==fm_time(next_round$kickoff))) return(changes)
  read <- function(handler) saved(handler,list(championship_id=ctx$championship_id),ctx)
  catalog <- read("get_championship_players")
  clubs <- read("get_real_clubs")
  data <- pick_catalog(list(status="ok",data=catalog),list(status="ok",data=clubs))
  if (is.null(data)) return(changes)
  dates <- c(attr(catalog,"snapshot_valid_until"),attr(clubs,"snapshot_valid_until"),attr(rounds,"snapshot_valid_until"))
  observed <- c(attr(catalog,"snapshot_observed_at"),attr(clubs,"snapshot_observed_at"))
  if (length(dates)!=3L || length(observed)!=2L) return(changes)
  valid <- min(fm_time(dates),fm_time(calendar$valid_until))
  if (!isTRUE(valid>Sys.time())) return(changes)
  fields <- setdiff(names(data),"id")
  pool <- setNames(lapply(seq_len(nrow(data)),function(i) as.list(data[i,fields,drop=FALSE])),data$id)
  bridge("open",c(fact,list(number=next_round$number,pool=pool,valid_until=pick_stamp(valid),
    calendar_at=stamp,catalog_at=pick_stamp(min(fm_time(observed))))))
  changes
}
