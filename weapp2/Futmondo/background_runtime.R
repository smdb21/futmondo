# Bounded saving of observations already fetched by active views.
.persistence_state<-new.env(parent=emptyenv())
.persistence_state$queue<-list();.persistence_state$active<-NULL;.persistence_state$progress<-list()
.persistence_state$scheduled<-FALSE;.persistence_state$retry_timer<-NULL;.persistence_state$errors<-list();.persistence_state$acknowledged<-list()
# Completion signal lets active backfills yield to the bounded write queue.
.persistence_state$revision<-shiny::reactiveVal(0L)
.persistence_max_jobs_per_owner<-25L
.persistence_retry_max<-2L
.persistence_retry_base_seconds<-0.25
persistence_job_scope<-function(name,args){
 identity<-list(fn=name)
 if(identical(name,"supabase_round_history_batch_direct")&&length(args)==1L&&length(args[[1]])){
  marker<-tail(args[[1]],1L)[[1]][[2]]
  identity$context<-marker[intersect(c("championship_id","player_id","season","scoring_version"),names(marker))]
  return(as.character(openssl::sha256(serialize(identity,NULL))))
 }
 if(name%in%c("supabase_fact_batch_direct","supabase_pressroom_history_batch_direct")&&length(args)==1L){identity$operations<-vapply(args[[1]],function(op)persistence_job_scope("supabase_post_direct",op),character(1));return(as.character(openssl::sha256(serialize(identity,NULL))))}
 if(identical(name,"supabase_post_direct")&&length(args)>=2L){
  identity$table<-args[[1]];payload<-args[[2]];conflict<-if(length(args)>=3L)args[[3]]else supabase_conflict_key(args[[1]])
  fields<-if(length(conflict)==1L&&!is.na(conflict))setdiff(strsplit(conflict,",",fixed=TRUE)[[1]],"observed_at")else "id"
  rows<-if(is.data.frame(payload))lapply(seq_len(nrow(payload)),function(i)as.list(payload[i,,drop=FALSE]))else if(is.list(payload)&&!is.null(names(payload)))list(payload)else payload
  if(length(fields)&&length(rows)&&all(vapply(rows,function(row)is.list(row)&&all(fields%in%names(row)),logical(1))))identity$rows<-sort(vapply(rows,function(row)as.character(openssl::sha256(serialize(row[fields],NULL))),character(1)))else identity$payload<-payload
 }else identity$args<-args
 as.character(openssl::sha256(serialize(identity,NULL)))
}

persistence_failure_message<-function(issues=list()){
  categories<-vapply(issues,function(x)fm_scalar(x$category,"write"),character(1))
  if("configuration"%in%categories)return("History saving is unavailable because the database is not configured. Live LigaRadar data is still available.")
  if("authorization"%in%categories)return("History could not be saved because database access was denied.")
  if("schema"%in%categories)return("History could not be saved because the database needs an update.")
  "Some history could not be saved. Live data remains available; Refresh to retry."
}
persistence_record_result<-function(job,ok,issues=list()){
 errors<-.persistence_state$errors[[job$owner]] %||% list();key<-job$error_key %||% job$key
 errors[[key]]<-if(isTRUE(ok))NULL else persistence_failure_message(issues)
 if(length(errors)>64L)errors<-tail(errors,64L)
 .persistence_state$errors[[job$owner]]<-if(length(errors))errors else NULL
 if(length(.persistence_state$errors)>128L).persistence_state$errors<-tail(.persistence_state$errors,128L)
 if(isTRUE(ok)){.persistence_state$acknowledged[[job$key]]<-Sys.time();if(length(.persistence_state$acknowledged)>256L).persistence_state$acknowledged<-.persistence_state$acknowledged[-1]};shiny::isolate(.persistence_state$revision(.persistence_state$revision()+1L))
 for(callback in job$callbacks)tryCatch(callback(isTRUE(ok)),error=function(e)NULL)
 invisible(ok)
}

persistence_operation_valid <- function(op) {
  if(!is.list(op)||length(op)<2L||length(op)>4L||!is.character(op[[1]])||length(op[[1]])!=1L||
     is.na(op[[1]])||!grepl("^[a-z][a-z0-9_]*$",op[[1]])||!is.list(op[[2]])||!length(op[[2]]))return(FALSE)
  if(length(op)>=3L&&!is.null(op[[3]])&&(!is.character(op[[3]])||length(op[[3]])!=1L||is.na(op[[3]])||
     !grepl("^[a-z][a-z0-9_]*(,[a-z][a-z0-9_]*)*$",op[[3]])))return(FALSE)
  length(op)<4L||(is.logical(op[[4]])&&length(op[[4]])==1L&&!is.na(op[[4]]))
}
persistence_operation_retry_safe <- function(op) {
  if(!persistence_operation_valid(op))return(FALSE)
  table<-op[[1]];conflict<-if(length(op)>=3L)op[[3]]else supabase_conflict_key(table)
  if(is.null(conflict)||length(conflict)!=1L||!nzchar(conflict))return(FALSE)
  fields<-strsplit(conflict,",",fixed=TRUE)[[1]];payload<-op[[2]]
  rows<-if(is.data.frame(payload))lapply(seq_len(nrow(payload)),function(i)as.list(payload[i,,drop=FALSE]))else
    if(!is.null(names(payload)))list(payload)else payload
  if(!length(rows)||!all(vapply(rows,function(row)is.list(row)&&all(fields%in%names(row))&&
      all(vapply(row[fields],function(value)length(value)==1L&&!is.na(value)&&nzchar(as.character(value)),logical(1))),logical(1))))return(FALSE)
  # Ignore-on-conflict cannot roll existing values back. The complete snapshot
  # table independently rejects observations older than its current row.
  if(length(op)>=4L&&isTRUE(op[[4]]))return(TRUE)
  if(identical(table,"complete_history_baselines"))return(TRUE)
  timestamp<-intersect(fields,c("observed_at","checked_at","recorded_at"))
  length(timestamp)>0L&&all(vapply(rows,function(row)all(!is.na(fm_time(unlist(row[timestamp],use.names=FALSE)))),logical(1)))
}

defer_persistence<-function(fn,args=list(),context=getOption("futmondo.persistence_context"),on_complete=NULL,retained_bytes=0){
  if(!is.numeric(retained_bytes)||length(retained_bytes)!=1L||!is.finite(retained_bytes)||retained_bytes<0)return(FALSE)
  if(isTRUE(getOption("futmondo.offline",FALSE))){if(is.function(on_complete))on_complete(TRUE);return(invisible(TRUE))}
  name<-if(is.character(fn))fn else deparse(substitute(fn))
  if(!name%in%c("supabase_post_direct","supabase_fact_batch_direct","supabase_round_history_batch_direct","supabase_pressroom_history_batch_direct"))return(FALSE)
  if(identical(name,"supabase_post_direct")&&!persistence_operation_valid(args))return(FALSE)
  if(identical(name,"supabase_fact_batch_direct")&&(length(args)!=1L||!supabase_fact_batch_valid(args[[1]])))return(FALSE)
  if(identical(name,"supabase_pressroom_history_batch_direct")&&(length(args)!=1L||!supabase_pressroom_history_batch_valid(args[[1]])))return(FALSE)
  if(identical(name,"supabase_round_history_batch_direct")&&(length(args)!=1L||!supabase_round_history_batch_valid(args[[1]])))return(FALSE)
  domain<-if(requireNamespace("shiny",quietly=TRUE))shiny::getDefaultReactiveDomain()else NULL
  owner<-fm_scalar(context$account_id %||% if(!is.null(domain))domain$userData$futmondo_user_id else NULL,"server")
  session_id<-fm_scalar(context$session_id %||% if(!is.null(domain))domain$token else NULL,owner)
  key<-as.character(openssl::sha256(serialize(list(owner,name,args),NULL)))
  existing<-c(.persistence_state$queue,if(!is.null(.persistence_state$active))list(.persistence_state$active)else list())
  stamp<-.persistence_state$acknowledged[[key]]
  if(!is.null(stamp)&&as.numeric(difftime(Sys.time(),stamp,units="secs"))<3600){if(is.function(on_complete))on_complete(TRUE);return(invisible(TRUE))}
  payload_bytes<-as.numeric(object.size(args))
  retained<-sum(vapply(existing,function(x)as.numeric(x$bytes %||% object.size(x$args)),numeric(1)))
  bytes<-payload_bytes+retained_bytes
  job<-list(fn=name,args=args,owner=owner,session_id=session_id,key=key,bytes=bytes,error_key=persistence_job_scope(name,args),callbacks=if(is.function(on_complete))list(on_complete)else list())
  duplicate <- which(vapply(existing,function(x)identical(x$key,key),logical(1)))
  if(length(duplicate)){
    if(is.function(on_complete)){
      if(retained+retained_bytes>16*1024^2){persistence_record_result(job,FALSE);return(FALSE)}
      if(!is.null(.persistence_state$active)&&identical(.persistence_state$active$key,key)){
        .persistence_state$active$callbacks<-c(.persistence_state$active$callbacks,list(on_complete))
        .persistence_state$active$bytes<-.persistence_state$active$bytes+retained_bytes
      }else for(i in seq_along(.persistence_state$queue))if(identical(.persistence_state$queue[[i]]$key,key)){
        .persistence_state$queue[[i]]$callbacks<-c(.persistence_state$queue[[i]]$callbacks,list(on_complete))
        .persistence_state$queue[[i]]$bytes<-.persistence_state$queue[[i]]$bytes+retained_bytes
      }
    }
    return(invisible(TRUE))
  }
  if(payload_bytes>1024^2||retained+bytes>16*1024^2){persistence_record_result(job,FALSE);return(FALSE)}
  if(length(existing)>=200L||sum(vapply(existing,function(x)identical(x$owner,owner),logical(1)))>=.persistence_max_jobs_per_owner){persistence_record_result(job,FALSE);return(FALSE)}
  .persistence_state$queue[[length(.persistence_state$queue)+1L]]<-job
  if(is.function(.persistence_state$retry_timer)){.persistence_state$retry_timer();.persistence_state$retry_timer<-NULL;later::later(persistence_tick,0)}
  if(!.persistence_state$scheduled){.persistence_state$scheduled<-TRUE;later::later(persistence_tick,0)}
  invisible(TRUE)
}
cancel_persistence_jobs<-function(owner,session_id=NULL){
  matches<-function(job)identical(job$owner,owner)&&(is.null(session_id)||identical(job$session_id,session_id))
  canceled<-Filter(matches,.persistence_state$queue)
  .persistence_state$queue<-Filter(function(job)!matches(job),.persistence_state$queue)
  active<-.persistence_state$active;dropped<-length(canceled)
  for(job in canceled)persistence_record_result(job,FALSE)
  if(!is.null(active)&&matches(active)){.persistence_state$active<-NULL;persistence_record_result(active,FALSE);fm_transport_cancel(paste0("persistence:",active$session_id));dropped<-dropped+1L;later::later(persistence_tick,0)}
  if(is.function(.persistence_state$retry_timer)){.persistence_state$retry_timer();.persistence_state$retry_timer<-NULL}
  if(is.null(.persistence_state$active)){if(length(.persistence_state$queue))later::later(persistence_tick,0)else .persistence_state$scheduled<-FALSE}
  invisible(dropped)
}
background_sync_status<-function(user_id){
  jobs<-c(.persistence_state$queue,if(!is.null(.persistence_state$active))list(.persistence_state$active)else list())
  errors<-unlist(.persistence_state$errors[[fm_scalar(user_id,"")]],use.names=FALSE)
  list(pending=sum(vapply(jobs,function(x)identical(x$owner,user_id),logical(1))),error=if(length(errors))paste(unique(errors),collapse=" ")else NULL,progress=NULL)
}
# Only immutable observation upserts are retried here. Explicit Futmondo
# transactions never use this queue. Preserve structured status before logging
# sanitization, and never inspect or expose private response bodies.
persistence_error_issue <- function(error) {
  status<-suppressWarnings(as.integer(if(is.list(error))error$http_status %||% error$status_code else NULL))
  message<-if(inherits(error,"condition"))conditionMessage(error)else ""
  if(length(status)!=1L||is.na(status)){
    status<-if(grepl("^HTTP[ :]+[1-5][0-9]{2}([^0-9]|$)",message))as.integer(sub("^HTTP[ :]+([1-5][0-9]{2}).*$","\\1",message))else NA_integer_
  }
  cancelled<-inherits(error,"fm_async_cancelled")||identical(message,"Session request cancelled")
  category<-if(cancelled)"cancelled"else if(status%in%c(401L,403L))"authorization"else
    if(status%in%c(400L,404L,422L))"schema"else if(is.list(error)&&identical(error$category,"network"))"connection"else "write"
  retryable<-!cancelled&&(identical(category,"connection")||status%in%c(408L,429L)||(!is.na(status)&&status>=500L&&status<=599L))
  list(category=category,http_status=status,retryable=retryable)
}

persistence_tick<-function(){
  if(is.function(.persistence_state$retry_timer)){.persistence_state$retry_timer();.persistence_state$retry_timer<-NULL}
  if(!is.null(.persistence_state$active))return(invisible(TRUE))
  if(!length(.persistence_state$queue)){.persistence_state$scheduled<-FALSE;return(invisible(TRUE))}
  now<-as.numeric(Sys.time())
  ready<-which(vapply(.persistence_state$queue,function(job)is.null(job$retry_after)||job$retry_after<=now,logical(1)))
  if(!length(ready)){
    due<-min(vapply(.persistence_state$queue,function(job)job$retry_after,numeric(1)))
    .persistence_state$retry_timer<-later::later(function(){.persistence_state$retry_timer<-NULL;persistence_tick()},max(0,due-now));return(invisible(TRUE))
  }
  selected<-ready[1L];job<-.persistence_state$queue[[selected]]
  .persistence_state$queue<-.persistence_state$queue[-selected]
  attempt<-new.env(parent=emptyenv());job$attempt<-attempt;.persistence_state$active<-job
  operations<-list();index<-1L;retry_safe<-FALSE
  finish<-function(ok,issues=list()){
    if(!identical(.persistence_state$active$attempt,attempt))return(NULL)
    job$callbacks<-.persistence_state$active$callbacks
    job$bytes<-.persistence_state$active$bytes
    .persistence_state$active<-NULL
    transient<-retry_safe&&!isTRUE(ok)&&length(issues)&&isTRUE(issues[[1]]$retryable)
    if(transient&&(job$retry_count %||% 0L)<.persistence_retry_max){
      job$retry_count<-(job$retry_count %||% 0L)+1L
      job$retry_after<-as.numeric(Sys.time())+.persistence_retry_base_seconds*2^(job$retry_count-1L)
      job$operation_index<-index
      .persistence_state$queue<-c(.persistence_state$queue,list(job))
    }else if(isTRUE(ok)&&index<length(operations)){
      job$operation_index<-index+1L;job$retry_after<-NULL
      .persistence_state$queue<-c(list(job),.persistence_state$queue)
    }else persistence_record_result(job,ok,issues)
    later::later(persistence_tick,0);NULL
  }
  failed<-function(error){finish(FALSE,list(persistence_error_issue(error)));NULL}
  tryCatch({
    operations<-if(job$fn%in%c("supabase_fact_batch_direct","supabase_round_history_batch_direct","supabase_pressroom_history_batch_direct"))job$args[[1]]else list(job$args)
    index<-job$operation_index %||% 1L
    if(length(index)!=1L||!is.numeric(index)||is.na(index)||index<1L||index>length(operations))stop("Invalid persistence operation")
    op<-operations[[index]]
    if(!persistence_operation_valid(op))stop("Invalid persistence operation")
    retry_safe<-persistence_operation_retry_safe(op)
    table<-op[[1]];payload<-op[[2]];conflict<-if(length(op)>=3L)op[[3]]else supabase_conflict_key(table)
    if(!nzchar(get_sb_url())||!nzchar(get_sb_key())){finish(FALSE,list(list(category="configuration")));return(invisible(FALSE))}
    wire<-supabase_write_request(table,payload,conflict,length(op)>=4L&&isTRUE(op[[4]]))
    url<-httr::modify_url(paste0(get_sb_url(),"/rest/v1/",wire$path),query=if(!is.null(wire$conflict))list(on_conflict=wire$conflict)else NULL)
    headers<-c(apikey=get_sb_key(),Authorization=paste("Bearer",get_sb_key()),`Content-Type`="application/json",Prefer=if(length(op)>=4L&&isTRUE(op[[4]]))"resolution=ignore-duplicates" else "resolution=merge-duplicates")
    request<-fm_async_http(url,"POST",wire$body,headers,owner=paste0("persistence:",job$session_id))
    promises::then(request,function(response){
      if(identical(table,"round_dream_team"))tryCatch(invalidate_mvp_saved_cache(),error=function(e)NULL)
      finish(TRUE)
    },failed)
  },error=failed)
  invisible(TRUE)
}
# Immutable event fingerprints are acknowledged only after all fact writes.
pressroom_locker_ack_callback<-function(context,hashes){
 force(context);force(hashes)
 resource<-"history_write_ack_locker";key<-api_cache_key(resource,context=context)
 function(ok){
  if(!isTRUE(ok))return(invisible(FALSE))
  known<-api_cache_env[[key]]$data$hashes %||% character();known[names(hashes)]<-hashes
  resource_store(key,list(hashes=known),context,resource)
  if(!is.null(api_cache_env[[key]]))api_cache_env[[key]]$expires_at<-as.numeric(Sys.time())+7*86400
  invisible(TRUE)
 }
}

record_acquired_resource<-function(resource,data,context){
  if(is.null(data)||identical(attr(data,"fetch_status"),"stale"))return(invisible(FALSE))
  old<-getOption("futmondo.persistence_context");options(futmondo.persistence_context=context)
  on.exit(options(futmondo.persistence_context=old),add=TRUE)
  if(identical(resource,"active_championship_objects")&&is.list(data)){
    rows<-normalize_active_league_contexts(data,context$account_id,attr(data,"observed_at") %||% Sys.time())
    for(row in rows){remember_league_context(row);persist_league_context(row,context)}
  }
  if(startsWith(resource,"lineup_")&&is.list(data)){
    row<-remember_league_scoring(context,data,attr(data,"observed_at") %||% Sys.time())
    if(!is.null(row)){
      persist_league_context(row,context)
      supabase_post("league_rule_snapshots",list(championship_id=row$championship_id,competition_id=row$competition_id,
        season=row$season,scoring_version=row$scoring_version,observed_at=row$observed_at,configuration=row$payload))
    }
  }
  league<-context$championship_id
  if(is.data.frame(data)&&grepl("^championshipplayers_|^roster_|^market_",resource)&&!grepl("^roster_(facts|payload)_",resource)){
    memberships<-normalize_player_memberships(data,context)
    if(nrow(memberships))supabase_post("player_membership_observations",memberships,
      conflict="player_id,competition_id,season,observed_at,real_club_id",ignore_duplicates=TRUE)
  }
  if(resource%in%c(paste0("pressroom_",league),paste0("pressroom_locker_payments_",league))&&
     exists("persist_completed_history_baseline",mode="function"))persist_completed_history_baseline(resource,data,context)
  # Raw parsed locker rows are cached; only resolved merged payment facts persist.
  if(startsWith(resource,"pressroom_locker_payments_"))return(invisible(TRUE))
  if(identical(resource,"active_championship_objects")&&is.list(data)){
   champs<-dplyr::bind_rows(lapply(data$championships,function(champ){
    id<-fm_scalar(champ$id %||% champ$`_id`,"");name<-fm_scalar(champ$name,"")
    if(!nzchar(id)||!nzchar(name))return(NULL)
    data.frame(id=id,name=name,mode=fm_scalar(champ$mode),sport=fm_scalar(champ$sport))
   }))
   teams<-dplyr::bind_rows(lapply(data$championships,function(champ){
    team<-champ$userteam;id<-fm_scalar(team$id %||% team$`_id`,"");name<-fm_scalar(team$name,"");cid<-fm_scalar(champ$id %||% champ$`_id`,"")
    if(!nzchar(id)||!nzchar(name)||!nzchar(cid))return(NULL)
    data.frame(id=id,championship_id=cid,name=name)
   }))
   if(nrow(champs))supabase_post("championships",champs[!duplicated(champs$id),,drop=FALSE],conflict="id")
   if(nrow(teams))supabase_post("user_teams",teams[!duplicated(teams$id),,drop=FALSE],conflict="id")
   return(invisible(TRUE))
  }
  if(!nzchar(league))return(invisible(TRUE))
  if(grepl("^roster_bids_|^roster_",resource)&&!grepl("^roster_(facts|payload)_",resource)&&
     exists("persist_roster_offers",mode="function"))persist_roster_offers(data,context)
  if(startsWith(resource,"round_lineup_snapshot_")&&is.list(data)&&
     exists("persist_round_lineup_snapshot",mode="function")){
    persist_round_lineup_snapshot(data,context)
  }else if(startsWith(resource,"award_round_metadata_")&&is.list(data)&&
     exists("persist_award_calendar_snapshot",mode="function")){
    persist_award_calendar_snapshot(data,context)
  }else if(startsWith(resource,"classification_ranking_")&&is.list(data)){
    stamp<-attr(data,"observed_at")
    if(!isTRUE(data$from_saved)&&length(stamp)==1L&&!is.na(fm_time(stamp))&&
       nrow(classification_ranking_rows(data$answer,data$round_id,data$round_number))){
      payload<-list(kind="classification_round_ranking",round_id=data$round_id,round_number=data$round_number,answer=data$answer)
      evidence<-rival_finance_evidence(context$account_id,league,context$season,"eligibility",
        paste0("classification:",data$round_id),payload,stamp)
      persist_rival_finance_evidence(list(evidence),context)
    }
  }else if(grepl("^championshipplayers_",resource)&&is.data.frame(data)){
    sync_real_clubs_to_supabase(data);sync_players_to_supabase(data);log_player_history(data,league);log_player_daily_snapshots(data,league)
  }else if(grepl("^teams_",resource)&&is.data.frame(data)){
    sync_user_teams_to_supabase(data,league);log_user_team_history(data,championship_id=league)
  }else if(grepl("^team_info_",resource)&&is.list(data)){
    stamp<-attr(data,"observed_at");cash<-fm_number(data$budget);value<-fm_number(data$teamValue %||% data$team_value);points<-fm_number(data$points)
    if(nzchar(context$user_team_id)&&length(stamp)==1L&&!is.na(fm_time(stamp))&&any(is.finite(c(cash,value,points))))supabase_post("user_team_history",list(user_team_id=context$user_team_id,championship_id=league,observed_at=format(fm_time(stamp),"%Y-%m-%dT%H:%M:%OSZ",tz="UTC"),budget=cash,team_value=value,points=points))
  }else if(grepl("pressroom",resource)&&is.data.frame(data)){
    if("locker_event_id"%in%names(data)){
      locker<-data[!is.na(data$locker_event_id)&nzchar(data$locker_event_id),,drop=FALSE]
      hashes<-pressroom_history_fingerprints(locker)
      saved<-api_cache_env[[api_cache_key("history_write_ack_locker",context=context)]]$data$hashes %||% character()
      prior<-saved[names(hashes)];changed<-is.na(prior)|prior!=hashes
      locker<-locker[unname(changed),,drop=FALSE];hashes<-hashes[changed]
      season<-league_stable_season(league,context$account_id)
      evidence<-lapply(seq_len(nrow(locker)),function(i){
        # Store normalized payment facts; never authentication or actor profiles.
        fields<-intersect(c("id","locker_event_id","created","delivery_at","player_id","player_name","player_team_name","player_team_slug","buyer_team_id","buyer_team_name","seller_team_id","seller_team_name","price","is_clause"),names(locker))
        payload<-list(kind="locker_transfer",transfer=as.list(locker[i,fields,drop=FALSE]))
        rival_finance_evidence(context$account_id,league,season,"notifications",paste0("locker_transfer:",locker$locker_event_id[i]),payload,attr(data,"observed_at") %||% Sys.time())
      })
      if(length(evidence))persist_rival_finance_evidence(evidence,context,
        on_complete=pressroom_locker_ack_callback(context,hashes))
    }
    persist_auction_history(if("id"%in%names(data))data[!startsWith(as.character(data$id),"locker:"),,drop=FALSE]else data,league)
  }else if(grepl("^player_card_history$",resource)&&is.list(data)&&nrow(data$points)){
    points<-data$points;ctx<-data$context
    points<-points[points$source=="futmondo"&!is.na(fm_time(points$observed_at)),,drop=FALSE]
    previous<-data$previous_points
    if(nrow(points)&&is.data.frame(previous)&&nrow(previous)){
     index<-match(points$round_number,previous$round_number);new_date<-fm_time(points$date);old_date<-fm_time(previous$date[index])
     old_points<-previous$points[index]
     score_changed<-xor(is.na(points$points),is.na(old_points))|(!is.na(points$points)&!is.na(old_points)&points$points!=old_points)
     changed<-is.na(index)|score_changed|points$score_status!=previous$score_status[index]|(!is.na(new_date)&(is.na(old_date)|new_date!=old_date))
     points<-points[changed%in%TRUE,,drop=FALSE]
    }
    if(nrow(points)){rows<-data.frame(player_id=ctx$player_id,championship_id=ctx$championship_id,competition_id=ctx$competition_id,season=ctx$season,scoring_version=ctx$scoring_version,round=points$round_number,points=points$points,score_status=points$score_status,occurred_at=points$date,observed_at=points$observed_at);for(k in intersect(c("round_id","match_id","source_round_key","source_round_number"),names(points)))rows[[k]]<-points[[k]];supabase_post("player_match_observations",complete_point_identity(rows,ctx))}
  };invisible(TRUE)
}


persist_recent_points_snapshot <- function(payload,context,on_complete=NULL) {
  points <- payload$observations
  if(!is.data.frame(points)||nrow(points)>500L)return(FALSE)
  points<-complete_point_identity(points,context)
  checked_at <- fm_time(payload$checked_at)
  if(length(checked_at)!=1L||is.na(checked_at))return(FALSE)
  dimensions <- c("championship_id","player_id","competition_id","season","scoring_version")
  if(!is.list(context)||!all(dimensions%in%names(context))||
     any(!vapply(context[dimensions],function(value)is.character(value)&&length(value)==1L&&!is.na(value)&&nzchar(value),logical(1))))return(FALSE)
  if(nrow(points)&&(!all(dimensions%in%names(points))||
     !all(vapply(dimensions,function(field)all(!is.na(points[[field]])&points[[field]]==context[[field]]),logical(1)))))return(FALSE)
  operations <- list()
  if(nrow(points)){
    columns <- c("player_id","championship_id","competition_id","season","scoring_version","round","source_round_number","source_round_key","round_id","match_id","points","score_status","observed_at","occurred_at","round_start_at")
    if(!all(columns%in%names(points)))return(FALSE)
    for(i in seq.int(1L,nrow(points),by=100L))operations[[length(operations)+1L]] <- list(
      "player_match_observations",points[i:min(i+99L,nrow(points)),columns,drop=FALSE],
      "player_id,championship_id,competition_id,season,scoring_version,round,source_round_key,observed_at",FALSE)
  }
  marker <- data.frame(championship_id=context$championship_id,competition_id=context$competition_id,player_id=context$player_id,
    season=context$season,scoring_version=context$scoring_version,
    checked_at=format(checked_at,"%Y-%m-%dT%H:%M:%OS6Z",tz="UTC"),
    result_status=if(nrow(points))"scores"else "empty",point_count=nrow(points),row.names=NULL)
  if (isTRUE(payload$history_complete)) marker$reported_rounds <- I(list(as.list(unique(points$source_round_key))))
  operations[[length(operations)+1L]] <- list("player_round_history_checks",marker,
    "championship_id,competition_id,player_id,season,scoring_version,checked_at",TRUE)
  defer_persistence("supabase_round_history_batch_direct",list(operations),context,on_complete=on_complete)
}
