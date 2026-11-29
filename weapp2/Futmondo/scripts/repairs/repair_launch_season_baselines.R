# Run from the project root. Each PATCH compares the old content hash and
# observation time. An intervening write or identity collision fails verification.
suppressPackageStartupMessages({
  source("futmondo_functions.R")
  source("supabase_connector.R")
  source("history_baseline_store.R")
})
stopifnot(nzchar(get_sb_key()), nzchar(get_sb_url()))
apply <- "--apply" %in% commandArgs(trailingOnly=TRUE)
# Read the original embedded scope byte-for-byte through the standard validator.
transaction_history_context <- identity
fields <- c("account_id","championship_id","competition_id","season","scoring_version","resource")
rows <- supabase_get("complete_history_baselines", list(select=paste(c(fields,"snapshot_hash","observed_at"),collapse=","),
  or="(season.eq.unknown,season.eq.\"\",season.is.null)"))
stopifnot(!is.null(rows))
for (i in seq_len(NROW(rows))) {
  old <- lapply(rows[i,fields,drop=FALSE], as.character)
  data <- read_persisted_history_baseline(old$resource,old)
  stopifnot(is.data.frame(data))
  target <- old
  target$season <- fm_record_season(old$season)
  snapshot <- history_baseline_snapshot(target$resource,data,target)
  stopifnot(is.list(snapshot), identical(snapshot$scope,target))
  wire <- charToRaw(history_baseline_json(snapshot))
  compressed <- history_baseline_compress(wire)
  changes <- list(season=target$season,payload=openssl::base64_encode(compressed),
    json_bytes=length(wire),payload_sha256=history_baseline_hash(compressed),snapshot_hash=snapshot$fingerprint)
  if (apply) {
    filters <- lapply(old,function(x)paste0("eq.",x))
    filters$snapshot_hash <- paste0("eq.",rows$snapshot_hash[i])
    filters$observed_at <- paste0("eq.",rows$observed_at[i])
    stopifnot(supabase_patch("complete_history_baselines",changes,filters))
    restored <- read_persisted_history_baseline(old$resource,target)
    stopifnot(identical(data,restored), is.null(read_persisted_history_baseline(old$resource,old)))
  }
}
cat(if(apply)"Repaired" else "Validated",NROW(rows),"launch-season baselines\n")
