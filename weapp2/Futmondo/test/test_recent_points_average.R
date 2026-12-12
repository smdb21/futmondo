#!/usr/bin/env Rscript
suppressPackageStartupMessages({library(shiny);library(reactable)})
source("data_contracts.R")
source("Modules/Players_Table_Module.R")
players <- data.frame(id=c("p1","p2","p3"),`average.averageLastFive`=c(9,8,7),check.names=FALSE)
history <- data.frame(player_id=c(rep("p1",4),rep("p2",2)),round=c(1,2,3,4,3,4),points=c(2,4,8,10,0,6))
last_two <- add_recent_points_average(players,history,2)
stopifnot(identical(last_two$recent_points_avg,c(9,3,NA_real_)))
last_three <- add_recent_points_average(players,history,3)
stopifnot(isTRUE(all.equal(last_three$recent_points_avg[1],22/3)),is.na(last_three$recent_points_avg[2]),last_three$recent_points_count[2]==2L,is.na(last_three$recent_points_avg[3]))
last_five <- add_recent_points_average(players,history,5)
stopifnot(last_five$recent_points_avg[1]==9,last_five$recent_points_avg[2]==8,last_five$recent_points_avg[3]==7)
revised <- rbind(history,data.frame(player_id="p1",round=4,points=14))
# The last observation wins when a round has a correction.
stopifnot(add_recent_points_average(players,revised,1)$recent_points_avg[1]==14)
empty <- add_recent_points_average(players,data.frame(),4)
stopifnot(all(is.na(empty$recent_points_avg)))
ui_html <- as.character(players_table_UI("table",filter_by_active_clause=FALSE,
  filter_by_is_favorite=FALSE,filter_by_is_from_futmondo=FALSE))
stopifnot(grepl("recent_games_n",ui_html,fixed=TRUE),grepl("Average points: latest rounds",ui_html,fixed=TRUE))
cat("RECENT POINTS AVERAGE: 6 passed / 0 failed\n")

# Finality describes confirmation, not whether a reported score can be averaged.
observed <- data.frame(player_id=rep("p1",3),round=c(8,10,9),
  points=c(7,18,19),score_status=c("unknown","unknown","provisional"))
stopifnot(isTRUE(all.equal(add_recent_points_average(players,observed,3)$recent_points_avg[1],44/3)))
signed<-data.frame(player_id=rep("p1",3),round=c(1,2,3),points=c(-2,0,8))
stopifnot(add_recent_points_average(players,signed,3)$recent_points_avg[1]==2)
sparse<-data.frame(player_id="p1",round=c(3,4,6,7,8,9,10),points=c(1,-2,16,3,7,19,18))
coverage<-add_recent_points_average(players,sparse,8)
stopifnot(is.na(coverage$recent_points_avg[1]),coverage$recent_points_count[1]==7L,
  coverage$recent_points_required[1]==8L)
cat("RECENT OBSERVED SCORES: 3 additional checks passed\n")

# Display stays numeric and sortable; unavailable values are blank, never zero.
average_column <- players_table_recent_average_column(4L)
stopifnot(is.numeric(last_three$recent_points_avg),identical(average_column$sortNALast,TRUE),
  inherits(average_column$cell,"JS_EVAL"),identical(average_column$name,"Avg Last 4"))
# Evaluate the actual browser formatter with fixed signed/missing known answers.
formatter_script<-paste0("const React = {createElement: (tag, props, text) => text}; const cell = ",as.character(average_column$cell),"; const values = [null, 0, -2.125, 3.25]; const expected = ['', '0', '-2.1', '3.3']; if (JSON.stringify(values.map(value => cell({value}))) !== JSON.stringify(expected)) process.exit(1);")
stopifnot(system2("node",c("-e",shQuote(formatter_script)))==0L)
cat("NUMERIC AVERAGE DISPLAY: 1 additional check passed\n")

# N5 used to work through the scalar fallback while N2 ignored source scores.
source_players <- data.frame(id=c("p1","p2","p3","p4","p5"),
  average.fitness=c("2,5,12,12,6","4,3,2,-2,0","1,2,3,NA,8","1,2,3,8,","9"),
  average.averageLastFive=c(7.4,1.4,NA,NA,9))
source_two <- add_recent_points_average(source_players,data.frame(),2)
stopifnot(identical(source_two$recent_points_avg,c(9,-1,NA_real_,NA_real_,NA_real_)),
  identical(source_two$recent_points_count,c(2L,2L,0L,0L,0L)),
  identical(source_two$recent_points_status,c("reported","reported","missing","missing","missing")),
  all(is.na(add_recent_points_average(source_players,data.frame(),6)$recent_points_avg)))
# Only the requested suffix needs scores; unavailable slots never shift position.
stopifnot(add_recent_points_average(data.frame(id="p",average.fitness="NA,2,3,8,4"),data.frame(),2)$recent_points_avg==6,
  is.na(add_recent_points_average(data.frame(id="p",average.fitness="2,3,broken,8,4"),data.frame(),2)$recent_points_avg),
  is.na(add_recent_points_average(data.frame(id="p",average.averageLastFive=7),data.frame(),2)$recent_points_avg))
# Full explicit history takes priority over the unlabelled source sequence.
known <- data.frame(player_id="p1",round=9:10,points=c(20,30))
preferred <- add_recent_points_average(source_players,known,2)
stopifnot(preferred$recent_points_avg[1]==25,preferred$recent_points_status[1]=="complete",
  preferred$recent_points_avg[2]==-1)
cat("SOURCE RECENT WINDOW: 3 additional known-answer checks passed\n")

# The same J23 opens between J14 and J15, then reopens after J22.
windows <- data.frame(number=c(13:14,23,15:22,23),groups=c(1,1,2,rep(1,8),2),
  begin=as.POSIXct("2026-12-01",tz="UTC")+86400*(0:11))
split_players <- data.frame(id=c("early","other"),average.fitness="3,4,5,6,7")
scores <- data.frame(player_id=c(rep("early",4),rep("other",3)),
  round=c(13,14,23,15,13,14,15),points=c(3,-2,8,0,3,-2,4))
attr(scores,"latest_round") <- 23
order_at <- function(index,seen)recent_points_calendar_order(windows,windows$begin[index],seen)
attr(scores,"calendar_order") <- order_at(3,c(13,14,23))
first <- add_recent_points_average(split_players,scores,2)
stopifnot(identical(first$recent_points_avg,c(3,NA_real_)),
  identical(first$recent_points_count,c(2L,1L)),
  first$recent_points_details[1]=="- round 23: 8\n- round 14: -2")
attr(scores,"calendar_order") <- order_at(4,c(13,14,23,15))
next_week <- add_recent_points_average(split_players,scores,2)
stopifnot(identical(next_week$recent_points_avg,c(4,NA_real_)),
  next_week$recent_points_details[1]=="- round 15: 0\n- round 23: 8")
feb <- order_at(12,c(13:23))
stopifnot(identical(as.numeric(tail(feb$number,3)),c(21,22,23)),!anyDuplicated(feb$number))
# A sparse ordinary calendar cannot remove a missing round from the denominator.
attr(scores,"latest_round") <- 15
attr(scores,"calendar_order") <- recent_points_calendar_order(windows[c(1,4),],windows$begin[4],c(13,15))
stopifnot(add_recent_points_average(split_players,scores,2)$recent_points_avg[2]==1)
sparse <- add_recent_points_average(split_players["id"],scores[scores$round!=14,],2)
stopifnot(all(is.na(sparse$recent_points_avg)),identical(sparse$recent_points_count,c(1L,1L)))
cat("SPLIT ROUND WINDOWS: chronological scores, signed values and missing coverage passed\n")

# A blank window uses the source season average, retaining unknown and signed values.
total <- add_recent_points_average(data.frame(id=c("a","b","c","d"), average.average=c("4.5","0","-2",NA)), data.frame(), NA)
stopifnot(identical(total$recent_points_avg,c(4.5,0,-2,NA_real_)),
  all(is.na(add_recent_points_average(data.frame(id="a"),data.frame(),NA)$recent_points_avg)),
  identical(players_table_recent_average_column(NA)$name,"Total average"))
cat("TOTAL AVERAGE: source values, signed values and missing data passed\n")

# A complete saved split schedule puts early and late clubs in different windows.
source("mvp_runtime.R")
catalog <- data.frame(round_id=paste0("r",12:23),round_number=12:23)
slots <- data.frame(number=c(12:14,23,15:22,23),
  begin=as.POSIXct("2026-12-01",tz="UTC")+86400*(0:12))
slots$round_id <- paste0("r",slots$number)
slots$end <- slots$begin
slots$groups <- ifelse(slots$number==23,2L,1L)
slots$index <- c(rep(1L,12),2L)
attr(catalog,"fixture_windows") <- slots
attr(catalog,"fixture_calendar") <- list(matches=list(
  rounds=data.frame(round_id="r23",complete=TRUE),
  rows=data.frame(round_id="r23",kickoff=slots$begin[c(4,13)],
    home_id=c("early","late"),away_id=c("early-away","late-away"))))
calendar <- recent_points_calendar_windows(catalog)
roster <- data.frame(id=c("a","b","c"),teamId=c("early","late-away","late"))
matrix <- expand.grid(player_id=roster$id,round=12:15,stringsAsFactors=FALSE)
matrix$points <- matrix$round-14
matrix <- rbind(matrix,data.frame(player_id="a",round=23,points=8))
matrix <- matrix[!(matrix$player_id=="c" & matrix$round==14),]
attr(matrix,"calendar_order") <- recent_points_calendar_order(calendar,slots$begin[5],matrix$round)
actual <- add_recent_points_average(roster,matrix,3)
stopifnot(identical(actual$recent_points_avg,c(3,0,NA_real_)),
  actual$recent_points_details[2]=="- round 15: 1\n- round 14: 0\n- round 13: -1",
  actual$recent_points_count[3]==2L)
# When the later group plays, the early club keeps its original fixture date.
matrix <- rbind(matrix,expand.grid(player_id=roster$id,round=16:22,stringsAsFactors=FALSE) |>
  transform(points=round-14),data.frame(player_id="b",round=23,points=-2))
attr(matrix,"calendar_order") <- recent_points_calendar_order(calendar,slots$begin[13],matrix$round)
stopifnot(identical(add_recent_points_average(roster,matrix,3)$recent_points_avg[1:2],c(7,13/3)))
cat("SPLIT CLUB AVERAGES: early and late home/away fixtures, reopening and missing scores passed\n")

# Known scores from the December 8 snapshot, with synthetic club IDs.
known <- data.frame(player_id=rep(c("Yuri","Vargas"),each=3),round=rep(13:15,2),
  points=c(4,7,4,5,11,19))
attr(known,"latest_round") <- 23
attr(known,"calendar_order") <- recent_points_calendar_order(calendar,slots$begin[5],c(13:15,23))
replay <- add_recent_points_average(data.frame(id=c("Yuri","Vargas"),teamId="late"),known,3)
stopifnot(identical(round(replay$recent_points_avg,1),c(5,11.7)))

# A normal round opens with the Friday match. Saturday clubs keep the previous
# window until their own kickoff, even when Friday scores are already stored.
weekend <- data.frame(round_id=paste0("r",14:16),round_number=14:16)
friday <- as.POSIXct("2026-12-11 20:00:00",tz="UTC")
saturday <- friday+20*3600
attr(weekend,"fixture_windows") <- data.frame(round_id=weekend$round_id,
  begin=c(friday-14*86400,friday-7*86400,friday),end=c(friday-11*86400,friday-4*86400,saturday),
  index=1L,groups=1L)
attr(weekend,"fixture_calendar") <- list(matches=list(
  rounds=data.frame(round_id="r16",complete=TRUE),
  rows=data.frame(round_id="r16",kickoff=c(friday,saturday),
    home_id=c("elche","celta"),away_id=c("sevilla","espanyol"))))
weekend_calendar <- recent_points_calendar_windows(weekend)
weekend_players <- data.frame(id=c("a","b","c"),teamId=c("elche","espanyol","celta"),
  average.fitness="1,2,3,40,50")
weekend_scores <- data.frame(player_id=c("a","a","a","b","b","c"),
  round=c(14,15,16,14,15,15),points=c(7,8,5,-2,0,3))
attr(weekend_scores,"calendar_order") <- recent_points_calendar_order(weekend_calendar,friday+3600,14:16)
friday_average <- add_recent_points_average(weekend_players,weekend_scores,2)
stopifnot(identical(friday_average$recent_points_avg,c(6.5,-1,NA_real_)),
  identical(friday_average$recent_points_count,c(2L,2L,1L)),
  friday_average$recent_points_details[2]=="- round 15: 0\n- round 14: -2")

weekend_scores <- rbind(weekend_scores,data.frame(player_id="b",round=16,points=4))
attr(weekend_scores,"calendar_order") <- recent_points_calendar_order(weekend_calendar,saturday,14:16)
stopifnot(identical(add_recent_points_average(weekend_players[1:2,],weekend_scores,2)$recent_points_avg,c(6.5,2)))
cat("STAGGERED REGULAR ROUND: current and previous windows follow each club's kickoff\n")
