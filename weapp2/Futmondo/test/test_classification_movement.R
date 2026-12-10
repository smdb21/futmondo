options(futmondo.offline = TRUE)
suppressPackageStartupMessages(source("global.R"))

teams <- letters[1:6]
ranks <- c(2, 3, 1, 5, 4, 6)
previous <- c(40, 30, 20, 10, 0, -10)
latest <- c(0, 0, 20, -1, 20, 0)
trends <- c("flop", "flop", "top", "flop", "top", "equal")
answer <- list(type = "general", ranking = lapply(c(3, 1, 2, 5, 4, 6), function(i) {
  list(id = teams[i], name = LETTERS[i], position = ranks[i], points = previous[i] + latest[i],
    trend = trends[i], cwl = FALSE)
}))
source_rows <- classification_general_ranking_rows(answer)
rows <- source_rows[match(teams, source_rows$team_id), ]
stopifnot(identical(rows$rank, ranks), identical(rows$points, previous + latest),
  identical(rows$trend, trends))
rounds <- data.frame(round_number = 1:3, is_finished = c(TRUE, FALSE, FALSE),
  status = c("closed", "active", "next"))
history <- data.frame(team_id = rep(teams, 2), round = rep(1:2, each = length(teams)),
  points = c(previous, latest))
count <- function(data = history, official = rows, calendar = rounds, first = 1) {
  classification_position_change(official, data, calendar, first)
}
stopifnot(identical(count(history[nrow(history):1, ]), c(-1, -1, 2, -1, 1, 0)),
  all(is.na(count(history[-1L, ]))),
  all(is.na(count(rbind(history, history[1L, ])))),
  all(is.na(count(transform(history, round = round + 1)))),
  all(is.na(count(official = transform(rows, points = points + 1)))),
  is.na(count(official = transform(rows, trend = ifelse(team_id == "c", "equal", trend)))[3]))
overlap <- transform(rounds, first_kickoff = c("2026-12-01T12:00:00Z", "2026-12-04T12:00:00Z", ""),
  latest_fixture_at = as.numeric(fm_time(c("2026-12-04T13:00:00Z", "2026-12-04T14:00:00Z", ""))))
stopifnot(all(is.na(count(calendar = overlap))))
tied <- history
tied$points[c(2, 8)] <- c(40, -10)
stopifnot(identical(count(tied), c(NA_real_, NA_real_, 2, -1, 1, 0)),
  identical(count(transform(history, round = round + 12),
    calendar = transform(rounds, round_number = round_number + 12), first = 13), count()))
split_history <- rbind(history, transform(history[1, ], round = 1.1, points = 12))
split_rounds <- rbind(rounds, transform(rounds[1, ], round_number = 1.1))
stopifnot(identical(count(split_history, calendar = split_rounds), count()),
  all(is.na(count(rbind(history, transform(history[1, ], round = 2.1))))))
first_round <- rounds[1L, ]
stopifnot(all(is.na(count(history[history$round == 1, ], calendar = first_round))))

invalid <- answer
invalid$ranking[[1]]$position <- invalid$ranking[[2]]$position
stopifnot(inherits(try(classification_general_ranking_rows(invalid), silent = TRUE), "try-error"))
invalid <- answer
invalid$ranking[[1]]$trend <- "unrecognized"
stopifnot(is.na(classification_general_ranking_rows(invalid)$trend[1L]))
cat("PASS official positions, signed scores, one and multiple places, equal, inconsistent direction, missing history, ties, overlap and league restart\n")

large <- expand.grid(team_id = paste0("team", 1:30), round = 1:38, stringsAsFactors = FALSE)
large$points <- match(large$team_id, unique(large$team_id))
large_rows <- data.frame(team_id = unique(large$team_id), points = (1:30)*38, rank = 30:1, trend = "equal")
large_rounds <- data.frame(round_number = 1:38, is_finished = TRUE, status = "closed")
stopifnot(all(count(large, large_rows, large_rounds) == 0))
elapsed <- system.time(for (i in 1:100) count(large, large_rows, large_rounds))[["elapsed"]]
cat(sprintf("30 teams × 38 rounds: %.2f ms per local projection over 100 runs\n", elapsed * 10))
