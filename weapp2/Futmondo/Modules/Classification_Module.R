source("round_lineup_runtime.R")
library(reactable)
library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(dplyr)
library(plotly)

classification_UI <- function(id, view_input = NULL) {
  ns <- NS(id)
  tagList(
    fluidRow(box(
      width = 12, title = fm_msg("ui.matchday_results"), status = "primary", solidHeader = TRUE,
      if (!is.null(view_input)) tagList(
        conditionalPanel(paste0("input.", view_input, " === 'rounds'"),
          div(class = "fm-classification-rounds", role = "group",
            `aria-label` = "Select a played round", `data-fm-aria-label` = "stat.select_round",
            uiOutput(ns("round_buttons"), inline = TRUE))),
        conditionalPanel(paste0("input.", view_input, " === 'general'"),
          p(fm_msg("ui.change_slider_to_see_partial_classifications")),
          div(class = "fm-classification-range",
            sliderInput(ns("round_range_slider"), fm_msg("ui.points_between_rounds"), min = 1, max = 38, value = c(1, 38))))) else tabsetPanel(
        id = ns("classification_view"), selected = "rounds",
        tabPanel("Round classifications",
          value = "rounds",
          div(
            class = "fm-classification-rounds", role = "group", `aria-label` = "Select a played round", `data-fm-aria-label` = "stat.select_round",
            uiOutput(ns("round_buttons"), inline = TRUE)
          )
        ),
        tabPanel("General",
          value = "partial",
          p(fm_msg("ui.change_slider_to_see_partial_classifications")),
          div(
            class = "fm-classification-range",
            sliderInput(ns("round_range_slider"), fm_msg("ui.points_between_rounds"), min = 1, max = 38, value = c(1, 38))
          )
        )
      )
    )),
    fluidRow(box(width = 12, title = fm_msg("ui.standings"), uiOutput(ns("classification_status")), reactableOutput(ns("classification_table")))),
    conditionalPanel(
      condition = if (is.null(view_input)) "input.classification_view !== 'partial'" else
        paste0("input.", view_input, " === 'rounds'"), ns = if (is.null(view_input)) ns else NS(NULL),
      fluidRow(box(
        width = 12, title = fm_msg("ui.dream_team_and_configured_rewards"),
        uiOutput(ns("configured_rewards_ui")), uiOutput(ns("dreamteam_box_ui"))
      ))
    )
  )
}

# Normalize observed per-team round records. Missing points stay NA; opaque
# round IDs are resolved using the championship round catalog, never guessed.
classification_round_rows <- function(answer, team_id, team_name, rounds = data.frame(), include_id = FALSE) {
  empty <- data.frame(team_id = character(), team_name = character(), round = numeric(), points = numeric())
  if (include_id) empty$round_id <- character()
  if (is.null(answer) || !length(answer) || isTRUE(answer$error)) {
    return(empty)
  }
  records <- if (!is.null(answer$rounds)) {
    answer$rounds
  } else {
    answer
  }
  if (is.data.frame(records)) {
    records <- split(records, seq_len(nrow(records)))
  }
  if (!is.list(records)) {
    return(empty)
  }
  pick <- function(x, keys) {
    for (key in keys) {
      if (!is.null(x[[key]]) && length(x[[key]]) == 1L && !is.list(x[[key]])) {
        return(x[[key]])
      }
    }
    NA
  }
  result <- bind_rows(lapply(records, function(record) {
    if (!is.list(record)) {
      return(NULL)
    }
    if (classification_ranking_not_started(list(metadata = record))) return(NULL)
    raw_round <- pick(record, c("round_number", "roundNumber", "number", "round", "id", "_id"))
    n <- suppressWarnings(as.numeric(raw_round))
    if (!is.finite(n) && nrow(rounds) && all(c("round_id", "round_number") %in% names(rounds))) {
      n <- rounds$round_number[match(as.character(raw_round), as.character(rounds$round_id))]
    }
    if (length(n) != 1L || !is.finite(n)) {
      return(NULL)
    }
    points <- suppressWarnings(as.numeric(pick(record, c("points", "score"))))
    row <- data.frame(team_id = as.character(team_id), team_name = as.character(team_name), round = n, points = points)
    if (include_id) {
      catalog_id <- mvp_text(rounds$round_id[match(n, rounds$round_number)])
      id <- mvp_text(record$id %||% record$`_id`, catalog_id)
      if (!nzchar(id) || (nzchar(catalog_id) && id != catalog_id)) return(NULL)
      row$round_id <- id
    }
    row
  }))
  if (!nrow(result)) {
    return(empty)
  }
  result[!duplicated(paste(result$team_id, result$round), fromLast = TRUE), , drop = FALSE]
}

# A pending bound read is a Shiny validation condition. Capture it as data so
# one optional source cannot cancel every output or the round-filter observer.
classification_read_state <- function(read) {
  tryCatch(list(data = read(), loading = FALSE, error = NULL), error = function(error) {
    pending <- inherits(error, "shiny.silent.error") &&
      (!nzchar(conditionMessage(error)) || grepl("Loading|Refreshing", conditionMessage(error)))
    list(data = NULL, loading = pending, error = if (pending) {
      NULL
    } else {
      error
    })
  })
}
classification_empty_rows <- function() data.frame(team_id = character(), team_name = character(), round = numeric(), points = numeric())
classification_empty_teams <- function() data.frame(teamid = character(), teamname = character())

# Scheduled catalog rows are identities, not evidence of published scores.
classification_available_rounds <- function(catalog, history, whole_rounds=TRUE) {
  rounds <- catalog$rounds
  published <- c(history$round, rounds$round_number[rounds$is_finished %in% TRUE],
    rounds$round_number[classification_playing_rounds(rounds)],
    rounds$round_number[rounds$partially_played %in% TRUE])
  published <- published[is.finite(published) & published >= 1]
  if(whole_rounds)published <- published[published==floor(published)]
  sort(unique(published))
}

classification_playing_rounds <- function(rounds) {
  tolower(rounds$status) %in% c("active", "playing", "in_progress", "running")
}

classification_unsettled_numbers <- function(rounds) {
  unique(c(rounds$round_number[classification_playing_rounds(rounds)],
    rounds$round_number[rounds$partially_played %in% TRUE]))
}

classification_round_order <- function(numbers, rounds, by_latest_fixture=TRUE) {
  numbers <- sort(numbers, decreasing = TRUE)
  index <- match(numbers, rounds$round_number)
  starts <- rep(NA_real_, length(numbers))
  if ("begin_process" %in% names(rounds)) starts <- as.numeric(fm_time(rounds$begin_process[index]))
  if ("first_kickoff" %in% names(rounds)) {
    first <- as.numeric(fm_time(rounds$first_kickoff[index]))
    starts[is.finite(first)] <- first[is.finite(first)]
  }
  if (by_latest_fixture && "latest_fixture_at" %in% names(rounds)) {
    latest <- rounds$latest_fixture_at[index]
    starts[is.finite(latest)] <- latest[is.finite(latest)]
  }
  subround <- is.na(starts) & numbers!=floor(numbers)
  starts[subround] <- starts[match(floor(numbers[subround]),numbers)]
  # An early round may remain running for weeks while ordinary rounds finish.
  playing <- numbers %in% rounds$round_number[classification_playing_rounds(rounds)]
  starts[is.na(starts) & playing] <- Inf
  numbers[order(starts, numbers, decreasing = TRUE, na.last = TRUE)]
}

# Reconstruct the pre-round totals only if published history covers every
# current participant and reconciles to the same official overall snapshot.
classification_position_change <- function(standings, history, rounds, first_round = 1) {
  unknown <- rep(NA_real_, nrow(standings))
  observed <- classification_available_rounds(list(rounds = rounds), history, whole_rounds = FALSE)
  published <- observed[observed == floor(observed)]
  if (length(published) < 2L || published[1L] != first_round || any(diff(published) != 1) ||
      anyDuplicated(rounds$round_number)) return(unknown)
  latest <- tail(published, 1L)
  previous <- head(published, -1L)
  subrounds <- observed[observed != floor(observed)]
  if (!all(previous %in% rounds$round_number[rounds$is_finished %in% TRUE]) ||
      any(!floor(subrounds) %in% previous) ||
      any(subrounds %in% classification_unsettled_numbers(rounds)) ||
      classification_round_order(observed, rounds)[1L] != latest) return(unknown)
  if (all(c("first_kickoff", "latest_fixture_at") %in% names(rounds))) {
    starts <- as.numeric(fm_time(rounds$first_kickoff[match(latest, rounds$round_number)]))
    previous_fixtures <- rounds$latest_fixture_at[match(previous, rounds$round_number)]
    if (any(previous_fixtures >= starts, na.rm = TRUE)) return(unknown)
  }

  team <- match(history$team_id, standings$team_id)
  round <- match(history$round, published)
  rows <- !is.na(team) & !is.na(round)
  index <- cbind(team[rows], round[rows])
  if (nrow(index) != nrow(standings) * length(published) ||
      anyDuplicated(as.data.frame(index)) || any(!is.finite(history$points[rows]))) return(unknown)
  scores <- matrix(NA_real_, nrow(standings), length(published))
  scores[index] <- history$points[rows]
  if (any(abs(rowSums(scores) - standings$points) > 1e-8)) return(unknown)

  previous_points <- rowSums(scores[, -length(published), drop = FALSE])
  change <- rank(-previous_points, ties.method = "min") - standings$rank
  tied <- duplicated(previous_points) | duplicated(previous_points, fromLast = TRUE)
  expected <- c(flop = -1, equal = 0, top = 1)[standings$trend]
  change[tied | is.na(expected) | sign(change) != expected] <- NA_real_
  change
}

classification_rank_cell <- function(rank, trend, change) {
  if (is.na(trend)) return(rank)
  key <- switch(trend, top = "standings.movement_up", flop = "standings.movement_down",
    equal = "standings.movement_equal")
  glyph <- switch(trend, top = "↑", flop = "↓", equal = "–")
  has_count <- trend != "equal" && is.finite(change)
  args <- if (has_count) list(count = abs(change)) else list()
  if (has_count) key <- paste0(key, "_count")
  tags$span(class = "fm-standings-rank", rank,
    tags$span(class = paste0("fm-standings-movement fm-standings-movement-", trend),
      title = fm_message_text(key, args), `data-fm-title` = key,
      `data-fm-args` = if (has_count) as.character(jsonlite::toJSON(args, auto_unbox = TRUE)),
      tags$span(`aria-hidden` = "true", paste0(glyph, if (has_count) abs(change))),
      tags$span(class = "sr-only", do.call(fm_msg, c(list(key), args)))))
}

classification_merge_ranking <- function(history, ranking, teams) {
  if (is.null(ranking) || !is.data.frame(ranking$rows) || !nrow(ranking$rows)) {
    return(history)
  }
  observed <- ranking$rows
  # Keep absent source scores unknown even when the directory has cumulative
  # points. Replacing by team/round also prevents counting live points twice.
  directory <- data.frame(team_id = as.character(teams$teamid), team_name = as.character(teams$teamname))
  names <- directory$team_name[match(observed$team_id, directory$team_id)]
  observed$team_name[!is.na(names)] <- names[!is.na(names)]
  absent <- !directory$team_id %in% observed$team_id
  if (any(absent)) {
    observed <- bind_rows(observed, data.frame(
      team_id = directory$team_id[absent],
      team_name = directory$team_name[absent], round_id = ranking$round_id, round = ranking$round_number,
      points = NA_real_, score_status = "unavailable"
    ))
  }
  keys <- paste(observed$team_id, observed$round)
  bind_rows(history[!paste(history$team_id, history$round) %in% keys, , drop = FALSE], observed)
}

classification_window_table <- function(rows, window = NULL, single = "all", expected_rounds = NULL) {
  if (is.null(rows) || !nrow(rows)) {
    return(data.frame())
  }
  teams <- unique(rows[, c("team_id", "team_name"), drop = FALSE])
  expected <- expected_rounds %||% unique(rows$round)
  if (!is.null(single) && length(single) == 1L && single != "all") {
    rows <- rows[rows$round == suppressWarnings(as.numeric(single)), , drop = FALSE]
    expected <- suppressWarnings(as.numeric(single))
  } else {
    if (length(window) == 2L && all(is.finite(window))) {
      rows <- rows[rows$round >= window[1] & rows$round <= window[2], , drop = FALSE]
      expected <- expected[expected >= window[1] & expected <= window[2]]
    }
  }
  if (!length(expected)) {
    return(data.frame())
  }
  # Compare the same published rounds for every team. An absent record is
  # missing evidence, not a zero-point round or permission to sum fewer rounds.
  expected <- length(unique(expected))
  totals <- rows %>%
    group_by(team_id, team_name) %>%
    summarise(
      points = if (all(is.finite(points)) && n_distinct(round) == expected) {
        sum(points)
      } else {
        NA_real_
      },
      rounds = n_distinct(round), .groups = "drop"
    )
  teams %>%
    left_join(totals, by = c("team_id", "team_name")) %>%
    mutate(
      rounds = ifelse(is.na(rounds), 0L, rounds),
      rank = rank(-points, ties.method = "min", na.last = "keep")
    ) %>%
    arrange(rank, team_name)
}

# Remaining players apply only to one unfinished round, never to a range.
classification_remaining_table <- function(standings, history, single, rounds) {
  if (length(single) != 1L || single == "all") {
    return(standings)
  }
  selected <- history[history$round == as.numeric(single), , drop = FALSE]
  statuses <- selected$score_status
  catalog <- rounds[rounds$round_number %in% as.numeric(single), , drop = FALSE]
  finished <- !any(catalog$partially_played %in% TRUE) && (any(statuses %in% "final") || any(catalog$is_finished %in% TRUE))
  unfinished <- any(statuses %in% "provisional") || any(catalog$is_finished %in% FALSE) ||
    any(tolower(catalog$status) %in% c("active", "playing", "in_progress", "running"))
  if (finished || !unfinished) {
    return(standings)
  }
  standings$players_left <- if ("players_left" %in% names(selected)) {
    selected$players_left[match(standings$team_id, selected$team_id)]
  } else {
    rep(NA_real_, nrow(standings))
  }
  standings
}

# Keep points numeric for sorting; add the remaining count only when rendering.
classification_points_cell <- function(points, left = NULL) {
  if (!is.finite(points)) {
    return("-")
  }
  label <- as.character(points)
  if (is.null(left)) {
    return(label)
  }
  if (is.finite(left)) {
    return(paste0(label, " (", left, ")"))
  }
  tags$span(
    title = "Players left unavailable: the round ranking source has not supplied a valid count.",
    `aria-label` = paste(label, "points; players left unavailable"), paste0(label, " (?)")
  )
}

#' Project completed-round bonuses and credited point installments from the shared ledger
#'
#' Sum coverage-aware ledger amounts without I/O or a second cash calculation.
#' Explicitly ongoing rounds are pending and do not erase completed-round totals.
#' Missing completed-round evidence stays unknown, including missing ownership.
#' @param standings Data frame with team_id, retaining its existing columns.
#' @param history Observed team-round scores, optionally including score_status.
#' @param finances Shared finance result containing cash_ledgers with numeric
#'   round_bonus_totals attributes; amounts are in euros.
#' @param window Inclusive round-number endpoints, or NULL for all rounds.
#' @param single One round number or "all" (the default) for the selected window.
#' @param expected_rounds Published round numbers required for complete coverage.
#'   Defaults to the observed history's rounds.
#' @param rounds Optional catalog with round_number and status.
#'   Explicit playing status identifies pending rounds even if ranking reads fail.
#' @return Standings with four numeric bonus columns and bonus_pending_rounds
#'   and bonus_completed_rounds attributes. bonus_credited_rounds identifies
#'   pending rounds with point installments credited to a displayed team.
#' @keywords internal
classification_bonus_table <- function(standings, history, finances, window = NULL,
                                       single = "all", expected_rounds = NULL,
                                       rounds = data.frame()) {
  kinds <- c(points_bonus = "points", mvp_bonus = "mvp", best_xi_bonus = "dreamteam", position_bonus = "ranking")
  selected <- sort(unique(expected_rounds %||% history$round))
  if (length(single) == 1L && single != "all") {
    selected <- selected[selected == as.numeric(single)]
  } else {
    if (length(window) == 2L && all(is.finite(window))) {
      selected <- selected[selected >= window[1] & selected <= window[2]]
    }
  }
  pending <- finances$pending_bonus_rounds %||% numeric()
  if ("score_status" %in% names(history)) {
    pending <- c(pending, history$round[history$score_status %in% "provisional"])
  }
  if (all(c("round_number", "status") %in% names(rounds))) {
    playing <- tolower(rounds$status) %in% c("active", "playing", "in_progress", "running")
    # Calendar status is overlaid from current match metadata; an older
    # compact catalog's is_finished flag must not override explicit playing.
    pending <- c(pending, rounds$round_number[playing], rounds$round_number[rounds$partially_played %in% TRUE])
  }
  pending <- selected[selected %in% pending]
  selected <- setdiff(selected, pending)
  ledgers <- finances$cash_ledgers[as.character(standings$team_id)]
  totals_by_team <- lapply(ledgers, attr, which = "round_bonus_totals")
  credited_by_team <- lapply(totals_by_team, function(rows) {
    rows$round_number[rows$round_number %in% pending & rows$bonus_type %in% "points" &
      rows$points_credited %in% TRUE]
  })
  for (column in names(kinds)) {
    standings[[column]] <- vapply(as.character(standings$team_id), function(id) {
      totals <- totals_by_team[[id]]
      covered <- selected
      if (kinds[[column]] == "points") covered <- union(covered, credited_by_team[[id]])
      if (!length(covered) || !is.data.frame(totals) || !nrow(totals)) {
        return(NA_real_)
      }
      rows <- totals[totals$bonus_type %in% kinds[[column]] & totals$round_number %in% covered, , drop = FALSE]
      if (nrow(rows) != length(covered) || !setequal(rows$round_number, covered) || any(!is.finite(rows$amount))) {
        return(NA_real_)
      }
      sum(rows$amount)
    }, numeric(1))
  }
  attr(standings, "bonus_credited_rounds") <- sort(unique(unlist(credited_by_team, use.names = FALSE)))
  attr(standings, "bonus_pending_rounds") <- pending
  attr(standings, "bonus_completed_rounds") <- selected
  standings
}

#' Explain missing completed-round coverage using the same saved ledger
#' @param finances Shared finance result with per-team cash ledgers.
#' @param rounds Completed round numbers in the displayed selection.
#' @param team_ids Displayed team identities.
#' @return Named list of missing round numbers per bonus component.
#' @keywords internal
classification_bonus_gaps <- function(finances, rounds, team_ids) {
  kinds <- c("points", "mvp", "dreamteam", "ranking")
  result <- setNames(rep(list(numeric()), length(kinds)), kinds)
  for (id in intersect(as.character(team_ids), names(finances$cash_ledgers))) {
    totals <- attr(finances$cash_ledgers[[id]], "round_bonus_totals")
    # A ledger without round metadata cannot identify component-specific gaps.
    # Keep that absence separate from the observed participants' coverage.
    if (!is.data.frame(totals) || !nrow(totals)) next
    for (kind in kinds) {
      rows <- totals[totals$bonus_type %in% kind, , drop = FALSE]
      known <- rows$round_number[is.finite(rows$amount) &
        !duplicated(rows$round_number) & !duplicated(rows$round_number, fromLast = TRUE)]
      result[[kind]] <- sort(unique(c(result[[kind]], setdiff(rounds, known))))
    }
  }
  result
}

classification_dreamteam_rows <- function(answer) {
  if (is.null(answer) || isTRUE(answer$error) || !length(answer[["players"]])) {
    return(data.frame())
  }
  mvp <- answer[["mvp"]]
  if (is.list(mvp)) {
    mvp <- mvp[["id"]] %||% mvp[["_id"]]
  }
  mvp <- mvp_text(mvp)
  rows <- bind_rows(lapply(mvp_records(answer[["players"]]), function(player) {
    if (!is.list(player)) {
      return(NULL)
    }
    id <- mvp_text(player[["id"]] %||% player[["_id"]])
    data.frame(
      player_id = id, player = mvp_text(player[["name"]], "Unavailable"),
      match_id = if (is.list(player[["detailedPoints"]])) mvp_text(player[["detailedPoints"]][["m"]]) else "",
      role = mvp_text(player[["role"]]), team = mvp_text(player[["team"]]), logo = mvp_text(player[["logo"]]),
      points = fm_number(mvp_text(player[["points"]])), mvp = nzchar(mvp) && identical(id, mvp),
      stringsAsFactors = FALSE
    )
  }))
  if (!nrow(rows)) {
    return(rows)
  }
  rows[order(-rows$points, na.last = TRUE), , drop = FALSE]
}

classification_dreamteam_table <- function(players) {
  positions <- analytics_player_positions(players)
  position_classes <- c(GK = "badge-gk", DEF = "badge-df", MID = "badge-md", FWD = "badge-fw")
  tags$table(class = "round-best-xi-table fm-classification-dreamteam", `aria-label` = "Published dream team", `data-fm-aria-label` = "stat.published_team",
    tags$thead(tags$tr(
      tags$th(scope = "col", fm_msg("ui.pos")),
      tags$th(scope = "col", fm_msg("ui.player")),
      tags$th(scope = "col", fm_msg("ui.points"), `aria-sort` = "descending")
    )),
    tags$tbody(lapply(seq_len(nrow(players)), function(i) {
      position <- positions[[i]]
      crest <- lineup_fixture_crest_url(players$logo[i])
      tags$tr(class = if (players$mvp[i]) "round-best-xi-mvp",
        tags$td(if (length(position)) {
          tags$span(class = unname(position_classes[position]), position)
        } else if (nzchar(players$role[i])) {
          players$role[i]
        } else {
          tags$span(title = "Position unavailable", `aria-label` = "Position unavailable", `data-fm-aria-label` = "stat.position_missing", "—")
        }),
        tags$td(
          tags$span(class = "fm-team-label",
            if (nzchar(crest)) tags$img(class = "fm-team-crest", src = crest, width = 22, height = 22,
              alt = players$team[i], title = if (nzchar(players$team[i])) players$team[i],
              loading = "lazy", decoding = "async"),
            award_player_button(players$player_id[i], players$player[i])
          ),
          if (players$mvp[i]) tagList(" ", tags$span(class = "round-mvp-badge", fm_msg("ui.mvp")))
        ),
        tags$td(if (is.finite(players$points[i])) format(players$points[i], trim = TRUE) else "Unavailable")
      )
    }))
  )
}

# Read only the compact persisted ledger projection in the deployed app. The
# existing worker status tick permits at most one DB reread per minute while
# this page is active; slider changes never perform I/O.
classification_saved_bonus_source <- function(session, login, championship, user_team, active, refresh = NULL) {
  context <- reactive({
    league_context_revision()
    auth <- login()
    if (!valid_login(auth)) return(NULL)
    ctx <- resource_context(auth, championship(), user_team(), session_id = session$token)
    ctx <- fm_worker_resolve_context('fm_worker_finances',
      list(championship_id = ctx$championship_id, user_team_id = ctx$user_team_id), ctx)
    if (!fm_context_known(ctx$competition_id) || !fm_context_known(ctx$season)) return(NULL)
    ctx
  })
  saved <- shared_resource(session, 'classification_saved_bonuses', context,
    active = active,
    refresh = function() {
      ctx <- context()
      if (!is.null(ctx)) fm_worker_account_state(ctx$account_id)$status_revision()
      list(manual = if (is.function(refresh)) refresh() else 0L,
        minute = floor(as.numeric(Sys.time()) / 60))
    },
    fetch = function(ctx) {
      args <- ctx[c('account_id', 'championship_id', 'season', 'user_team_id', 'competition_id', 'scoring_version')]
      async_adapter_fetch('read_rival_bonus_snapshot', args, ctx,
        is_current = function() isolate(isTRUE(active()) && identical(context(), ctx)))
    })
  reactive({
    state <- saved()
    result <- state$data %||% list(cash_ledgers = list(), loading = identical(state$status, 'loading'))
    if (is.null(context())) result$reason <- 'Resolving league context before reading saved bonuses.'
    if (!is.null(state$error)) result$finance_error <- resource_failure_message(state$error)
    result
  })
}

classification_Server <- function(id, is_module_active, login_token, championship_id, user_team_id,
                                  user_teams_RV, refresh_trigger = NULL, league_settings_source = NULL, round_calendar = NULL, view = NULL) {
  moduleServer(id, function(input, output, session) {
    bind_factual_reads(c("get_classification_round_catalog", "get_classification_round_ranking", "get_user_team_rounds", "get_user_team_info", "get_round_dreamteam", "get_round_lineup_snapshot"), session, login_token, championship_id, user_team_id, is_active = is_module_active, refresh_trigger = refresh_trigger)

    mvp_snapshot <- shared_mvp_source(session, login_token, championship_id, is_module_active, refresh_trigger)
    finances_RV <- if (fm_worker_configured()) {
      classification_saved_bonus_source(session, login_token, championship_id,
        user_team_id, is_module_active, refresh_trigger)
    } else {
      shared_rival_finance_source(
        session, login_token, championship_id,
        user_team_id, user_teams_RV, is_module_active, mvp_snapshot, refresh_trigger
      )
    }

    catalog_state_RV <- reactive({
      req(is_module_active() == TRUE, login_token(), championship_id())
      if (!is.null(refresh_trigger)) {
        refresh_trigger()
      }
      result <- classification_read_state(function() get_classification_round_catalog(login_token(), championship_id()))
      catalog <- result$data
      if (!is.null(catalog) && (!is.data.frame(catalog$rounds) || !nrow(catalog$rounds))) {
        result$error <- resource_failure(simpleError(mvp_text(catalog$reason, "Round catalog unavailable")),
          resource = "get_classification_round_catalog", category = if (identical(catalog$status, "connection")) {
            "network"
          } else {
            "schema"
          }
        )
      }
      result
    })
    catalog_RV <- reactive(catalog_state_RV()$data %||% empty_round_catalog())
    rounds_RV <- reactive(catalog_RV()$rounds)
    teams_state_RV <- reactive({
      req(is_module_active() == TRUE, login_token(), championship_id())
      classification_read_state(user_teams_RV)
    })
    teams_RV <- reactive({
      teams <- teams_state_RV()$data
      if (is.data.frame(teams) && all(c("teamid", "teamname") %in% names(teams))) {
        teams
      } else {
        classification_empty_teams()
      }
    })
    team_histories_RV <- reactive({
      req(is_module_active() == TRUE, login_token(), championship_id())
      if (!is.null(refresh_trigger)) {
        refresh_trigger()
      }
      rounds <- rounds_RV()
      teams <- teams_RV()
      reads <- lapply(seq_len(nrow(teams)), function(i) {
        result <- classification_read_state(function() get_user_team_rounds(login_token(), championship_id(), as.character(teams$teamid[i])))
        result$data <- classification_round_rows(result$data, teams$teamid[i], teams$teamname[i], rounds)
        result
      })
      list(
        data = bind_rows(c(list(classification_empty_rows()), lapply(reads, `[[`, "data"))),
        loading = isTRUE(teams_state_RV()$loading) || any(vapply(reads, function(x) isTRUE(x$loading), logical(1))),
        errors = Filter(Negate(is.null), c(list(teams_state_RV()$error), lapply(reads, `[[`, "error")))
      )
    })
    historical_state_RV <- reactive({
      rounds <- rounds_RV()
      if (!partial_view_RV()) {
        rankings <- active_ranking_RV()$results
        published <- unlist(lapply(rankings, `[[`, "round_number"), use.names = FALSE)
        live <- c(published, classification_unsettled_numbers(rounds))
        choices <- classification_available_rounds(catalog_RV(), data.frame(round = as.numeric(published)))
        picked <- picked_round_RV()
        selection <- if (length(picked) && picked %in% choices) picked else classification_round_order(choices, rounds)[1L]
        if (isTRUE(catalog_state_RV()$loading) || selection %in% live)
          return(list(data = classification_empty_rows(), loading = FALSE, errors = list()))
      }
      team_histories_RV()
    })
    historical_rows_RV <- reactive(historical_state_RV()$data)
    finances_state_RV <- reactive(classification_read_state(finances_RV))
    finance_data_RV <- reactive(finances_state_RV()$data %||% list(loading = isTRUE(finances_state_RV()$loading)))
    active_ranking_RV <- reactive({
      catalog <- catalog_RV()
      rounds <- catalog$rounds
      playing <- which(classification_playing_rounds(rounds))
      partial <- which(rounds$partially_played %in% TRUE)
      candidates <- playing
      if (!length(playing)) {
        # Older catalogs can mark the live round "next" while the lineup points
        # one round ahead. A numbered gap is never evidence to probe its rounds.
        number <- fm_number(catalog$current_round_number)
        marker <- which(rounds$round_number %in% number)
        previous <- which(rounds$round_number %in% (number - 1))
        status <- tolower(rounds$status[previous])
        if (length(previous) != 1L || any(status %in% c("future", "scheduled", "upcoming"))) previous <- integer()
        candidates <- c(marker, previous)
      }
      results <- list()
      failure <- NULL
      loading <- FALSE
      for (i in unique(c(candidates, partial))) {
        row <- rounds[i, , drop = FALSE]
        if (!is.finite(row$round_number) || !nzchar(mvp_text(row$round_id))) next
        # Once the marker returns standings the speculative predecessor is unnecessary.
        if (!length(playing) && length(results) && !i %in% partial) next
        state <- classification_read_state(function() get_classification_round_ranking(
          login_token(), championship_id(), user_team_id(), row$round_id, row$round_number
        ))
        loading <- loading || state$loading
        failure <- failure %||% state$error
        value <- state$data
        if (is.data.frame(value$rows) && nrow(value$rows)) results[[length(results) + 1L]] <- value
      }
      list(results = results, error = failure, loading = loading,
        stale = any(vapply(results, function(x) identical(attr(x, "fetch_status"), "stale"), logical(1))))
    })
    round_rows_RV <- reactive({
      history <- historical_rows_RV()
      history <- history[!history$round %in% classification_unsettled_numbers(rounds_RV()), , drop = FALSE]
      for (ranking in active_ranking_RV()$results) {
        history <- classification_merge_ranking(history, ranking, teams_RV())
      }
      history
    })
    round_numbers_RV <- reactive(classification_available_rounds(catalog_RV(), round_rows_RV()))
    ordered_rounds_RV <- reactive(classification_round_order(round_numbers_RV(), rounds_RV()))
    partial_view_RV <- reactive(identical(if (is.function(view)) view() else input$classification_view, "partial"))
    picked_round_RV <- reactiveVal(NULL)
    selected_round_RV <- reactive({
      numbers <- round_numbers_RV()
      if (!length(numbers)) {
        return(NULL)
      }
      picked <- picked_round_RV()
      if (length(picked) == 1L && picked %in% numbers) {
        picked
      } else {
        ordered_rounds_RV()[1L]
      }
    })
    single_round_RV <- reactive({
      selected <- selected_round_RV()
      if (partial_view_RV() || !length(selected)) {
        "all"
      } else {
        as.character(selected)
      }
    })
    round_window_RV <- reactive({
      if (partial_view_RV()) {
        input$round_range_slider
      } else {
        rep(selected_round_RV(), 2L)
      }
    })
    round_buttons_context_RV <- reactive({
      auth <- login_token()
      paste(if (valid_login(auth)) {
        auth[["userid"]]
      } else {
        ""
      }, championship_id(), sep = ":")
    })
    observeEvent(round_buttons_context_RV(), picked_round_RV(NULL), ignoreInit = TRUE)
    previous_domain <- NULL
    observeEvent(round_numbers_RV(), {
      numbers <- round_numbers_RV()
      if (!length(numbers)) {
        return()
      }
      window <- isolate(input$round_range_slider)
      # A full-range selection follows new rounds; a custom partial range stays put.
      if (is.null(previous_domain) || length(window) != 2L || identical(as.numeric(window), as.numeric(range(previous_domain)))) {
        window <- range(numbers)
      } else {
        window <- pmax(min(numbers), pmin(max(numbers), window))
      }
      previous_domain <<- numbers
      updateSliderInput(session, "round_range_slider", min = min(numbers), max = max(c(numbers, min(numbers) + 1)), value = window)
    })
    observeEvent(input$round_button, {
      click <- input$round_button
      if (!is.list(click) || !identical(mvp_text(click$context), round_buttons_context_RV())) {
        return()
      }
      number <- fm_number(click$number)
      numbers <- round_numbers_RV()
      if (!is.finite(number) || !number %in% numbers) {
        return()
      }
      # Selecting the newest round follows the next published/playing round.
      picked_round_RV(if (number == ordered_rounds_RV()[1L]) {
        NULL
      } else {
        number
      })
    })
    output$round_buttons <- renderUI({
      numbers <- ordered_rounds_RV()
      if (!length(numbers)) {
        return(fm_info(fm_msg("ui.loading_played_rounds"),pending=TRUE))
      }
      tagList(lapply(numbers, function(number) {
        selected <- identical(as.numeric(number), as.numeric(selected_round_RV()))
        tags$button(
          type = "button", class = paste("btn fm-round-button", if (selected) {
            "active"
          }),
          `data-round` = number, `aria-pressed` = if (selected) {
            "true"
          } else {
            "false"
          },
          onclick = paste0(
            "Shiny.setInputValue(", jsonlite::toJSON(session$ns("round_button"), auto_unbox = TRUE),
            ",{number:", number, ",context:", jsonlite::toJSON(round_buttons_context_RV(), auto_unbox = TRUE),
            ",nonce:Date.now()},{priority:'event'});"
          ), paste("Round", number)
        )
      }))
    })
    filtered_rows_RV <- reactive({
      single <- single_round_RV()
      if (single != "all") {
        for (ranking in active_ranking_RV()$results) {
          if (identical(as.numeric(single), as.numeric(ranking$round_number))) {
            observed <- ranking$rows
            return(data.frame(team_id = observed$team_id, team_name = observed$team_name,
              points = observed$points, rounds = 1L,
              rank = ifelse(is.finite(observed$points), observed$position %||% NA_real_, NA_real_)))
          }
        }
      }
      classification_window_table(round_rows_RV(), round_window_RV(), single_round_RV(), round_numbers_RV())
    })
    general_selection_RV <- reactive({
      numbers <- round_numbers_RV()
      window <- round_window_RV()
      (is.null(single_round_RV()) || single_round_RV() == "all") &&
        partial_view_RV() && (!length(numbers) || length(window) != 2L ||
        (window[1] <= min(numbers) && window[2] >= max(numbers)))
    })
    bind_factual_reads("get_classification_general_ranking", session, login_token, championship_id,
      user_team_id, is_active = function() isTRUE(is_module_active()) && general_selection_RV(),
      refresh_trigger = refresh_trigger)
    general_ranking_state_RV <- reactive({
      req(general_selection_RV(), user_team_id())
      classification_read_state(function() get_classification_general_ranking(
        login_token(), championship_id(), user_team_id()))
    })
    general_rows_RV <- reactive({
      rows <- general_ranking_state_RV()$data
      if (is.data.frame(rows) && nrow(rows)) {
        period <- league_play_period(championship_id())
        history <- round_rows_RV()
        rounds <- rounds_RV()
        rows$position_change <- classification_position_change(rows, history, rounds,
          first_round = period$first_round %||% 1)
        if (any(is.finite(rows$position_change) & rows$position_change != 0)) {
          previous <- max(classification_available_rounds(catalog_RV(), history)) - 1
          round_id <- mvp_text(rounds$round_id[match(previous, rounds$round_number)])
          baseline <- if (nzchar(round_id)) classification_read_state(function() {
            get_classification_round_ranking(login_token(), championship_id(), user_team_id(), round_id, previous)
          })$data
          prior <- history[history$round == previous, , drop = FALSE]
          recorded <- baseline$rows
          if (!is.data.frame(recorded) || !setequal(rows$team_id, recorded$team_id) ||
              !isTRUE(all(recorded$points == prior$points[match(recorded$team_id, prior$team_id)]))) {
            rows$position_change[] <- NA_real_
          }
        }
        return(rows)
      }
      teams <- teams_RV()
      if (!nrow(teams) || !"points" %in% names(teams)) return(data.frame())
      points <- suppressWarnings(as.numeric(teams$points))
      data.frame(team_id = as.character(teams$teamid), team_name = teams$teamname,
        points = points, rank = rank(-points, ties.method = "min", na.last = "keep"))
    })
    standings_RV <- reactive({
      req(is_module_active() == TRUE)
      rows <- if (general_selection_RV()) general_rows_RV() else filtered_rows_RV()
      if (!nrow(rows)) return(rows)
      rows <- classification_bonus_table(rows, round_rows_RV(), finance_data_RV(), round_window_RV(), single_round_RV(), round_numbers_RV(), rounds_RV())
      classification_remaining_table(rows, round_rows_RV(), single_round_RV(), rounds_RV())
    })
    empty_standings_message_RV <- reactive({
      teams <- teams_state_RV()
      if (general_selection_RV() && (!nrow(teams_RV()) || !"points" %in% names(teams_RV()))) {
        return(
          if (isTRUE(teams$loading)) {
            fm_msg("standings.loading_cumulative")
          } else {
            resource_failure_message(teams$error)
          }
        )
      }
      catalog <- catalog_state_RV()
      ranking <- active_ranking_RV()
      history <- historical_state_RV()
      failures <- Filter(Negate(is.null), c(list(catalog$error, ranking$error), history$errors))
      if (length(failures)) {
        return(resource_failure_message(failures[[1]]))
      }
      if (isTRUE(catalog$loading) || isTRUE(ranking$loading) || isTRUE(history$loading)) {
        return(fm_msg("standings.loading_rounds"))
      }
      if (single_round_RV() != "all" && as.numeric(single_round_RV()) %in% classification_unsettled_numbers(rounds_RV()))
        return(resource_failure_message(NULL))
      fm_msg("standings.no_results")
    })
    output$classification_status <- renderUI({
      req(is_module_active() == TRUE, login_token(), championship_id())
      catalog <- catalog_state_RV()
      ranking <- active_ranking_RV()
      teams <- teams_state_RV()
      history <- historical_state_RV()
      failures <- Filter(Negate(is.null), c(list(catalog$error, ranking$error, finances_state_RV()$error), history$errors))
      general <- if (general_selection_RV()) general_ranking_state_RV()
      rows <- standings_RV()
      if (!nrow(rows)) {
        return(fm_info(empty_standings_message_RV(), error = length(failures) > 0L || !is.null(general$error)))
      }
      stale <- isTRUE(ranking$stale)
      finances <- finance_data_RV()
      bonus_loading <- isTRUE(finances$loading) || isTRUE(finances$finance_loading)
      missing_bonus <- any(vapply(rows[, intersect(c("points_bonus", "mvp_bonus", "best_xi_bonus", "position_bonus"), names(rows)), drop = FALSE], anyNA, logical(1)))
      fm_info(
        p(if (single_round_RV() != "all") {
          fm_msg("standings.round_lineup_hint")
        } else if (is.null(general)) {
          fm_msg("standings.partial_range")
        } else {
          fm_msg("standings.movement_hint")
        }),
        if (isTRUE(general$loading)) p(fm_msg("standings.movement_loading")),
        if (is.null(general$data) && !is.null(general$error)) p(fm_msg("standings.movement_pending")),
        if (identical(attr(general$data, "fetch_status"), "stale")) p(fm_msg("standings.movement_saved")),
        if (partial_view_RV() && length(attr(rows, "bonus_pending_rounds"))) {
          pending <- attr(rows, "bonus_pending_rounds")
          credited <- attr(rows, "bonus_credited_rounds")
          round_list <- function(rounds) {
            list(type = "message",
              key = if (length(rounds) == 1L) "standings.round_list_one" else "standings.round_list_many",
              args = list(rounds = paste(rounds, collapse = ", ")))
          }
          if (length(credited)) {
            p(fm_msg("standings.credited_points", credited = round_list(credited), pending = round_list(pending)))
          } else if (length(attr(rows, "bonus_completed_rounds"))) {
            p(fm_msg("standings.completed_bonuses", pending = paste(pending, collapse = ", ")))
          } else {
            p(fm_msg("standings.pending_bonuses", pending = paste(pending, collapse = ", ")))
          }
        },
        if (bonus_loading && missing_bonus) {
          p(fm_msg("ui.bonus_totals_are_loading_available_standings_remain_visible"))
        } else if (missing_bonus && length(attr(rows, "bonus_completed_rounds"))) {
          gaps <- classification_bonus_gaps(finances, attr(rows, "bonus_completed_rounds"), rows$team_id)
          gaps <- gaps[lengths(gaps) > 0L]
          labels <- c(points = "ui.points", mvp = "ui.mvp", dreamteam = "ui.best_xi", ranking = "filter.position")
          if (length(gaps)) {
            p(fm_msg("standings.bonus_coverage_details"),
              lapply(seq_along(gaps), function(i) {
                rounds <- gaps[[i]]
                round_key <- if (length(rounds) == 1L) "standings.bonus_round_one" else "standings.bonus_round_many"
                tagList(if (i > 1L) " · ",
                  fm_msg("standings.bonus_gap",
                    bonus = list(type = "message", key = labels[[names(gaps)[i]]]),
                    rounds = list(type = "message", key = round_key, args = list(rounds = paste(rounds, collapse = ", ")))))
              }))
          } else {
            p(fm_msg("standings.bonus_coverage_missing"))
          }
        },
        if (nzchar(mvp_text(finances$finance_error))) p(fm_known_message(finances$finance_error)),
        if (nzchar(mvp_text(finances$reason))) p(fm_known_message(finances$reason)),
        if (nzchar(mvp_text(finances$saved_at))) {
          p(fm_msg("standings.saved_bonuses",
            time = format(fm_time(finances$saved_at), "%Y-%m-%d %H:%M UTC", tz = "UTC")))
        },
        if (length(failures)) {
          p(fm_known_message(resource_failure_message(failures[[1]])))
        },
        if (isTRUE(history$loading)) {
          p(fm_msg("ui.historical_round_scores_are_loading_available_live_scores"))
        },
        if (stale) {
          p(if (any(vapply(ranking$results, function(value) !is.null(attr(value, "fetch_error")), logical(1)))) {
            fm_msg("standings.saved_rounds_failed")
          } else {
            fm_msg("standings.saved_rounds_sync")
          })
        },
        error = length(failures) > 0L || nzchar(mvp_text(finances$finance_error)) ||
          (!bonus_loading && missing_bonus && length(attr(rows, "bonus_completed_rounds")) > 0L)
      )
    })
    lineup_context_RV <- reactive({
      round <- single_round_RV()
      catalog <- rounds_RV()
      index <- match(suppressWarnings(as.numeric(round)), catalog$round_number)
      auth <- login_token()
      paste(
        if (valid_login(auth)) {
          auth[["userid"]]
        } else {
          ""
        }, championship_id(), round,
        if (length(index) == 1L && !is.na(index)) {
          catalog$round_id[index]
        } else {
          ""
        },
        sep = ":"
      )
    })
    selected_lineup_RV <- reactiveVal(NULL)
    modal_round <- reactiveVal(NULL)
    lineup_opening <- 0L
    modal_history <- reactive({
      selected <- selected_lineup_RV()
      req(is_module_active(), selected, identical(selected$context, lineup_context_RV()))
      state <- classification_read_state(function()
        get_user_team_rounds(login_token(), championship_id(), selected$team_id))
      catalog <- rounds_RV()
      history <- classification_round_rows(state$data, selected$team_id, selected$team_name, catalog, include_id = TRUE)
      if (!selected$round_id %in% history$round_id) {
        history <- bind_rows(history, data.frame(round = as.numeric(selected$round_number),
          round_id = selected$round_id, points = selected$points))
      }
      for (ranking in active_ranking_RV()$results) {
        player_team <- match(selected$team_id, ranking$rows$team_id)
        row <- match(ranking$round_id, history$round_id)
        if (length(row) == 1L && !is.na(row) && !is.na(player_team) && is.finite(ranking$rows$points[player_team]))
          history$points[row] <- ranking$rows$points[player_team]
      }
      list(rows = history[order(history$round, decreasing = TRUE), ], error = state$error)
    })
    displayed_lineup <- reactive({
      selected <- selected_lineup_RV()
      round <- modal_round()
      if (!is.null(selected) && !is.null(round)) {
        selected$round_id <- round$round_id
        selected$round_number <- as.character(round$round)
      }
      selected
    })
    observeEvent(input$lineup_round_click, {
      click <- input$lineup_round_click
      selected <- selected_lineup_RV()
      if (is.list(click) && !is.null(selected) && identical(click$team, selected$team_id) &&
          identical(click$context, lineup_context_RV()) && identical(selected$context, click$context) &&
          is.character(click$id) && length(click$id) == 1L) {
        rows <- modal_history()$rows
        i <- match(click$id, rows$round_id)
        if (!is.na(i)) modal_round(rows[i, c("round", "round_id"), drop = FALSE])
      }
    })
    output$lineup_rounds <- renderUI({
      selected <- displayed_lineup()
      history <- modal_history()
      rows <- history$rows
      tagList(
        div(class = "fm-classification-rounds", role = "group",
          `aria-label` = fm_message_text("stat.select_round"), `data-fm-aria-label` = "stat.select_round",
          lapply(seq_len(nrow(rows)), function(i) {
            active <- identical(rows$round_id[i], selected$round_id)
            tags$button(type = "button", class = paste("btn fm-round-button", if (active) "active"),
              `aria-pressed` = if (active) "true" else "false",
              `data-id` = rows$round_id[i], `data-team` = selected$team_id, `data-context` = selected$context,
              onclick = paste0("Shiny.setInputValue('", session$ns("lineup_round_click"),
                "',{id:this.dataset.id,team:this.dataset.team,context:this.dataset.context},{priority:'event'})"),
              fm_msg("classification.lineup_round", number = rows$round[i]), tags$br(),
              if (is.finite(rows$points[i])) rows$points[i] else "—")
          })),
        if (!is.null(history$error)) fm_info(resource_failure_message(history$error), error = TRUE)
      )
    })
    output$lineup_round_title <- renderUI({
      selected <- displayed_lineup()
      req(selected)
      fm_msg("classification.lineup_round", number = selected$round_number)
    })
    observeEvent(lineup_context_RV(),
      {
        # Background publications can invalidate this reactive with the same ID.
        selected <- selected_lineup_RV()
        if (!is.null(selected) && !identical(selected$context, lineup_context_RV())) {
          selected_lineup_RV(NULL)
          removeModal(session = session)
        }
      },
      ignoreInit = TRUE
    )
    observeEvent(input$lineup_team_click, {
      click <- input$lineup_team_click
      if (!is.list(click) || single_round_RV() == "all" || !identical(mvp_text(click$context), lineup_context_RV())) {
        return()
      }
      rows <- standings_RV()
      i <- match(mvp_text(click$id), as.character(rows$team_id))
      catalog <- rounds_RV()
      r <- match(as.numeric(single_round_RV()), catalog$round_number)
      if (is.na(i) || is.na(r) || !nzchar(mvp_text(catalog$round_id[r]))) {
        return()
      }
      modal_round(NULL)
      lineup_opening <<- lineup_opening + 1L
      selected_lineup_RV(list(
        team_id = as.character(rows$team_id[i]), team_name = rows$team_name[i], points = rows$points[i],
        round_id = as.character(catalog$round_id[r]), round_number = single_round_RV(), context = lineup_context_RV()
      ))
      showModal(modalDialog(
        title = tagList(rows$team_name[i], "·", uiOutput(session$ns("lineup_round_title"), inline = TRUE)),
        div(class = "player-card-close-shortcut fm-lineup-close-shortcut", modalButton(fm_msg("ui.close_lineup"))),
        tags$script(HTML(sprintf(
          "$('#shiny-modal').one('hidden.bs.modal',function(){Shiny.setInputValue('%s',%d,{priority:'event'});var table=document.getElementById(%s);if(table){var button=Array.from(table.querySelectorAll('[data-team-id]')).find(function(n){return n.dataset.teamId===%s});if(button&&button.getClientRects().length)button.focus();}});",
          session$ns("lineup_closed"), lineup_opening,
          jsonlite::toJSON(session$ns("classification_table"), auto_unbox = TRUE),
          jsonlite::toJSON(as.character(rows$team_id[i]), auto_unbox = TRUE)))),
        uiOutput(session$ns("lineup_rounds")),
        uiOutput(session$ns("round_lineup_ui")), size = "l", easyClose = TRUE,
        footer = modalButton(fm_msg("ui.close"))
      ), session = session)
    })
    observeEvent(input$lineup_closed, {
      if (isTRUE(input$lineup_closed == lineup_opening)) {
        selected_lineup_RV(NULL)
        modal_round(NULL)
      }
    })
    live_round <- reactive({
      selected <- displayed_lineup()
      if(!is.function(round_calendar) || !isTRUE(is_module_active()) ||
         is.null(selected) || !identical(selected$team_id,user_team_id()) ||
         !identical(selected$context,lineup_context_RV()))return(NULL)
      rounds <- live_sub_rounds(round_calendar())
      i <- match(selected$round_id,rounds$round_id)
      if(is.na(i))return(NULL)
      list(id=rounds$round_id[i],number=rounds$round_number[i])
    })
    modal_round_points <- function(round_id) {
      rows <- modal_history()$rows
      rows$points[match(round_id, rows$round_id)]
    }
    live_sub_server("live",function()!is.null(live_round()),login_token,championship_id,user_team_id,
      live_round,round_calendar,published_points=modal_round_points)
    output$round_lineup_ui <- renderUI({
      selected <- displayed_lineup()
      req(!is.null(selected), identical(selected$context, lineup_context_RV()), is_module_active() == TRUE)
      if(!is.null(live_round()))return(uiOutput(session$ns("live-pitch")))
      result <- round_lineup_read_state(function() get_round_lineup_snapshot(login_token(), championship_id(), selected$team_id, selected$round_id))
      if (is.null(result$data)) {
        return(fm_info(if (isTRUE(result$loading)) {
          "Loading the official round lineup…"
        } else {
          resource_failure_message(result$error)
        }, error = !isTRUE(result$loading),pending=isTRUE(result$loading)))
      }
      tagList(
        if (identical(attr(result$data, "fetch_status"), "stale")) {
          fm_info(fm_msg("ui.showing_the_saved_lineup_while_the_latest_source"), error = !is.null(result$error))
        },
        round_lineup_pitch_ui(result$data$answer, rounds=rounds_RV(), round_id=selected$round_id,
          published_points=modal_round_points(selected$round_id))
      )
    })
    output$classification_table <- renderReactable({
      rows <- standings_RV()
      if (!nrow(rows)) {
        return(NULL) # The collapsed status above carries the full explanation.
      }
      rows <- rows[order(!is.finite(rows$points), rows$rank, na.last = TRUE), , drop = FALSE]
      bonus_columns <- c("points_bonus", "mvp_bonus", "best_xi_bonus", "position_bonus")
      pending_only <- length(attr(rows, "bonus_pending_rounds")) > 0L &&
        !length(attr(rows, "bonus_completed_rounds"))
      bonus_na <- if (pending_only) {
        "Pending"
      } else if (isTRUE(finance_data_RV()$loading)) {
        "Loading…"
      } else {
        "Unavailable"
      }
      latest <- single_round_RV() != "all" && as.numeric(single_round_RV()) == ordered_rounds_RV()[1L]
      hide_bonuses <- latest && !any(vapply(
        rows[, intersect(bonus_columns, names(rows)), drop = FALSE],
        function(values) any(is.finite(values)), logical(1)
      ))
      ids <- as.character(rows$team_id)
      own_id <- fm_scalar(user_team_id(), "")
      click <- if (single_round_RV() != "all") {
        htmlwidgets::JS(paste0("function(rowInfo){if(!rowInfo)return;var ids=", jsonlite::toJSON(ids), ";Shiny.setInputValue(", jsonlite::toJSON(session$ns("lineup_team_click"), auto_unbox = TRUE), ",{id:ids[rowInfo.index],context:", jsonlite::toJSON(lineup_context_RV(), auto_unbox = TRUE), ",nonce:Date.now()},{priority:'event'});}"))
      } else {
        NULL
      }
      remaining <- rows$players_left
      trend <- rows$trend
      movement <- rows$position_change
      rows <- rows[, intersect(c("rank", "team_name", "points", "rounds", "points_bonus", "mvp_bonus", "best_xi_bonus", "position_bonus"), names(rows)), drop = FALSE]
      fm_reactable(rows,
        compact = TRUE, striped = TRUE, highlight = single_round_RV() != "all", onClick = click, defaultSorted = "rank", defaultColDef = colDef(na = "Unavailable", sortNALast = TRUE, vAlign = "center", headerVAlign = "center"),
        rowClass = function(index) {
          if (nzchar(own_id) && ids[index] %in% own_id) {
            "fm-own-team-row"
          } else {
            NULL
          }
        },
        columns = c(
          if ("rounds" %in% names(rows)) {
            list(rounds = colDef(show = FALSE))
          },
          list(
            rank = colDef(name = "Rank", minWidth = if (is.null(trend)) 65 else 78, na = "-",
              cell = if (!is.null(trend)) function(value, index) {
                classification_rank_cell(value, trend[index], movement[index])
              }), team_name = colDef(name = "Team", minWidth = 150, cell = function(value, index) {
              if (single_round_RV() == "all") {
                return(value)
              }
              tags$button(
                type = "button", class = "btn btn-link fm-lineup-open", `data-team-id` = ids[index],
                title = paste("Open round lineup for", value),
                onclick = paste0(
                  "event.stopPropagation();Shiny.setInputValue(", jsonlite::toJSON(session$ns("lineup_team_click"), auto_unbox = TRUE),
                  ",{id:", jsonlite::toJSON(ids[index], auto_unbox = TRUE), ",context:", jsonlite::toJSON(lineup_context_RV(), auto_unbox = TRUE),
                  ",nonce:Date.now()},{priority:'event'});"
                ), value
              )
            }), points = colDef(
              name = if (is.null(remaining)) {
                "Points"
              } else {
                "Points (left)"
              },
              cell = function(value, index) {
                classification_points_cell(value, if (!is.null(remaining)) {
                  remaining[index]
                })
              }
            ),
            points_bonus = colDef(name = "Points bonus (€)", show = !hide_bonuses, na = bonus_na, minWidth = 140, format = colFormat(separators = TRUE, digits = 0)),
            mvp_bonus = colDef(name = "MVP bonus (€)", show = !hide_bonuses, na = bonus_na, minWidth = 140, format = colFormat(separators = TRUE, digits = 0)),
            best_xi_bonus = colDef(name = "Best XI bonus (€)", show = !hide_bonuses, na = bonus_na, minWidth = 140, format = colFormat(separators = TRUE, digits = 0)),
            position_bonus = colDef(name = "Position bonus (€)", show = !hide_bonuses, na = bonus_na, minWidth = 140, format = colFormat(separators = TRUE, digits = 0))
          )
        )
      )
    })
    output$rank_evolution_plot <- renderPlotly({
      rows <- round_rows_RV()
      if (!nrow(rows)) {
        return(plot_ly() %>% fm_plot_layout(annotations = list(list(text = "No published round history", showarrow = FALSE))))
      }
      numbers <- sort(unique(rows$round))
      history <- bind_rows(lapply(numbers, function(n) {
        d <- classification_window_table(rows, c(min(numbers), n))
        d$round <- n
        d
      }))
      range <- round_window_RV()
      if (length(range) == 2L) {
        history <- history[history$round >= range[1] & history$round <= range[2], , drop = FALSE]
      }
      if (!is.null(single_round_RV()) && single_round_RV() != "all") {
        history <- history[history$round == as.numeric(single_round_RV()), , drop = FALSE]
      }
      plot_ly(history, x = ~round, y = ~rank, color = ~team_name, type = "scatter", mode = "lines+markers") %>%
        fm_plot_layout(xaxis = list(title = "Round", dtick = 1), yaxis = list(title = "Cumulative rank", autorange = "reversed", dtick = 1))
    })
    output$configured_rewards_ui <- renderUI({
      req(is_module_active() == TRUE, login_token(), championship_id(), user_team_id())
      if (!is.null(refresh_trigger)) {
        refresh_trigger()
      }
      # Reuse the configuration already loaded for League settings. Standalone
      # callers can still acquire it through the scoped team-information cache.
      snapshot <- NULL
      settings <- classification_read_state(function() {
        if (is.function(league_settings_source)) {
          league_settings_source()
        } else {
          list(info = get_user_team_info(login_token(), championship_id(), user_team_id()))
        }
      })
      if (is.null(settings$data)) {
        return(fm_info(if (isTRUE(settings$loading)) {
          "Loading league settings…"
        } else {
          resource_failure_message(settings$error)
        }, error = !isTRUE(settings$loading),pending=isTRUE(settings$loading)))
      }
      snapshot <- settings$data
      if (is.function(league_settings_source)) {
        configuration <- utils::modifyList(
          snapshot$league$configuration %||% list(),
          snapshot$info$configuration %||% list()
        )
        if (!length(configuration)) {
          return(fm_info(
            if (identical(snapshot$status, "loading")) {
              "Loading league settings…"
            } else {
              resource_failure_message(snapshot$error)
            }, error = !identical(snapshot$status, "loading"),pending=identical(snapshot$status,"loading")
          ))
        }
        info <- list(configuration = configuration)
      } else {
        info <- snapshot$info
      }
      rules <- normalize_league_rules(info)
      tagList(
        p(fm_msg("finance.rewards", point = fm_money_arg(rules$money_per_point),
          pool = fm_money_arg(rules$ranking_pool), mode = fm_message_arg(switch(fm_scalar(rules$ranking_mode, ""),
            top = "Highest scores first", flop = "Lowest scores first", fm_scalar(rules$ranking_mode, "Unavailable"))),
          mvp = fm_money_arg(rules$mvp_reward), xi = fm_money_arg(rules$dreamteam_reward))),
        if (isTRUE(snapshot$stale)) {
          fm_info(fm_msg("ui.showing_saved_league_settings_while_the_latest_configuration"), error = !is.null(snapshot$error))
        }
      )
    })
    dreamteam_state <- reactive({
      req(is_module_active(), single_round_RV() != "all")
      if (is.function(refresh_trigger)) refresh_trigger()
      catalog <- rounds_RV()
      index <- match(as.numeric(single_round_RV()), catalog$round_number)
      if (is.na(index)) return(NULL)
      classification_read_state(function() get_round_dreamteam(login_token(), championship_id(), catalog$round_id[index]))
    })
    dreamteam_players <- reactive(classification_dreamteam_rows(dreamteam_state()$data))
    card_catalog <- factual_read_adapter(session, "get_championship_players", login_token, championship_id,
      is_active = is_module_active, refresh_trigger = refresh_trigger, state_only = TRUE)
    card_links <- award_player_cards(session, is_module_active, login_token, championship_id, user_team_id, refresh_trigger,
      find_name = function(id) {
        players <- dreamteam_players()
        players$player[match(id, players$player_id)]
      }, catalog = function() card_catalog(login_token(), championship_id()),
      find_fixture = function(id) {
        rows <- dreamteam_players()
        match_id <- rows$match_id[rows$player_id %in% id]
        rounds <- rounds_RV()
        round_id <- rounds$round_id[rounds$round_number %in% as.numeric(single_round_RV())]
        if (length(match_id) == 1L && nzchar(match_id) && length(round_id) == 1L)
          list(player_id = id, round_id = round_id, match_id = match_id)
      })
    output$dreamteam_box_ui <- renderUI({
      req(is_module_active() == TRUE, login_token(), championship_id())
      if (is.null(single_round_RV()) || single_round_RV() == "all") {
        return(p(fm_msg("ui.select_one_round_to_see_its_published_dream")))
      }
      dreamteam <- dreamteam_state()
      if (is.null(dreamteam)) {
        return(fm_info(fm_msg("ui.round_identity_unavailable"), error = TRUE))
      }
      if (is.null(dreamteam$data)) {
        return(fm_info(if (isTRUE(dreamteam$loading)) {
          "Loading the published dream team…"
        } else {
          resource_failure_message(dreamteam$error)
        }, error = !isTRUE(dreamteam$loading),pending=isTRUE(dreamteam$loading)))
      }
      players <- dreamteam_players()
      if (!nrow(players)) {
        return(fm_info(fm_msg("ui.the_dream_team_has_not_been_published_or")))
      }
      card_links(classification_dreamteam_table(players))
    })
    list(refresh_selection = reactive({
      rounds <- rounds_RV()
      number <- if (!partial_view_RV()) selected_round_RV()
      index <- match(number, rounds$round_number)
      list(round_id = fm_scalar(rounds$round_id[index], ""),
        history = partial_view_RV() || isTRUE(rounds$is_finished[index]))
    }))
  })
}
