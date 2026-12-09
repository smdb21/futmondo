# One mounted editor and one mounted standings projection, with independent selections.
lineup_standings_UI <- function() {
  shiny::tagList(
    htmltools::singleton(shiny::tags$style(shiny::HTML(".fm-lineup-browse .shiny-options-group{display:flex;gap:16px;overflow-x:auto;padding:4px 2px 8px}.fm-lineup-browse .radio-inline{flex:0 0 auto;margin-left:0}.fm-lineup-browse .shiny-input-container{max-width:100%}"))),
    shiny::tabsetPanel(id = "lineup_standings_view", selected = "my_team",
      shiny::tabPanel(fm_msg("standings.my_team"), value = "my_team",
        lineup_UI("lineup", browse_history = TRUE)),
      shiny::tabPanel(fm_msg("standings.rounds"), value = "rounds"),
      shiny::tabPanel(fm_msg("standings.general"), value = "general")),
    shiny::conditionalPanel("input.lineup_standings_view !== 'my_team'",
      classification_UI("classification", view_input = "lineup_standings_view")))
}

# Only published/played rounds enter history. A future kickoff alone is not evidence.
lineup_browse_rounds <- function(rounds, groups = list(), history = data.frame()) {
  if (!is.data.frame(rounds) || !all(c("round_id", "round_number") %in% names(rounds))) return(list())
  numbers <- classification_available_rounds(list(rounds = rounds), history, whole_rounds = FALSE)
  numbers <- unique(c(numbers, vapply(groups, function(x) as.numeric(x$number), numeric(1))))
  numbers <- classification_round_order(numbers, rounds)
  rows <- match(numbers, rounds$round_number)
  rows <- rows[!is.na(rows) & !is.na(rounds$round_id[rows]) & nzchar(rounds$round_id[rows])]
  result <- lapply(rows, function(i) list(id = rounds$round_id[i], number = rounds$round_number[i]))
  names(result) <- vapply(result, `[[`, character(1), "id")
  # Real current groups precede older, still-open split rounds.
  ids <- unique(c(names(groups), names(result)))
  result <- result[ids[ids %in% names(result)]]
  result
}
