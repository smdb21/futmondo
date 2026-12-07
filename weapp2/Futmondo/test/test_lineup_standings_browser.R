source('test/fixtures/lineup_standings.R')
# Include a credited installment, a historical coverage gap and a stale ranking.
fixture_ranking <- get_classification_round_ranking
get_classification_round_ranking <- function(...) {
  result <- fixture_ranking(...)
  attr(result, "fetch_status") <- "stale"
  result
}
shared_rival_finance_source <- function(...) {
  totals <- expand.grid(round_number = 1:4, bonus_type = c("points", "mvp", "dreamteam", "ranking"))
  totals$amount <- ifelse(totals$bonus_type == "ranking" & totals$round_number == 2, NA_real_, 100)
  totals$points_credited <- FALSE
  totals <- rbind(totals, data.frame(round_number = 5, bonus_type = "points", amount = 50, points_credited = TRUE))
  ledger <- data.frame()
  attr(ledger, "round_bonus_totals") <- totals
  reactive(list(loading = FALSE, cash_ledgers = list(own = ledger, rival = ledger),
    saved_at = "2026-12-06T23:23:00Z"))
}
shiny::runApp(shinyApp(fixture_ui(),fixture_server),host='127.0.0.1',
  port=as.integer(Sys.getenv('FUTMONDO_COMBINED_TEST_PORT','8598')),launch.browser=FALSE)
