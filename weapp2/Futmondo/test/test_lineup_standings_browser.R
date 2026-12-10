source('test/fixtures/lineup_standings.R')
# Include a credited installment, a historical coverage gap and a stale ranking.
fixture_ranking <- get_classification_round_ranking
get_classification_round_ranking <- function(...) {
  result <- fixture_ranking(...)
  attr(result, "fetch_status") <- "stale"
  result
}
get_classification_general_ranking <- function(...) {
  data.frame(team_id = c("rival", "own"), team_name = c("Rival Team", "Your Team"),
    points = c(155, 150), rank = 1:2, trend = c("top", "flop"))
}
get_classification_round_ranking <- local({
  read <- get_classification_round_ranking
  function(login, championship_id, user_team_id, round_id, round_number) {
    result <- read(login, championship_id, user_team_id, round_id, round_number)
    if (round_number == 4) {
      result$round_id <- result$rows$round_id <- "r4"
      result$round_number <- result$rows$round <- 4
      result$rows$points <- c(40, 32)
      if (isTRUE(shiny::getDefaultReactiveDomain()$rootScope()$input$fixture_former_team)) {
        former <- transform(result$rows[1, ], team_id = "former", team_name = "Former Team", points = 35)
        result$rows <- rbind(result$rows, former)
      }
    } else {
      result$rows$points <- c(50, 75)
      result$rows$position <- c(2, 1)
    }
    result
  }
})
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
browser_server <- function(input, output, session) {
  fixture_server(input, output, session)
  output$fixture_counts <- renderText({
    jsonlite::toJSON(c(list(sample = input$fixture_counter_sample), as.list(fixture_counts)), auto_unbox = TRUE)
  })
}
shiny::runApp(shinyApp(fixture_ui(),browser_server),host='127.0.0.1',
  port=as.integer(Sys.getenv('FUTMONDO_COMBINED_TEST_PORT','8598')),launch.browser=FALSE)
