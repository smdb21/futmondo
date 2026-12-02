source('test/fixtures/lineup_standings.R')
shiny::runApp(shinyApp(fixture_ui(),fixture_server),host='127.0.0.1',
  port=as.integer(Sys.getenv('FUTMONDO_COMBINED_TEST_PORT','8598')),launch.browser=FALSE)
