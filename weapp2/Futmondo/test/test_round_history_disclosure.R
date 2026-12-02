options(futmondo.offline = TRUE)
suppressPackageStartupMessages(source("global.R"))

# Replay the initial matrix failure without starting the history acquisition lane.
fixture <- list(total=528L, completed=0L, remaining=528L, pending=0L, saving=0L, failed=0L,
  initial_errors=list(matrix=list(http_status=500L, reference="FM-HTTP-000002")), matrix_complete=FALSE)
recent_player_points_source <- function(...) list(history=function() data.frame(), status=function() fixture)
selected_player_Server <- function(...) NULL
shiny::testServer(players_table_Server, args=list(players_table_RV=function() data.frame(),
  user_teams_RV=function() NULL), {
  session$flushReact()
  html <- output$recent_points_status$html
  stopifnot(grepl("fm-info-error", html), grepl("0/528 players", html, fixed=TRUE),
    grepl("saved round history (HTTP 500, FM-HTTP-000002)", html, fixed=TRUE))
  roster <- resource_state(data.frame(id=paste0("p", seq_len(18))))
  empty <- data.frame(player_id=character())
  transfers <- list(status="ok", outgoing_status="ok", records=empty, outgoing_records=empty)
  state <- account_squad_display(roster, transfers, resource_state(list(configuration=list(maxPlayersInRoster=20))), 0, 0)
  stamp <- as.POSIXct("2026-01-01 08:14:00", tz="UTC")
  clocks <- fm_observation_times(list(roster=stamp, team=stamp, transactions=stamp, balance=stamp, offers=stamp))
  panel <- shiny::tagList(account_squad_UI(state), clocks, htmltools::HTML(html))
  tree <- xml2::read_html(as.character(panel))
  nodes <- xml2::xml_find_all(tree, "//*[@data-fm-msg]")
  translate <- function(node) {
    args <- xml2::xml_attr(node, "data-fm-args")
    fm_message_text(xml2::xml_attr(node, "data-fm-msg"),
      if (is.na(args)) list() else jsonlite::fromJSON(args, simplifyVector=FALSE), "es-ES")
  }
  spanish <- vapply(nodes, translate, character(1))
  stopifnot(any(grepl("18 en plantilla + 0 pendientes de incorporación", spanish, fixed=TRUE)),
    any(grepl("0 de 528", spanish)), any(grepl("historial por jornada guardado (HTTP 500, FM-HTTP-000002)", spanish, fixed=TRUE)),
    any(grepl("está incompleto", spanish)), all(vapply(c("Plantilla", "Límite de plantilla", "Traspasos", "Saldo", "Ofertas"),
      function(label) any(startsWith(spanish, label)), logical(1))))
  # Optional static fixture for the browser language-switch check.
  destination <- commandArgs(trailingOnly=TRUE)
  if (length(destination)) htmltools::save_html(shiny::tags$html(shiny::tags$head(fm_language_assets()),
    shiny::tags$body(panel)), destination[[1]])
})
cat("PASS populated My Team disclosure preserves counts, source timestamps, HTTP status and support reference in both languages.\n")
