#!/usr/bin/env Rscript
# Check both translations even for keys that are only used by JavaScript.
source("language.R")
check <- function(ok, message) if (!isTRUE(ok)) stop(message, call. = FALSE)
tokens <- function(value) sort(unique(regmatches(value, gregexpr("\\{[a-zA-Z][a-zA-Z0-9_]*\\}", value))[[1]]))
for (key in names(fm_catalogue)) {
  entry <- fm_catalogue[[key]]
  check(identical(sort(names(entry)), c("en", "es-ES")), key)
  fields <- tokens(entry$en)
  check(identical(fields, tokens(entry[["es-ES"]])), paste("Placeholder mismatch", key))
  args <- setNames(as.list(seq_along(fields)), gsub("[{}]", "", fields))
  for (lang in names(entry)) {
    value <- fm_message_text(key, args, lang)
    check(nzchar(trimws(value)) && !grepl("[{}]", value), paste("Incomplete message", key, lang))
  }
}
render <- function(tag, lang) {
  args <- tag$attribs$`data-fm-args`
  fm_message_text(tag$attribs$`data-fm-msg`, if (is.null(args)) list() else jsonlite::fromJSON(args, simplifyVector = FALSE), lang)
}
check(identical(render(fm_count_msg("home.offer", 0), "es-ES"), "No hay ofertas pendientes"), "Zero")
check(identical(render(fm_count_msg("home.offer", 1, amount = fm_money_arg(25)), "es-ES"),
  "Hay 1 oferta pendiente por 25 €"), "Singular")
check(identical(render(fm_count_msg("home.offer", 3, amount = fm_money_arg(34567)), "es-ES"),
  "Hay 3 ofertas pendientes por un total de 34.567 €"), "Plural")
for (amount in c(-12345, 0, 12345, NA_real_)) {
  text <- render(fm_msg("finance.cash", amount = fm_money_arg(amount)), "es-ES")
  expected <- if (is.na(amount)) "No disponible" else if (amount < 0) "-12.345 €" else if (amount > 0) "12.345 €" else "0 €"
  check(identical(text, paste("Saldo:", expected)), "Signed or missing amount")
}
name <- paste(rep("Club {amount} <B>", 8), collapse = " ")
purchase <- fm_msg("offer.accept", team = name, amount = fm_money_arg(100))
check(identical(render(purchase, "es-ES"), paste0("¿Aceptas la oferta de ", name, " por 100 €?")), "Named arguments must be opaque")
check(!grepl("<B>", as.character(purchase), fixed = TRUE), "Markup escaping")
check(inherits(try(fm_msg("offer.accept", team = "X"), silent = TRUE), "try-error"), "Reject missing arguments")
check(is.character(fm_known_message(name)), "Keep unmatched source text unchanged")

source("data_contracts.R")
source("Modules/Notifications_Module.R")
event <- data.frame(type = "market", action = "rejectBid", subject = "Club {rojo}",
  player_name = "Álex", league_name = "Primera", notification_money = 12345)
check(identical(render(notification_message_UI(event), "es-ES"),
  "Club {rojo} ha rechazado tu oferta de 12.345 € por Álex en el campeonato Primera."), "Official rejection")
event$notification_money <- NULL
check(identical(render(notification_message_UI(event), "es-ES"),
  "Club {rojo} ha rechazado tu oferta por Álex en Primera. No consta el importe."), "Missing historical amount")
failure <- fm_known_message("Connection unavailable (FM-NET-000123). Refresh to retry.")
check(identical(render(failure, "es-ES"), paste("No se ha podido conectar con la fuente (FM-NET-000123).",
  "Pulsa Actualizar para volver a intentarlo.")), "Saved failure reference")

# Walk the syntax tree so calls split across lines and quoted attribute names
# are checked in the same way as single-line calls. The remaining legacy
# exceptions below are internal button IDs, the brand and the information icon.
sinks <- c("h1","h2","h3","h4","h5","h6","p","strong","small","span","div","li","summary",
  "fm_info","showNotification","modalButton","button","th","td","caption","dt","dd","legend")
inputs <- c("actionButton","actionLink","checkboxInput","textInput","numericInput","passwordInput",
  "selectInput","selectizeInput","radioButtons","checkboxGroupInput","sliderInput","dateRangeInput")
inventory <- character()
known <- unique(vapply(fm_catalogue, "[[", character(1), "en"))
walk <- function(expr, file) {
  if (!is.call(expr)) return()
  atom <- expr[[1]]
  fn <- if (is.symbol(atom)) as.character(atom) else if (is.call(atom) && as.character(atom[[1]])[1] %in% c("::","$"))
    as.character(atom[[length(atom)]])[1] else ""
  parts <- as.list(expr)[-1L]
  named <- names(parts)
  if (is.null(named)) named <- rep("",length(parts))
  for (i in seq_along(parts)) {
    if (identical(parts[i], alist(x=)[1]) || identical(unname(parts[i]), unname(alist(x=)[1]))) next
    x <- parts[[i]]
    if (is.call(x)) { walk(x, file); next }
    if (!is.character(x) || length(x) != 1L) next
    if (fn == "fm_msg" && i == 1L) check(x %in% names(fm_catalogue), paste(file, "Unknown key", x))
    visible <- (fn %in% sinks && named[i] == "") || (fn %in% inputs && (named[i]=="label" || (named[i]=="" && i==2L))) ||
      (fn == "colDef" && named[i]=="name") || (fn %in% c("modalDialog","box") && named[i]=="title") || named[i] %in% c("aria-label","placeholder")
    helper_id <- fn == "button" && is.symbol(atom) && i == 1L && file %in%
      c("Modules/Admin_Module.R", "live_substitution.R")
    if (helper_id || x %in% c("LigaRadar", "i")) next
    if (visible && grepl("[A-Za-z]", x) && !trimws(x) %in% known)
      inventory <<- c(inventory, paste(file, fn, named[i], encodeString(x), sep="\t"))
  }
}
files <- c(list.files(".", "\\.R$"), list.files("Modules", "\\.R$", full.names=TRUE))
for (file in files) for (expr in parse(file)) walk(expr, file)
inventory <- sort(unique(inventory))
if ("--inventory" %in% commandArgs(TRUE)) { writeLines(inventory); quit(status=0) }
check(!length(inventory), paste("Uncatalogued presentation literals:", paste(inventory,collapse="\n")))
cat(length(fm_catalogue), "paired messages checked; R display literals and complete generated sentences passed.\n")
