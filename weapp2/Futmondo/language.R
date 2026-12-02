# Browser presentation messages. Locale is deliberately outside Shiny's input graph.
fm_catalogue <- jsonlite::read_json("www/messages.json", simplifyVector = FALSE)
fm_english_keys <- setNames(names(fm_catalogue),
  vapply(fm_catalogue, function(entry) entry[["en"]], character(1)))

fm_message_arg <- function(value) {
  key <- unname(fm_english_keys[trimws(value)])
  if (length(key) == 1L && !is.na(key)) list(type = "message", key = key) else value
}

fm_money_arg <- function(value) list(type = "money", value = as.numeric(value))
fm_number_arg <- function(value) list(type = "number", value = as.numeric(value))
fm_date_arg <- function(value, timezone = fm_display_timezone()) {
  list(type = "date", value = as.numeric(fm_time(value)) * 1000, zone = timezone)
}

# Substitute only tokens in the template, never tokens inside a supplied name.
fm_message_text <- function(key, args = list(), language = "en") {
  template <- fm_catalogue[[key]][[language]]
  if (is.null(template)) stop("Unknown message key or language: ", key)
  tokens <- gregexpr("\\{[a-zA-Z][a-zA-Z0-9_]*\\}", template, perl = TRUE)
  fields <- substring(regmatches(template, tokens)[[1]], 2L)
  fields <- sub("}$", "", fields)
  if (!setequal(fields, names(args))) stop("Incorrect message arguments for ", key)
  render <- function(value) {
    if (is.list(value)) {
      type <- value$type
      if (type == "message") return(fm_message_text(value$key, args = if (is.null(value$args)) list() else value$args, language = language))
      value_num <- value$value
      if (length(value_num) != 1L || !is.finite(value_num))
        return(fm_catalogue[[if (type == "date") "date.unknown" else "ui.unavailable"]][[language]])
      if (type == "date") {
        stamp <- as.POSIXct(value_num / 1000, origin = "1970-01-01", tz = "UTC")
        return(format(stamp, "%d/%m/%Y %H:%M %Z", tz = value$zone))
      }
      en <- language == "en"
      num <- format(value_num, trim = TRUE, scientific = FALSE,
        big.mark = if (en) "," else ".", decimal.mark = if (en) "." else ",")
      if (type == "money") return(if (en) paste0(if (value_num < 0) "-€" else "€", sub("^-", "", num)) else paste(num, "€"))
      return(num)
    }
    if (length(value) != 1L || is.na(value)) return(fm_catalogue[["ui.unavailable"]][[language]])
    as.character(value)
  }
  if (length(fields)) regmatches(template, tokens) <- list(vapply(args[fields], render, character(1)))
  template
}

fm_msg <- function(key, ...) {
  args <- list(...)
  htmltools::tags$span(`data-fm-msg` = key,
    `data-fm-args` = if (length(args)) as.character(jsonlite::toJSON(args, auto_unbox = TRUE, na = "null", digits = NA)),
    fm_message_text(key, args))
}

# Keep the original account-local time and zone visible in either language.
fm_observation_times <- function(times) {
  labels <- lapply(names(times), function(key) {
    stamp <- fm_time(times[[key]])
    if (length(stamp) != 1L || is.na(stamp) || stamp > Sys.time()) return(NULL)
    fm_msg(paste0("observed.", key), time = fm_format_datetime(stamp))
  })
  labels <- Filter(Negate(is.null), labels)
  if (!length(labels)) return(NULL)
  shiny::tagList(lapply(seq_along(labels), function(i) shiny::tagList(if (i > 1L) " · ", labels[[i]])))
}

# Use only at application-authored text boundaries, including older saved messages.
fm_known_message <- function(value) {
  if (!is.character(value) || length(value) != 1L || is.na(value)) return(value)
  key <- unname(fm_english_keys[trimws(value)])
  if (!is.na(key)) return(fm_msg(key))
  # Older saved failures contain a public support reference inside the sentence.
  if (startsWith(value, "Refresh queued for ")) {
    found <- regmatches(value, regexec("^Refresh queued for (.+)\\. Updates appear as the worker publishes them\\.$", value))[[1]]
    if (length(found)) return(fm_msg("worker.refresh_page", page = fm_message_arg(found[2])))
  }
  if (grepl(" (FM-", value, fixed = TRUE)) {
    found <- regmatches(value, regexec("^(Source request|Connection|Source response|Source data|Read limit|Data) unavailable \\((FM-[A-Z]+-[0-9]{6})\\)\\. Refresh to retry\\.$", value))[[1]]
    if (length(found)) {
      category <- c("Source request" = "source.http", Connection = "source.network",
        "Source response" = "source.parser", "Source data" = "source.schema",
        "Read limit" = "source.limit", Data = "source.other")
      return(fm_msg(unname(category[found[2]]), ref = found[3]))
    }
  }
  value
}

fm_count_msg <- function(group, count, ...) {
  if (length(count) != 1L || !is.finite(count)) return(fm_msg("ui.unavailable"))
  if (count == 0) return(fm_msg(paste0(group, "_none")))
  if (count == 1) return(fm_msg(paste0(group, "_one"), ...))
  fm_msg(paste0(group, "_many"), count = fm_number_arg(count), ...)
}

# Labels are computed in the account timezone. The visible column retains the
# numeric timestamp, including seconds that the displayed minute omits.
fm_table_date_cell <- htmlwidgets::JS("function(cell) {
  const label = cell.row.date_label;
  const key = cell.value == null && window.fmLanguage?.key(label);
  return key ? React.createElement('span', {'data-fm-msg': key}, fmLanguage.message(key)) : label;
}")
fm_table_player_cell <- htmlwidgets::JS("function(cell) { return cell.row.player_html; }")

# Column definitions identify authored headers. Cell values and sort keys
# remain untouched, except for explicitly identified single-column status tables.
fm_reactable <- function(data, ..., columns = NULL) {
  if (identical(names(data), "Status")) {
    if (is.null(columns$Status)) columns$Status <- reactable::colDef(name = "Status")
    if (is.null(columns$Status$cell)) columns$Status$cell <- function(value) fm_known_message(value)
  }
  for (field in names(columns)) {
    column <- columns[[field]]
    if (!is.null(column[["header", exact = TRUE]]) || identical(column$show, FALSE)) next
    label <- if (is.null(column$name)) field else column$name
    if (!is.character(label) || length(label) != 1L) next
    key <- unname(fm_english_keys[label])
    if (!is.na(key)) columns[[field]]$header <- fm_msg(key)
  }
  reactable::reactable(data, ..., columns = columns)
}

fm_language_selector <- function() {
  option <- function(value, lang, name) {
    htmltools::tags$button(type = "button", lang = lang, `data-fm-language` = value,
      `aria-pressed` = if (value == "en") "true" else "false", name)
  }
  htmltools::tags$span(class = "fm-language-control",
    htmltools::tags$button(type = "button", class = "btn fm-language", `aria-expanded` = "false",
      `aria-label` = fm_message_text("language.current"), `data-fm-aria-label` = "language.current",
      fm_msg("language.code"), htmltools::tags$span(class = "caret", `aria-hidden` = "true")),
    htmltools::tags$span(class = "fm-language-options", role = "group", hidden = "hidden",
      `aria-label` = fm_message_text("language.label"), `data-fm-aria-label` = "language.label",
      option("en", "en", "English"), option("es-ES", "es-ES", "Español (España)")))
}

fm_language_assets <- function() {
  shiny::tagList(
    htmltools::tags$script(type = "application/json", id = "fm-messages",
      htmltools::HTML(paste(readLines("www/messages.json", warn = FALSE, encoding = "UTF-8"), collapse = ""))),
    shiny::includeScript("www/language.js"),
    shiny::includeCSS("www/language.css"))
}


# Only for the application-authored static shell. Dynamic data is marked at
# its display site so a team named “Home” always retains its original name.
fm_static_labels <- function(node) {
  if (inherits(node, "shiny.tag")) {
    if (node$name %in% c("script", "style", "svg", "textarea") ||
        !is.null(node$attribs$`data-fm-msg`)) return(node)
    for (attr in c("aria-label", "placeholder", "title")) {
      value <- node$attribs[[attr]]
      if (is.character(value) && length(value) == 1L) {
        key <- unname(fm_english_keys[value])
        if (!is.na(key)) node$attribs[[paste0("data-fm-", attr)]] <- key
      }
    }
    if (node$name == "option" && length(node$children) == 1L) {
      label <- node$children[[1]]
      if (is.character(label)) {
        key <- unname(fm_english_keys[label])
        if (!is.na(key)) {
          node$attribs$`data-fm-msg` <- key
          if (is.null(node$attribs$value)) node$attribs$value <- label
        }
      }
    } else node$children <- lapply(node$children, fm_static_labels)
    if (node$name == "select") {
      options <- Filter(function(item) inherits(item, "shiny.tag") && item$name == "option" &&
        !is.null(item$attribs$`data-fm-msg`), node$children)
      map <- setNames(lapply(options, function(item) item$attribs$`data-fm-msg`),
        vapply(options, function(item) as.character(item$attribs$value), character(1)))
      # Shiny also serializes selectize choices as an HTML option string.
      # Read only option labels in the authored shell; identifiers stay opaque.
      encoded <- Filter(function(item) inherits(item, "html"), node$children)
      if (length(encoded)) {
        tree <- xml2::read_html(paste0("<select>", paste(unlist(encoded), collapse = ""), "</select>"))
        opts <- xml2::xml_find_all(tree, "//option")
        values <- xml2::xml_attr(opts, "value")
        keys <- unname(fm_english_keys[xml2::xml_text(opts)])
        named <- !is.na(values) & !is.na(keys)
        map <- c(map, setNames(as.list(keys[named]), values[named]))
      }
      if (length(map)) node$attribs$`data-fm-choices` <- as.character(jsonlite::toJSON(map, auto_unbox = TRUE))
    }
  } else if (inherits(node, "shiny.tag.list") || (is.list(node) && !is.object(node))) {
    node[] <- lapply(node, fm_static_labels)
  } else if (is.character(node) && length(node) == 1L && !is.object(node)) {
    node <- fm_known_message(node)
  }
  node
}
