# Server-only application admission policy. See docs/app_access.md.
fm_access_store <- function(blocked = NULL, token = NULL, owner = "", startup = FALSE) {
  reading <- is.null(blocked)
  if (!reading && (!is_authorized_admin(token) || !is.logical(blocked) ||
      length(blocked) != 1L || is.na(blocked)))
    return(promises::promise_reject(simpleError("Unauthorized access-policy change")))
  if (!nzchar(get_sb_url()) || !nzchar(get_sb_key()))
    return(promises::promise_reject(simpleError("Access-policy storage is not configured")))
  query <- if (reading) list(id = "eq.main", select = "admin_only", limit = "1") else
    list(on_conflict = "id", select = "admin_only")
  url <- httr::modify_url(paste0(sub("/$", "", get_sb_url()), "/rest/v1/application_access"), query = query)
  headers <- c(apikey = get_sb_key(), Authorization = paste("Bearer", get_sb_key()),
    `Content-Type` = "application/json", Prefer = "resolution=merge-duplicates,return=representation")
  body <- if (reading) NULL else jsonlite::toJSON(list(id = "main", admin_only = blocked,
    updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")), auto_unbox = TRUE)
  request <- if (reading && startup) {
    fm_async_read_http(url, headers = headers, owner = owner, timeout = 8, priority = "interactive")
  } else {
    fm_async_http(url, if (reading) "GET" else "POST", body, headers, owner = owner, timeout = 8)
  }
  promises::then(request, function(response) {
      rows <- jsonlite::fromJSON(rawToChar(response$content), simplifyVector = FALSE)
      if (!is.list(rows) || !is.null(names(rows)) || length(rows) != 1L || !is.list(rows[[1L]]) ||
          !is.logical(rows[[1L]]$admin_only) || length(rows[[1L]]$admin_only) != 1L ||
          is.na(rows[[1L]]$admin_only)) stop("Invalid or missing access policy")
      value <- rows[[1L]]$admin_only
      if (!reading && !identical(value, blocked)) stop("Access-policy save was not confirmed")
      value
    })
}

# A real, read-only database response is required even for administrators.
# The policy value controls admission separately; either boolean proves access.
fm_database_probe <- function(owner = "", timeout = 10) {
  if (!is.numeric(timeout) || length(timeout) != 1L || !is.finite(timeout) || timeout <= 0)
    return(promises::promise_reject(simpleError("Invalid database check deadline")))
  # Callers provide a dedicated session owner. Standalone checks also get their
  # own cancellation scope, never the transport's shared empty owner.
  if (!nzchar(owner)) owner <- paste0("database:", basename(tempfile("probe-")))
  promises::promise(function(resolve, reject) {
    settled <- FALSE
    timer <- NULL
    started_at <- proc.time()[["elapsed"]]
    finish <- function(error = NULL, category = NULL) {
      if (settled) return(invisible(NULL))
      settled <<- TRUE
      if (is.function(timer)) timer()
      if (is.null(error)) {
        resolve(TRUE)
      } else {
        failure <- resource_failure(error, resource = "database")
        if (!inherits(failure, "fm_async_cancelled")) {
          category <- category %||% failure$category
          elapsed_ms <- round(1000 * (proc.time()[["elapsed"]] - started_at))
          message(sprintf("[Futmondo database probe] category=%s%s elapsed_ms=%.0f", category,
            if (is.null(failure$http_status)) "" else paste0(" status=", failure$http_status), elapsed_ms))
        }
        reject(error)
      }
      invisible(NULL)
    }
    # Includes time spent waiting for a shared transport slot. The underlying
    # read retains its eight-second socket timeout once it is dispatched.
    timer <- later::later(function() {
      if (settled) return(invisible(NULL))
      finish(simpleError("Database connection check timed out"), category = "deadline")
      fm_transport_cancel(owner)
      invisible(NULL)
    }, timeout)
    request <- tryCatch(fm_access_store(owner = owner, startup = TRUE),
      error = function(error) promises::promise_reject(error))
    promises::then(request, function(blocked) {
      if (!is.logical(blocked) || length(blocked) != 1L || is.na(blocked))
        finish(simpleError("Invalid database startup response")) else finish()
    }, function(error) finish(error))
  })
}

fm_app_access <- function(token, owner = "", store = fm_access_store) {
  if (!valid_login(token)) return(promises::promise_resolve(FALSE))
  if (is_authorized_admin(token)) return(promises::promise_resolve(TRUE))
  promises::then(store(owner = owner), function(blocked) {
    # Only an explicit, persisted false opens access. Unknown values fail closed.
    identical(blocked, FALSE)
  })
}

fm_admin_access <- function(session, login_token, active, store = fm_access_store) {
  state <- shiny::reactiveVal(list(blocked = TRUE, loaded = FALSE, busy = FALSE,
    message = "Loading access setting…"))
  generation <- 0L
  closed <- FALSE
  authorized <- function() isTRUE(active()) && is_authorized_admin(login_token())
  load <- function() {
    if (!authorized()) return(invisible(NULL))
    generation <<- generation + 1L
    attempt <- generation
    s <- shiny::isolate(state()); s$busy <- TRUE; s$message <- "Loading access setting…"; state(s)
    promises::then(store(owner = session$token), function(blocked) {
      if (closed || attempt != generation || !shiny::isolate(authorized())) return(NULL)
      state(list(blocked = blocked, loaded = TRUE, busy = FALSE, message = NULL))
      NULL
    }, function(error) {
      if (closed || attempt != generation) return(NULL)
      s <- shiny::isolate(state()); s$busy <- FALSE; s$loaded <- FALSE
      s$message <- "Access setting could not be loaded. Non-admin access remains blocked until it can be verified. Retry loading."
      state(s); NULL
    })
    invisible(NULL)
  }
  shiny::observeEvent(list(active(), login_token()), {
    generation <<- generation + 1L
    state(list(blocked = TRUE, loaded = FALSE, busy = FALSE, message = NULL))
    if (authorized()) load()
  }, ignoreNULL = FALSE)
  shiny::observeEvent(session$input$retry_access, { if (!state()$busy) load() })
  shiny::observeEvent(session$input$admin_only, {
    if (!authorized()) return()
    s <- state(); value <- session$input$admin_only
    if (!s$loaded || s$busy || !is.logical(value) || length(value) != 1L ||
        is.na(value) || identical(value, s$blocked)) return()
    attempt <- generation
    s$busy <- TRUE; s$message <- "Saving access setting…"; state(s)
    promises::then(store(value, login_token(), owner = session$token), function(saved) {
      if (closed || attempt != generation || !shiny::isolate(authorized())) return(NULL)
      state(list(blocked = saved, loaded = TRUE, busy = FALSE, message = "Access setting saved."))
      NULL
    }, function(error) {
      if (closed || attempt != generation) return(NULL)
      # A timeout may have committed. Require a fresh read before another change.
      s <- shiny::isolate(state()); s$busy <- FALSE; s$loaded <- FALSE
      s$message <- "Access change could not be confirmed. Retry loading to verify the stored setting."
      state(s); NULL
    })
  })
  session$output$access_control <- shiny::renderUI({
    shiny::req(authorized())
    s <- state()
    control <- shiny::checkboxInput(session$ns("admin_only"), fm_msg("ui.block_non_admin_access"), value = s$blocked)
    query <- htmltools::tagQuery(control)$find("input")$addAttrs(role = "switch")
    if (!s$loaded || s$busy) query <- query$addAttrs(disabled = "disabled")
    shiny::tagList(shiny::div(class = "fm-access-switch", query$allTags()),
      shiny::p(fm_msg("ui.enabled_only_administrators_can_use_the_app_disabled")),
      fm_info(fm_msg("ui.existing_non_admin_sessions_are_checked_every_2")),
      if (!is.null(s$message)) fm_info(s$message, error = !s$busy && !s$loaded,pending=s$busy),
      shiny::actionButton(session$ns("retry_access"), fm_msg("ui.reload_access_setting"), disabled = s$busy),
      shiny::tags$style(".fm-access-switch input[type=checkbox]{appearance:none;-webkit-appearance:none;width:2.6em;height:1.5em;border-radius:1em;background:#777;position:relative;vertical-align:middle;margin-top:0;cursor:pointer}.fm-access-switch input:checked{background:#167a5c}.fm-access-switch input:before{content:'';position:absolute;width:1.1em;height:1.1em;left:.2em;top:.2em;background:white;border-radius:50%}.fm-access-switch input:checked:before{left:1.3em}.fm-access-switch input:focus-visible{outline:2px solid #167a5c;outline-offset:2px}.fm-access-switch input:disabled{opacity:.5;cursor:wait}.fm-access-switch label span{padding-left:1.1em}"))
  })
  session$onSessionEnded(function() { closed <<- TRUE; generation <<- generation + 1L })
  invisible(state)
}
