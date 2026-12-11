# The public inventory is compared with official workflows in docs/feature_comparison.md.
login_feature_tiers <- function() {
  feature <- function(id) list(id = id, title = fm_message_text(paste0("feature.", id, ".title")),
    description = fm_message_text(paste0("feature.", id, ".description")))
  list(
    list(id = "essentials", title = fm_message_text("login.essentials"), icon = "compass",
      summary = fm_message_text("login.essentials_summary"),
      features = list(
        feature("scouting_filters"),
        feature("clause_transfer_timing"),
        feature("round_range_standings"),
        feature("league_charts"),
        feature("local_timezone")
      )),
    list(id = "advanced", title = fm_message_text("login.advanced"), icon = "chart-line",
      summary = fm_message_text("login.advanced_summary"),
      features = list(
        feature("lineup_optimizer"),
        feature("scheduled_lineups"),
        feature("scheduled_clauses"),
        feature("lineup_status"),
        feature("standings_movement"),
        feature("price_efficiency"),
        feature("rival_cash"),
        feature("league_restart"),
        feature("live_substitutions"),
        feature("pick_round"),
        feature("squad_duels"),
        feature("stats_round"),
        feature("round_award_rankings"),
        feature("recent_average"),
        feature("squad_value_trend"),
        feature("transfer_histogram"),
        feature("trading_profit")
      ))
  )
}

login_features_UI <- function(id) {
  ns <- NS(id)
  screenshots <- c(league_charts = "trends-standings", transfer_histogram = "trends-transfers")
  feature_row <- function(item) {
    example <- if (item$id %in% names(screenshots)) {
      base <- paste0("welcome/", screenshots[[item$id]])
      src <- paste0(base, "-en.webp")
      caption <- ns(paste0(item$id, "_caption"))
      tags$figure(
        tags$a(href = src, target = "_blank", rel = "noopener", `aria-labelledby` = caption,
          `data-welcome-preview` = base,
          tags$img(src = src, alt = "", width = 1040, height = 800, loading = "lazy", decoding = "async")),
        tags$figcaption(id = caption, fm_msg(paste0("welcome.example.", item$id))))
    }
    tags$li(`data-feature` = item$id, tags$details(class = "fm-welcome-feature",
      tags$summary(fm_msg(paste0("feature.", item$id, ".title")),
        tags$span(class = "fm-welcome-sign", `aria-hidden` = "true")),
      tags$p(fm_msg(paste0("feature.", item$id, ".description"))), example))
  }
  tags$section(class = "fm-welcome-tiers", `aria-label` = "LigaRadar features", `data-fm-aria-label` = "login.features",
    lapply(login_feature_tiers(), function(tier) {
      tags$section(class = paste("fm-welcome-tier", paste0("fm-welcome-tier-", tier$id)),
        `aria-labelledby` = ns(paste0("features_", tier$id)),
        div(class = "fm-welcome-tier-heading", icon(tier$icon),
          tags$h2(id = ns(paste0("features_", tier$id)), fm_msg(paste0("login.", tier$id)))),
        tags$p(class = "fm-welcome-tier-summary", fm_msg(paste0("login.", tier$id, "_summary"))),
        tags$ul(lapply(head(tier$features, 3L), feature_row)),
        tags$details(class = "fm-welcome-more",
          tags$summary(fm_msg(paste0("login.", tier$id, "_more")), icon("chevron-down")),
          tags$ul(lapply(tail(tier$features, -3L), feature_row)))
      )
    })
  )
}

login_account_UI <- function(id) {
  actionButton(NS(id, "logout_button"), fm_msg("ui.log_out"), icon = icon("right-from-bracket"))
}

login_UI <- function(id) {
  ns <- NS(id)
  remember <- checkboxInput(ns("remember_login"), fm_msg("ui.remember_me_on_this_device_for_7_days"), value = FALSE)
  if (!exists("remember_login_enabled", mode = "function") || !remember_login_enabled())
    remember <- htmltools::tagQuery(remember)$find("input")$addAttrs(disabled = "disabled")$allTags()
  tags$div(class = "fm-welcome", `data-fm-welcome` = ns(""),
    singleton(shiny::includeCSS("www/welcome.css")),
    singleton(shiny::includeScript("www/welcome.js")),
    singleton(tags$script(src = "remember-login.js")),
    conditionalPanel(condition = "output.signed_in !== 'TRUE'", ns = ns,
      tags$section(class = "fm-welcome-public", `aria-labelledby` = ns("public_title"),
        div(class = "fm-welcome-hero",
          div(class = "fm-welcome-art",
            fm_loading_visual(ns("welcome_visual")),
            tags$button(id = ns("toggle_motion"), type = "button", class = "fm-motion-toggle",
              `aria-label` = "Pause animation", `data-fm-aria-label` = "login.pause", title = "Pause animation",
              icon("pause"), icon("play"))),
          tags$h1(id = ns("public_title"), fm_msg("ui.welcome_to_ligaradar")),
          tags$p(class = "fm-welcome-intro",
            fm_msg("ui.use_your_futmondo_league_s_results_transfers_and")),
          conditionalPanel(condition = "output.login_form_visible === 'TRUE'", ns = ns,
            tags$button(id = ns("open_login"), type = "button", class = "btn fm-welcome-cta",
              disabled = "disabled", `aria-haspopup` = "dialog", `aria-controls` = ns("login_dialog"),
              fm_msg("ui.log_in_with_futmondo"), icon("arrow-right"))),
          uiOutput(ns("database_status"), inline = FALSE, container = div, div(role = "status", `aria-live` = "polite", fm_msg("ui.checking_database_connection"))),
          uiOutput(ns("access_notice"))
        ),
        login_features_UI(id)
      )
    ),
    tags$dialog(id = ns("login_dialog"), class = "fm-login-dialog", `aria-labelledby` = ns("dialog_title"),
      tags$header(
        tags$h2(id = ns("dialog_title"), fm_msg("ui.log_in_to_ligaradar")),
        tags$button(id = ns("close_login"), type = "button", class = "fm-dialog-close",
          `aria-label` = "Close login", `data-fm-aria-label` = "login.close", title = "Close login", icon("xmark"))),
      tags$p(fm_msg("ui.log_in_with_your_futmondo_account_to_authenticate")),
      textInput(ns("user_name"), fm_msg("ui.user_name"), placeholder = "User name"),
      passwordInput(ns("password"), fm_msg("ui.password")),
      remember, uiOutput(ns("remember_availability")),
      tags$p(class = "fm-login-sync-notice", fm_msg("ui.signing_in_starts_automatic_data_synchronization_including_after")),
      actionButton(ns("login_button"), fm_msg("ui.log_in"), class = "fm-welcome-cta", disabled = TRUE),
      div(id = ns("login_progress"), class = "login-feedback", hidden = "hidden",
        role = "status", `aria-live` = "polite", icon("spinner", class = "fa-spin"), span(fm_msg("ui.connecting_to_ligaradar"))),
      uiOutput(ns("login_feedback"))
    )
  )
}

login_Server <- function(id, user = NULL, password = NULL, database_probe = fm_database_probe) {
  moduleServer(id, function(input, output, session) {
    login_token_RV <- reactiveVal(NULL)
    login_pending_RV <- reactiveVal(FALSE)
    database_state <- reactiveVal("checking")
    database_busy <- FALSE
    database_owner <- paste0("database:", session$token)
    database_ready <- function() identical(isolate(database_state()), "ready")
    # Keep credentials hidden from the first browser paint until cookie probing ends.
    restore_checking <- reactiveVal(exists("remember_login_session", mode="function") &&
      exists("remember_login_enabled", mode="function") && remember_login_enabled())
    output$login_form_visible <- renderText((!restore_checking() || identical(database_state(), "error")) && !valid_login(login_token_RV()))
    output$signed_in <- renderText(valid_login(login_token_RV()))
    outputOptions(output, "login_form_visible", suspendWhenHidden=FALSE)
    outputOptions(output, "signed_in", suspendWhenHidden=FALSE)
    generation <- 0L
    closed <- FALSE
    if(is.null(session$userData$startup_stage))session$userData$startup_stage <- reactiveVal("signed_out")
    session$onSessionEnded(function(){closed<<-TRUE;generation<<-generation+1L;fm_transport_cancel(session$token);fm_transport_cancel(database_owner)})
    # Always visible, including while the saved-login probe hides credentials.
    # Do not move this blocking error into the collapsed information panel.
    output$database_status <- renderUI({
      state <- database_state()
      if (identical(state, "ready")) {
        if (restore_checking() && !valid_login(login_token_RV()))
          return(div(role = "status", `aria-live` = "polite", fm_msg("ui.checking_saved_login")))
        return(NULL)
      }
      if (identical(state, "checking")) return(div(role="status", `aria-live`="polite",
        icon("spinner", class="fa-spin"), fm_msg("ui.checking_database_connection")))
      div(class="alert alert-danger", role="alert",
        tags$strong(fm_msg("ui.database_unavailable")),
        p(fm_msg("ui.ligaradar_could_not_connect_to_its_database_login")),
        actionButton(session$ns("database_retry"), fm_msg("ui.retry_connection")))
    })
    outputOptions(output, "database_status", suspendWhenHidden=FALSE)
    # Authentication feedback is intentionally independent from the token.
    # A failed first login changes NULL to NULL, which must still be visible.
    login_feedback_RV <- reactiveVal(NULL)
    output$login_feedback <- renderUI({
      feedback <- login_feedback_RV()
      if (is.null(feedback) || !identical(feedback$kind, "error")) return(NULL)
      fm_info(fm_known_message(feedback$message), error = TRUE, inline = TRUE,
        class=paste("login-feedback", paste0("login-feedback-", feedback$kind)))
    })
    outputOptions(output, "login_feedback", suspendWhenHidden = FALSE)
    # Access can also be revoked while the credentials dialog is closed.
    access_notice <- reactiveVal(NULL)
    output$access_notice <- renderUI({
      message <- access_notice()
      if (!is.null(message)) fm_info(fm_known_message(message), error = TRUE, inline = TRUE)
    })
    remember_retry <- reactiveVal(NULL)
    remember_feedback <- reactiveVal(NULL)
    remembered <- NULL
    output$remember_availability <- renderUI({
      available <- exists("remember_login_enabled",mode="function") && remember_login_enabled()
      if (!available) tags$p(class = "fm-login-note", fm_msg("ui.remembered_login_is_unavailable_on_this_deployment"))
    })
    outputOptions(output, "remember_availability", suspendWhenHidden = FALSE)
    output$remember_feedback <- renderUI({
      feedback<-remember_feedback();if(is.null(feedback))return(NULL)
      fm_info(fm_known_message(feedback$message),
        if(!is.null(remember_retry()))actionButton(session$ns("remember_retry"),fm_msg("ui.retry_saved_access")),
        error=feedback$kind %in% c("error","warning"),
        class=paste("login-feedback",paste0("login-feedback-",feedback$kind)))
    })
    signed_out <- function(){
      restore_checking(FALSE)
      generation <<- generation+1L
      login_pending_RV(FALSE)
      fm_transport_cancel(session$token)
      session$userData$startup_stage("signed_out")
      session$sendCustomMessage(session$ns("login_state"),list(busy=FALSE))
      old <- isolate(login_token_RV())
      if (valid_login(old)) clear_api_cache(old[["userid"]])
      session$userData$futmondo_user_id <- NULL
      login_token_RV(NULL)
      login_feedback_RV(NULL)
      access_notice(NULL)
    }
    deny_access <- function(unavailable = FALSE) {
      signed_out()
      message <- if (unavailable) "App access could not be verified. Please try logging in again shortly." else
        "The app is currently restricted to administrators. Please try again when access is reopened."
      login_feedback_RV(list(kind = "error", message = message))
      access_notice(message)
    }
    authorize <- function(token, on_allowed) {
      if (closed || !database_ready()) return(promises::promise_resolve(FALSE))
      attempt <- generation
      promises::then(fm_app_access(token, owner=session$token), function(allowed) {
        if (closed || !database_ready() || !identical(attempt, generation)) return(FALSE)
        if (isTRUE(allowed)) { on_allowed(); return(TRUE) }
        deny_access(); FALSE
      }, function(error) {
        if (!closed && identical(attempt, generation)) deny_access(TRUE)
        FALSE
      })
    }
    # One bounded asynchronous read every 2 minutes for admitted non-admins.
    # The database remains authoritative across processes and redeployments.
    last_access_token <- NULL
    access_check_busy <- FALSE
    observe({
      token <- login_token_RV()
      if (!valid_login(token) || is_authorized_admin(token)) {
        last_access_token <<- NULL
        return()
      }
      invalidateLater(120000, session)
      if (!identical(token, last_access_token)) {
        last_access_token <<- token
        return() # Admission already checked the database.
      }
      if (access_check_busy) return()
      access_check_busy <<- TRUE
      promises::then(authorize(token, function() NULL), function(allowed) {
        access_check_busy <<- FALSE
        NULL
      }, function(error) {
        access_check_busy <<- FALSE
        NULL
      })
      invisible(NULL)
    }, priority=200)
    start_remembered <- function() {
      if(closed || !database_ready() || !is.null(remembered)) return(invisible(NULL))
      if(exists("remember_login_session",mode="function"))remembered<<-remember_login_session(session,
      on_restore=function(token){
        if(closed || !database_ready()) return(promises::promise_resolve(FALSE))
        generation<<-generation+1L
        authorize(token, function() {
          session$userData$futmondo_user_id<-token[["userid"]]
          session$userData$startup_stage("loading_leagues")
          login_feedback_RV(list(kind="success",message="Session restored. Loading your leagues…"))
          login_token_RV(token)
          session$sendCustomMessage(session$ns("login_admitted"), list())
        })
      },
      on_status=function(kind,message,retry=NULL){remember_feedback(list(kind=kind,message=message));remember_retry(retry)},
      on_begin=function(){restore_checking(TRUE);login_pending_RV(TRUE);remember_feedback(NULL);remember_retry(NULL)
        session$userData$startup_stage("authenticating")
        session$sendCustomMessage(session$ns("login_state"),list(busy=TRUE,message="Restoring your session…"))
        login_feedback_RV(list(kind="success",message="Restoring your session…"))},
      on_end=function(){restore_checking(FALSE);login_pending_RV(FALSE);if(!valid_login(isolate(login_token_RV())))session$userData$startup_stage("signed_out")
        session$sendCustomMessage(session$ns("login_state"),list(busy=FALSE))},
      on_expire=function(){signed_out();remember_feedback(list(kind="error",message="Your remembered session expired after 7 days. Log in again."))})
      invisible(NULL)
    }
    check_database <- function() {
      if(closed || database_busy || database_ready()) return(invisible(NULL))
      database_busy <<- TRUE
      database_state("checking")
      session$sendCustomMessage(session$ns("database_state"), list(ready=FALSE))
      request <- tryCatch(database_probe(owner=database_owner), error=promises::promise_reject)
      finish <- function(ready=FALSE) {
        if(closed) return(invisible(NULL))
        database_busy <<- FALSE
        database_state(if(isTRUE(ready)) "ready" else "error")
        session$sendCustomMessage(session$ns("database_state"), list(ready=isTRUE(ready)))
        if(isTRUE(ready)) shiny::withReactiveDomain(session, start_remembered())
        invisible(NULL)
      }
      promises::then(request, function(ready) finish(identical(ready, TRUE)), function(error) finish())
      invisible(NULL) # Release the Shiny flush while the HTTP request is pending.
    }
    observeEvent(TRUE, check_database(), once=TRUE)
    observeEvent(input$database_retry, check_database())
    observeEvent(input$remember_retry,{
      if(closed || !database_ready()) return()
      if(!is.null(remembered)){
        action <- isolate(remember_retry())
        if(identical(action,"restore"))restore_checking(TRUE)
        remembered$retry(action)
      }
    })
    observeEvent(input$remember_result,{if(!is.null(remembered))remembered$result(input$remember_result)})
    observeEvent(input$logout_button, {
      signed_out()
      remember_feedback(NULL);remember_retry(NULL)
      if(!is.null(remembered))remembered$logout()
      updateTextInput(session, "user_name", value = "")
      updateTextInput(session, "password", value = "")
    })
    login_root<-session$rootScope() %||% session
    login_root$userData$disconnect_login<-function(){
      signed_out()
      if(!is.null(remembered))remembered$logout()
      updateTextInput(session,"password",value="")
    }
    observeEvent(input$login_button, {
      if(closed || !database_ready()) {
        session$sendCustomMessage(session$ns("login_state"),list(busy=FALSE))
        return()
      }
      if(isTRUE(login_pending_RV()) || isTRUE(restore_checking()) || valid_login(isolate(login_token_RV()))) return()
      access_notice(NULL)
      user_name <- trimws(input$user_name %||% "")
      secret <- input$password %||% ""
      updateTextInput(session,"password",value="")
      if(!nzchar(user_name)||!nzchar(secret)) {
        login_feedback_RV(list(kind="error",message="Enter your username and password to log in."))
        session$sendCustomMessage(session$ns("login_state"),list(busy=FALSE))
        return()
      }
      if(!is.null(remembered))remembered$cancel()
      generation <<- generation+1L
      attempt <- generation
      login_pending_RV(TRUE)
      session$userData$startup_stage("authenticating")
      login_feedback_RV(NULL)
      started <- Sys.time()
      request <- tryCatch(fm_async_login(user_name,secret,owner=session$token),
        error=function(e)promises::promise_reject(e))
      secret <- NULL
      finish <- function(token=NULL) {
        if(closed||!database_ready()||!identical(attempt,generation))return(invisible(NULL))
        resource_timing("authentication",started)
        login_pending_RV(FALSE)
        session$sendCustomMessage(session$ns("login_state"),list(busy=FALSE))
        if(valid_login(token)) {
          login_pending_RV(TRUE)
          session$sendCustomMessage(session$ns("login_state"),list(busy=TRUE,message="Checking app access…"))
          authorize(token, function() {
            login_pending_RV(FALSE)
            session$sendCustomMessage(session$ns("login_state"),list(busy=FALSE))
            session$userData$futmondo_user_id <- token[["userid"]]
            session$userData$startup_stage("loading_leagues")
            login_feedback_RV(list(kind="success",message="Signed in. Loading your leagues…"))
            login_token_RV(token)
            session$sendCustomMessage(session$ns("login_admitted"), list())
            remember_feedback(NULL);remember_retry(NULL)
            if(!is.null(remembered))remembered$login(token,isTRUE(isolate(input$remember_login)))
          })
        } else {
          session$userData$futmondo_user_id <- NULL
          session$userData$startup_stage("failed")
          login_feedback_RV(list(kind="error",message="Could not authenticate with LigaRadar. Check your username and password, then try again."))
          login_token_RV(NULL)
        }
        invisible(NULL)
      }
      promises::then(request,function(token)finish(token),function(error)finish())
      # Completion updates state separately; release this observer's flush now.
      invisible(NULL)
    })


    return(login_token_RV)
  })
}
