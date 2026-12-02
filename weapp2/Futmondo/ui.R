# Every page owns one information panel, including pages without a former title.
fm_information_tab <- function(tabName, ...) {
  pages <- fm_navigation_pages(TRUE)
  titles <- c(login = "Home", setNames(pages$label, pages$tab))
  content <- fm_info_page_UI(unname(titles[[tabName]]),...)
  if(tabName%in%archive_pages)content <- conditionalPanel("!output.period_archive_open",content)
  tab <- shinydashboard::tabItem(tabName=tabName,content)
  if (tabName %in% pages$tab[pages$parent == "games"]) tab$attribs$`data-fm-game` <- tabName
  tab
}

fm_theme_control <- tags$div(class = "fm-theme-control",
    tags$button(id = "fm-theme-toggle", type = "button", class = "btn fm-theme-button",
      `aria-label` = "Color theme: System", `data-fm-aria-label` = "theme.system", title = "Color theme: System",
      `aria-expanded` = "false", `aria-controls` = "fm-theme-options", icon("desktop")),
    tags$div(id = "fm-theme-options", class = "fm-theme-options", hidden = "hidden",
      role = "group", `aria-label` = "Theme options", `data-fm-aria-label` = "theme.options",
      tags$button(type = "button", class = "btn fm-theme-button", `data-theme` = "system",
        `aria-label` = "Follow system", `data-fm-aria-label` = "theme.follow", title = "Follow system", `aria-pressed` = "true", icon("desktop")),
      tags$button(type = "button", class = "btn fm-theme-button", `data-theme` = "light",
        `aria-label` = "Light", `data-fm-aria-label` = "theme.light", title = "Light", `aria-pressed` = "false", icon("sun")),
      tags$button(type = "button", class = "btn fm-theme-button", `data-theme` = "dark",
        `aria-label` = "Dark", `data-fm-aria-label` = "theme.dark", title = "Dark", `aria-pressed` = "false", icon("moon"))))

header <- shinydashboardPlus::dashboardHeader(
  title = tags$span(class = "fm-header-brand",
    actionLink("open_welcome", "LigaRadar", class = "fm-header-title",
      `aria-label` = "LigaRadar — Welcome", `data-fm-aria-label` = "home.brand_welcome"),
    uiOutput("notification_bell",inline=TRUE), fm_language_selector())
)
body <- shinydashboard::dashboardBody(
  # Add custom CSS here
  shiny::tags$head(
    shiny::tags$link(rel = "icon", type = "image/x-icon", sizes = "16x16 32x32 48x48",
      href = "favicon.ico?v=20261123"),
    shiny::tags$link(rel = "icon", type = "image/svg+xml", sizes = "any",
      href = "favicon.svg?v=20261123"),
    shiny::tags$style(shiny::HTML(fm_theme_css())),
    # Embed the current stylesheet: cached legacy CSS must not restore white surfaces.
    shiny::includeCSS("www/custom_style.css"),
    fm_language_assets(),
    shiny::includeScript("www/theme-switch.js"),
    shiny::includeCSS("www/loading-visual.css"),
    shiny::includeScript("www/loading-visual.js"),
    shiny::includeCSS("www/disconnect.css"),
    shiny::includeScript("www/disconnect.js"),
    shiny::includeScript("www/worker-state.js"),
    shiny::includeScript("www/info-disclosures.js"),
    shiny::includeCSS("www/home.css"),
    shiny::includeScript("www/home.js"),
    shiny::tags$style(shiny::HTML("
        .ReactTable .rt-thead {
          z-index: 1;
        }
      "))
  ),
  tags$dialog(id = "fm-disconnect", `aria-labelledby` = "fm-disconnect-title",
    `aria-describedby` = "fm-disconnect-description",
    tags$div(class = "fm-disconnect-visual", `aria-hidden` = "true", fm_pitch_radar(sweep = TRUE)),
    tags$h2(id = "fm-disconnect-title", fm_msg("ui.connection_lost")),
    tags$p(id = "fm-disconnect-description", fm_msg("ui.refresh_the_page_to_reconnect_to_ligaradar")),
    tags$button(type = "button", id = "fm-disconnect-refresh", autofocus = "autofocus",
      fm_msg("ui.refresh_page"))
  ),
  # The server owns page visibility; keep account finances above page notices.
  uiOutput("account_finance_summary",class="fm-summary-output"),
  uiOutput("startup_status"),
  uiOutput("page_preference_status"),
  uiOutput("timezone_preference_status"),
  # Saved-access feedback must remain visible after navigation away from Welcome.
  uiOutput(shiny::NS("login", "remember_feedback")),
  uiOutput("background_sync"),
  uiOutput("worker_status"),
  uiOutput("clause_results"),
  uiOutput("period_selector"),
  uiOutput("period_archive"),
  shinydashboard::tabItems(
    fm_information_tab(
      tabName = "login",
      login_UI("login"),
      tags$section(class = "fm-home", `aria-label` = "League home", `data-fm-aria-label` = "home.label",
        tags$div(class = "fm-home-top",
          tags$div(class = "fm-home-heading", tags$h1(tabindex = "-1", fm_msg("ui.home")),
            textOutput("home_team", inline = TRUE)),
          selectInput("selected_league", fm_msg("ui.league"), choices = character())),
        uiOutput("league_preference_status"),
        tags$section(class = "fm-home-overview", `aria-label` = "League overview", `data-fm-aria-label` = "home.overview",
          tags$div(tags$span(class = "fm-home-caption", icon("calendar-days"), fm_msg("ui.round_schedule")),
            tags$div(id = "home_round", class = "shiny-html-output fm-summary-output", fm_msg("ui.loading"))),
          tags$div(tags$span(class = "fm-home-caption", icon("wallet"), fm_msg("ui.balance")),
            tags$div(id = "home_balance", class = "shiny-html-output fm-summary-output", fm_msg("ui.loading"))),
          tags$div(tags$span(class = "fm-home-caption", icon("users"), fm_msg("ui.squad_size")),
            tags$div(id = "home_squad", class = "shiny-html-output fm-summary-output", fm_msg("ui.loading")),
            uiOutput("home_scheduled_buyouts"))),
        uiOutput("home_continue"),
        uiOutput("home_destinations"),
        tags$details(class = "fm-home-settings", tags$summary(icon("gear"), fm_msg("ui.account_settings")),
          uiOutput("timezone_settings"), uiOutput("worker_settings"), login_account_UI("login"))
      )
    ),
    fm_information_tab(tabName="notifications", notifications_UI("notifications")),
    fm_information_tab(
      tabName = "today",
      today_UI(id = "today")
    ),
    fm_information_tab(tabName = "league_transfers", league_transfers_UI("league_transfers")),
    fm_information_tab(tabName = "games", uiOutput("game_destinations")),
    fm_information_tab(tabName = "stats_round", stat_round_UI("stats_round")),
    fm_information_tab(tabName = "duels", duels_UI("duels")),
    fm_information_tab(tabName = "picks", picks_UI("picks")),
    # Legacy lineup links are redirected to the combined page by the server.
    tabItem(tabName = "lineup"),
    fm_information_tab(
      tabName = "yourteam",
      fluidRow(
        column(
          12,
          div(
            style = "overflow-x: auto;", # Allow horizontal scrolling
            players_in_teams_UI(id = "players_in_teams")
          )
        )
      )
    ),
    fm_information_tab(
      tabName = "players_in_championship",
      players_in_championship_UI(id = "players_in_championship")
    ),
    fm_information_tab(
      tabName = "rivals",
      rivals_UI(id = "rivals")
    ),
    fm_information_tab(
      tabName = "plots",
      plots_UI(id = "plots")
    ),
    fm_information_tab(
      tabName = "classification",
      lineup_standings_UI()
    ),
    fm_information_tab(
      tabName = "round_mvps", heading = fm_msg("awards.page_title"),
      round_mvps_UI(id = "round_mvps")
    ),
    fm_information_tab(
      tabName = "admin",
      admin_UI(id = "admin")
    )
  ),
  tags$div(class = "fm-page-actions", role = "group", `aria-label` = "Page actions", `data-fm-aria-label` = "home.actions",
    tags$div(id = "league-refresh-status", role = "status", `aria-atomic` = "true"),
    tags$button(type = "button", class = "btn fm-home-return", `data-fm-page` = "login",
      icon("house"), fm_msg("ui.home")),
    tags$button(type = "button", class = "btn fm-games-return", `data-fm-page` = "games",
      icon("gamepad"), fm_msg("home.games")),
    actionButton("refresh_all", fm_msg("ui.refresh"), icon = icon("rotate"),
      title = "Refresh data for this page",
      `aria-label` = "Refresh data for this page", `data-fm-aria-label` = "home.refresh")
  )
)

fm_static_labels(shinydashboardPlus::dashboardPage(
  title = "LigaRadar",
  preloader = list(html = tags$div(class = "fm-loading-launch",
    fm_loading_visual("fm-launch-visual"),
    tags$div(class = "fm-loading-brand", "LigaRadar"),
    tags$p(class = "fm-loading-caption", role = "status", `aria-live` = "polite", fm_msg("ui.loading"))),
    color = fm_theme_tokens()$bg),
  header,
  shinydashboardPlus::dashboardSidebar(
    width = 180, # pixels; keeps navigation labels readable without changing mobile navigation
    shinydashboard::sidebarMenuOutput(outputId = "menu"),
    fm_theme_control
  ),
  body
))
