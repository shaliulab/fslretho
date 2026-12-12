# width of the title area (with the logos) and of the sidebar below it
SIDEBAR_WIDTH <- 320

#' Version of FSLRetho: the Version field of DESCRIPTION, the only place where it is written
#' @noRd
app_version <- function() as.character(utils::packageVersion("fslretho"))

#' URL of a file of the app (inst/www, served under fslretho/), with the version of the app as query (?v=3.17.2), so
#' that each release makes the browsers load it again instead of using a copy of an older version from their cache
#' @param path path in inst/www, e.g. "css/styles.css"
#' @noRd
fsl_asset <- function(path) paste0("fslretho/", path, "?v=", app_version())

#' Name of the app with its major version, e.g. FSLRetho v3
#' @noRd
app_title <- function() paste0("FSLRetho v", sub("\\..*", "", app_version()))

#' Git commit the app was built from (written to /etc/fslretho_commit by the Dockerfile)
#' @noRd
app_commit <- function() {
  path <- "/etc/fslretho_commit"
  commit <- if (file.exists(path)) trimws(readLines(path, n = 1, warn = FALSE)) else ""
  if (length(commit) == 0 || commit %in% c("", "unknown")) NA_character_ else commit
}

#' The version of the app. The commit it was built from is in the tooltip, and the version is linked to it
#' on GitHub (unless it was built with uncommitted changes, -dirty)
#' @noRd
version_label <- function(commit = app_commit()) {
  label <- paste0("v", app_version())
  if (is.na(commit)) return(tags$span(label, title = "Version of FSLRetho"))
  title <- sprintf("Version of FSLRetho (built from git commit %s)", commit)
  if (grepl("dirty", commit)) return(tags$span(label, title = title))
  tags$a(label, title = title, href = paste0("https://github.com/shaliulab/fslretho/commit/", commit), target = "_blank", rel = "noopener")
}

#' Title of the top bar: the FSLRetho, KU Leuven and VIB logos, then the name of the app
#' @noRd
header_title <- function() {
  tags$span(
    class = "fsl-title",
    tags$img(src = fsl_asset("static/icons/favicon.png"), alt = "FSLRetho", class = "fsl-logo"),
    tags$img(src = fsl_asset("static/logos/logo1.png"), alt = "KU Leuven", class = "fsl-logo"),
    tags$img(src = fsl_asset("static/logos/logo2.png"), alt = "VIB", class = "fsl-logo"),
    app_title()
  )
}

#' A dropdown menu in the top bar
#' @noRd
header_dropdown <- function(id, title, ...) {
  shinydashboardPlus::dropdownBlock(id = id, title = title, div(class = "fsl-dropdown", ...))
}

#' Button of the top bar that switches between the light and the dark theme (see my_javascript.js and styles.css).
#' The moon is shown in the light theme, the sun in the dark one. The choice is kept in the browser.
#' @noRd
theme_toggle <- function() {
  tags$button(
    id = "theme_toggle", type = "button", class = "btn btn-default fsl-theme-toggle",
    title = "Dark theme: switch it on", `aria-label` = "Dark theme", `aria-pressed` = "false",
    tags$span(class = "fsl-theme-dark-icon", icon("moon")),
    tags$span(class = "fsl-theme-light-icon", icon("sun"))
  )
}

get_header <- function() {
  shinydashboardPlus::dashboardHeader(
    title = header_title(), titleWidth = SIDEBAR_WIDTH,
    leftUi = tagList(
      header_dropdown("scoringInput", "Scoring parameters", scoringParamsUI("scoring")),
      header_dropdown("sleepBinningInput", "Sleep binning", binDataUI("sleepBin")),
      header_dropdown("boutBinningInput", "Bout binning", binDataUI("boutBin")),
      header_dropdown("downloadCenter", "Download datasets", downloadsUI("downloads")),
      header_dropdown("sessionsMenu", "Sessions", sessionsUI("sessions")),
      header_dropdown("accountMenu", "Account", accountUI("account"))
    ),
    tags$li(class = "dropdown fsl-header-item fsl-account-name", title = "Signed in as",
            uiOutput("account_name", inline = TRUE)),
    tags$li(class = "dropdown fsl-header-item", actionButton("reload", "", icon = icon("redo"), title = "Reload: nothing to reload yet (upload a metadata file, use my metadata library or open a session)")),
    tags$li(class = "dropdown fsl-header-item", theme_toggle()),
    # only for the admins (see admin_logs)
    tags$li(class = "dropdown fsl-header-item fsl-logs-item", logsUI("logs")),
    tags$li(class = "dropdown fsl-header-item", div(class = "fsl-dataset-name", textOutput("dataset_name", inline = TRUE))),
    tags$li(class = "dropdown fsl-header-item fsl-version", version_label())
  )
}

get_sidebar <- function() {
  shinydashboard::dashboardSidebar(
    width = SIDEBAR_WIDTH,
    shinydashboard::sidebarMenu(
      id = "tabs",
      shinydashboard::menuItem("Welcome", tabName = "welcome", icon = icon("home")),
      shinydashboard::menuItem("Load", tabName = "load", icon = icon("upload")),
      shinydashboard::menuItem("Snapshot viewer", tabName = "snapshot", icon = icon("file-video")),
      shinydashboard::menuItem("Raw", tabName = "raw", icon = icon("chart-line")),
      shinydashboard::menuItem("Premade", tabName = "premade", icon = icon("chart-bar")),
      shinydashboard::menuItem("Sleep analysis", tabName = "sleep", icon = icon("moon")),
      shinydashboard::menuItem("Bout analysis", tabName = "bout", icon = icon("moon")),
      shinydashboard::menuItem("Period analysis", tabName = "period", icon = icon("clock")),
      shinydashboard::menuItem("Download datasets", tabName = "downloads", icon = icon("download")),
      shinydashboard::menuItem("Reproducibility script", tabName = "reproducibility", icon = icon("code")),
      shinydashboard::menuItem("Help", tabName = "help", icon = icon("question-circle")),
      shinydashboard::menuItem("About", tabName = "about", icon = icon("info-circle"))
    )
  )
}

get_body <- function() {
  tab <- shinydashboard::tabItem
  shinydashboard::dashboardBody(
    shinybusy::add_busy_bar(color = "#FF0000"),
    tags$head(
      # icon shown next to the page title in browser tabs and bookmarks
      tags$link(rel = "icon", type = "image/x-icon", href = fsl_asset("static/icons/favicon.ico")),
      tags$link(rel = "icon", type = "image/png", sizes = "512x512", href = fsl_asset("static/icons/favicon.png")),
      tags$link(rel = "apple-touch-icon", sizes = "180x180", href = fsl_asset("static/icons/apple-touch-icon.png")),
      tags$link(rel = "stylesheet", type = "text/css", href = fsl_asset("css/styles.css")),
      tags$script(src = fsl_asset("js/my_javascript.js"))
    ),
    shinydashboard::tabItems(
      tab("welcome", welcomePageUI("welcome")),
      tab("load", loadDataUI("loadData")),
      tab("snapshot", snapshotViewerUI("snapshotViewer")),
      tab("raw", rawPlotsUI("rawPlots")),
      tab("premade", premadePlotsUI("premadePlots")),
      tab("sleep", esquisseModuleUI("sleepPlot"), flySummaryUI("sleepSummary"), sleepLatencyUI("sleepLatency")),
      tab("bout", esquisseModuleUI("boutPlot"), flySummaryUI(
        "boutSummary", "The duration is the mean of all the sleep bouts of the fly, each weighing the same: it does not depend on Bout binning."
      )),
      tab("period", periodAnalysisUI("periodAnalysis")),
      tab("downloads", downloadCardsUI("downloads")),
      tab("reproducibility", reproducibilityModuleUI("reproducibility")),
      tab("help", helpPageUI("help")),
      tab("about", aboutUI("about"))
    )
  )
}

#' The UI of fslretho
#' @noRd
ui <- function() {
  shinydashboardPlus::dashboardPage(
    skin = "black", title = app_title(),
    header = get_header(), sidebar = get_sidebar(), body = get_body()
  )
}
