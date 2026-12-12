DOCUMENTATION_URL <- "https://docs.google.com/document/d/1cClaDaiQHbexiEVFpVo7bN-09ZgYSw-WLSYToWYuZU4"

#' Link that opens in a new tab, so the user does not leave (and lose) the app
#' @noRd
external_link <- function(label, href) tags$a(label, href = href, target = "_blank", rel = "noopener")

welcomePageUI <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(
      width = 7,
      shinydashboard::box(
        width = NULL, title = "Welcome to FSLRetho", status = "primary", solidHeader = TRUE,
        tags$p("FSLRetho analyses the sleep and circadian rhythm of flies recorded with ethoscopes."),
        tags$ol(
          tags$li(tags$b("Load"), ": upload a metadata file describing your flies."),
          tags$li(tags$b("Sleep / Bout analysis"), ": plot the fraction of time asleep and the sleep bouts."),
          tags$li(tags$b("Period analysis"), ": compute periodograms and spectrograms."),
          tags$li(tags$b("Download datasets"), ": export any of the tables as .csv (also in the top bar).")
        ),
        tags$p(
          "New here? Read the ", actionLink(ns("go_help"), "Help"), " tab, which explains every step and parameter. ",
          "A longer guide is ", external_link("available online", DOCUMENTATION_URL), "."
        ),
        actionLink(ns("about"), "About", class = "pull-right")
      )
    ),
    column(
      width = 5,
      shinydashboard::box(
        width = NULL, title = "Tour of the application",
        # recorded with inst/tour/record_tour.js
        tags$video(src = fsl_asset("static/fslretho3-tour.mp4"), type = "video/mp4", controls = "controls", width = "100%")
      )
    )
  )
}

welcomePageServer <- function(id, parent_session) {
  moduleServer(
    id,
    function(input, output, session) {

      observeEvent(input$go_help, shinydashboard::updateTabItems(parent_session, "tabs", "help"))

      observeEvent(input$about, shinydashboard::updateTabItems(parent_session, "tabs", "about"))
    }
  )
}
