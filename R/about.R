#' About tab: credits and the versions of R and of every package the app uses

#' Commit pinned for each package installed from GitHub, from the Remotes field of fslretho's DESCRIPTION
#' @return named character: package -> "user/repo@commit"
#' @noRd
pinned_remotes <- function() {
  remotes <- tryCatch(utils::packageDescription("fslretho")$Remotes, error = function(e) NULL)
  if (is.null(remotes) || is.na(remotes)) return(character(0))
  remotes <- trimws(strsplit(remotes, ",")[[1]])
  remotes <- remotes[nzchar(remotes)]
  # short commits, as git shows them
  short <- sub("@([0-9a-f]{7})[0-9a-f]+$", "@\\1", remotes)
  stats::setNames(short, sub("@.*", "", sub(".*/", "", remotes)))
}

#' Versions of the packages used by the app
#'
#' The dependencies of fslretho (recursively: Depends, Imports and LinkingTo), and every other
#' package loaded in this R session.
#' @param pkg package whose dependencies are listed
#' @param db matrix of installed packages (utils::installed.packages)
#' @param loaded packages loaded in this R session
#' @return data.table with package, version, kind (direct: in the Imports of fslretho; indirect: needed by another package;
#' loaded: loaded, but not a dependency) and source (base R, CRAN or the GitHub repository and commit)
#' @noRd
dependency_versions <- function(pkg = "fslretho", db = utils::installed.packages(fields = "Repository"),
                                loaded = loadedNamespaces()) {
  db <- db[!duplicated(db[, "Package"]), , drop = FALSE]
  rownames(db) <- db[, "Package"]
  which <- c("Depends", "Imports", "LinkingTo")
  direct <- if (pkg %in% rownames(db)) tools::package_dependencies(pkg, db = db, which = which)[[1]] else character(0)
  all <- if (pkg %in% rownames(db)) tools::package_dependencies(pkg, db = db, which = which, recursive = TRUE)[[1]] else character(0)
  packages <- intersect(unique(c(direct, all, loaded)), rownames(db))
  packages <- setdiff(packages, pkg)
  if (length(packages) == 0) {
    return(data.table::data.table(package = character(0), version = character(0), kind = character(0), source = character(0)))
  }

  remotes <- pinned_remotes()
  field <- function(name) if (name %in% colnames(db)) unname(db[packages, name]) else rep(NA_character_, length(packages))
  priority <- field("Priority")
  repository <- field("Repository")
  source <- ifelse(
    packages %in% names(remotes), paste0("GitHub ", remotes[packages]),
    ifelse(!is.na(priority) & priority == "base", "base R",
      ifelse(!is.na(priority) & priority == "recommended", "R (recommended)",
        ifelse(!is.na(repository) & repository %in% c("CRAN", "RSPM"), "CRAN",
          ifelse(is.na(repository), "local", repository))))
  )
  out <- data.table::data.table(
    package = packages,
    version = field("Version"),
    kind = ifelse(packages %in% direct, "direct", ifelse(packages %in% all, "indirect", "loaded")),
    source = source
  )
  out[order(match(kind, c("direct", "indirect", "loaded")), tolower(package))]
}

#' Credits of the application
#' @noRd
about_credits <- function() {
  tagList(
    tags$p(
      "Developed at the Sha Liu Lab, KU Leuven-VIB Center for Brain and Disease Research, Leuven, Belgium. ",
      external_link(tagList(icon("github"), "antortjim"), "https://github.com/antortjim")
    ),
    tags$b("Built with"),
    tags$ul(
      tags$li(external_link("shiny", "https://shiny.posit.co/"), "for the application,"),
      tags$li(external_link("esquisse", "https://dreamrs.github.io/esquisse/"), "for the graphical interface to ggplot2,"),
      tags$li(
        external_link("shinydashboard", "https://rstudio.github.io/shinydashboard/"), "and",
        external_link("shinydashboardPlus", "https://rinterface.github.io/shinydashboardPlus/"), "for the layout,"
      ),
      tags$li(
        external_link("data.table", "https://rdatatable.gitlab.io/data.table/"), "and",
        external_link("dplyr", "https://dplyr.tidyverse.org/"), "for data manipulation,"
      ),
      tags$li(
        "the ", external_link("rethomics", "https://rethomics.github.io/"), " packages ",
        external_link("behavr", "https://github.com/rethomics/behavr"), ", ",
        external_link("scopr", "https://github.com/rethomics/scopr"), ", ",
        external_link("sleepr", "https://github.com/rethomics/sleepr"), ", ",
        external_link("damr", "https://github.com/rethomics/damr"), ", ",
        external_link("ggetho", "https://github.com/rethomics/ggetho"), " and ",
        external_link("zeitgebr", "https://github.com/rethomics/zeitgebr"),
        ", with the changes kept at ", external_link("github.com/shaliulab", "https://github.com/shaliulab"), "."
      )
    )
  )
}

aboutUI <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(
      width = 5,
      shinydashboard::box(width = NULL, title = "About FSLRetho", status = "primary", solidHeader = TRUE, about_credits()),
      shinydashboard::box(width = NULL, title = "Versions", uiOutput(ns("versions")))
    ),
    column(
      width = 7,
      shinydashboard::box(
        width = NULL, title = "R packages",
        helpText(
          "direct: imported by FSLRetho; indirect: needed by another package; loaded: used in this R session, ",
          "but not a dependency of FSLRetho."
        ),
        tableOutput(ns("packages"))
      )
    )
  )
}

aboutServer <- function(id) {
  moduleServer(
    id,
    function(input, output, session) {

      output$versions <- renderUI({
        commit <- app_commit()
        rows <- list(
          list("FSLRetho", paste0(as.character(utils::packageVersion("fslretho")), if (!is.na(commit)) paste0(" (commit ", commit, ")"))),
          list("R", R.version.string),
          list("Platform", R.version$platform),
          list("Operating system", utils::sessionInfo()$running)
        )
        help_table(rows)
      })

      # the packages loaded change little during a session: computed when the tab is first shown
      output$packages <- renderTable(dependency_versions(), striped = TRUE, hover = TRUE, spacing = "xs")
    }
  )
}
