#' Snapshot viewer: the pictures (IMG_SNAPSHOTS) the ethoscope takes during the experiment
#'
#' The snapshots are extracted, annotated with their date and time, and turned into
#' videos by the ethoscope-imager python script. It writes its output next to the .db file,
#' so the .db file is linked into a writable folder (folders$snapshots in the configuration)
#' and the result folder can stay read-only.

# Recordings with more snapshots than this are browsed in blocks
SNAPSHOT_MAX_IDS <- 10
# Length of a block of snapshots, in seconds
SNAPSHOT_BLOCK_SIZE <- 600

# ROIs whose animals the stimulators manipulate (_roi_to_channel in the ethoscope code,
# github.com/shaliulab/ethoscope). Every sleep depriver / optogenetic / state stimulator of
# the lab derives from SleepDepStimulator or RobustSleepDepriver and uses these ROIs;
# DefaultStimulator does nothing.
STIMULATED_ROIS <- c(1, 3, 5, 7, 9, 12, 14, 16, 18, 20)
NO_STIMULATION <- c("DefaultStimulator")

#' Stimulator of a recording and the ROIs it manipulates
#' @return list with class (e.g. RobustSleepDepriver), rois (integer) and date_range (numeric
#' start / end pairs in seconds since epoch, GMT; empty if there is no SD schedule)
#' @noRd
recording_stimulation <- function(dbfile) {
  metadata <- scopr::get_metadata(dbfile)
  interactor <- metadata$selected_options$interactor
  class <- if (is.null(interactor$class)) "DefaultStimulator" else sub(".*\\.", "", as.character(interactor$class))
  date_range <- scopr:::parse_date_range(interactor$kwargs$date_range)
  list(
    class = class,
    rois = if (class %in% NO_STIMULATION) integer(0) else STIMULATED_ROIS,
    date_range = if (all(date_range == -1)) numeric(0) else date_range,
    start = as.numeric(metadata$date_time),
    frame_height = as.numeric(metadata$frame_height),
    frame_width = as.numeric(metadata$frame_width)
  )
}

#' Is the SD running at a given time (seconds since epoch, GMT)?
#' @noRd
sd_active <- function(stimulation, time) {
  r <- stimulation$date_range
  if (length(r) < 2) return(FALSE)
  any(time >= r[seq(1, length(r), 2)] & time <= r[seq(2, length(r), 2)])
}

#' The ROI rectangles of a recording
#' @noRd
read_roi_map <- function(dbfile) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), dbfile, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(con))
  data.table::as.data.table(RSQLite::dbGetQuery(con, "SELECT roi_value, x, y, w, h FROM ROI_MAP"))
}

#' A snapshot with the ROIs drawn on top: white, or blue for the manipulated ROIs while the SD runs
#' @param file extracted snapshot, named <id>_<t in ms>.jpg; the date banner is above the frame
#' @param show "all"; "sd" to black out the ROIs that are not manipulated by the stimulator; "no_sd" to
#' black out the manipulated ones
#' @param flies flies at the time of the snapshot (see flies_at), drawn as circles coloured by their column state (asleep,
#'   awake or unknown), with a legend; NULL: none (Show flies off)
#' @param tips NULL, or what the panel under the snapshot says of each ROI when hovered: list named by ROI of
#'   fly_snapshot_tip (Show metadata on hover)
#' @noRd
snapshot_with_rois <- function(file, roi_map, stimulation, show = "all", flies = NULL, tips = NULL) {
  dims <- jpeg_size(file)
  banner <- max(0, dims[2] - stimulation$frame_height)
  t_ms <- as.numeric(strsplit(tools::file_path_sans_ext(basename(file)), "_")[[1]][2])
  sd_on <- sd_active(stimulation, stimulation$start + t_ms / 1000)

  rects <- lapply(seq_len(nrow(roi_map)), function(i) {
    r <- roi_map[i]
    stimulated <- r$roi_value %in% stimulation$rois
    if ((show == "sd" && !stimulated) || (show == "no_sd" && stimulated)) {
      return(tags$rect(x = r$x, y = r$y + banner, width = r$w, height = r$h, fill = "black"))
    }
    blue <- sd_on && stimulated
    tags$rect(
      x = r$x, y = r$y + banner, width = r$w, height = r$h, fill = "none",
      stroke = if (blue) "#1e90ff" else "white", `stroke-width` = if (blue) 4 else 2,
      tags$title(sprintf("ROI %s", r$roi_value))
    )
  })
  image <- paste0("data:image/jpeg;base64,", jsonlite::base64_enc(readBin(file, "raw", file.info(file)$size)))
  # the flies of the ROIs blacked out are not drawn either, nor hovered
  hidden <- if (show == "sd") !roi_map$roi_value %in% stimulation$rois else if (show == "no_sd") roi_map$roi_value %in% stimulation$rois else rep(FALSE, nrow(roi_map))
  visible <- as.character(roi_map$roi_value[!hidden])
  circles <- NULL
  if (!is.null(flies) && nrow(flies) > 0) circles <- fly_circles(flies[as.character(flies$roi) %in% visible], banner)
  # Show metadata on hover: each visible ROI is a hover target, and the panel right under the snapshot shows it
  hover <- info <- NULL
  if (!is.null(tips)) {
    hover <- roi_hover_areas(roi_map[!hidden], banner)
    info <- fly_info_panel(tips[intersect(names(tips), visible)])
  }
  legend <- if (!is.null(flies)) fly_state_legend()

  div(
    class = "fsl-shot",
    div(
      class = "fsl-shot-frame", style = "position: relative;",
      tags$img(src = image, style = "width: 100%; display: block;"),
      tags$svg(
        xmlns = "http://www.w3.org/2000/svg", viewBox = sprintf("0 0 %d %d", dims[1], dims[2]),
        style = "position: absolute; top: 0; left: 0; width: 100%; height: 100%;",
        rects,
        circles,
        hover
      )
    ),
    legend,
    info,
    tags$p(
      tags$small(
        sprintf("Stimulator: %s. ", stimulation$class),
        if (length(stimulation$rois) > 0) sprintf("Manipulated ROIs: %s. ", paste(stimulation$rois, collapse = ", ")) else "No ROI is manipulated. ",
        if (length(stimulation$date_range) == 0) "No SD schedule."
        else if (sd_on) tags$b(style = "color: #1e90ff;", "SD active at this time.")
        else "SD not active at this time."
      )
    )
  )
}

#' Width and height of a jpeg, read from its header
#' @param file path to a jpeg file, or the jpeg itself (raw vector)
#' @noRd
jpeg_size <- function(file) {
  bytes <- if (is.raw(file)) file[seq_len(min(length(file), 65536))] else readBin(file, "raw", min(file.info(file)$size, 65536))
  i <- 3
  while (i < length(bytes) - 8) {
    if (bytes[i] != as.raw(0xFF)) { i <- i + 1; next }
    marker <- as.integer(bytes[i + 1])
    len <- as.integer(bytes[i + 2]) * 256 + as.integer(bytes[i + 3])
    if (marker %in% c(0xC0:0xC3, 0xC5:0xC7, 0xC9:0xCB, 0xCD:0xCF)) {
      h <- as.integer(bytes[i + 5]) * 256 + as.integer(bytes[i + 6])
      w <- as.integer(bytes[i + 7]) * 256 + as.integer(bytes[i + 8])
      return(c(w, h))
    }
    i <- i + 2 + len
  }
  stop("cannot read the size of ", if (is.raw(file)) "the snapshot" else basename(file))
}

#' Folder where the snapshots of a .db file are extracted
#' @noRd
snapshot_workspace <- function(dbfile) {
  root <- fslretho_conf()$folders$snapshots$path
  # e.g. <root>/ETHOSCOPE_008/2026-11-05_19-25-25/
  folder <- file.path(root, basename(dirname(dirname(dbfile))), basename(dirname(dbfile)))
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  link <- file.path(folder, basename(dbfile))
  if (!file.exists(link)) file.symlink(dbfile, link)
  link
}

#' Run ethoscope-imager on a .db file
#' @param ids snapshot ids (IMG_SNAPSHOTS.id) to extract
#' @param video if TRUE, make a video of the (already extracted) snapshots with these ids
#' @return paths of the files produced (.jpg or .mp4)
#' @noRd
ethoscope_imager <- function(dbfile, ids, video = FALSE, fps = 10) {
  conf <- fslretho_conf()
  link <- snapshot_workspace(dbfile)
  if (video) {
    # the video is named after the link: a link with a unique name keeps the videos of
    # different users (made at the same time from the same recording) apart
    unique_link <- file.path(dirname(link), paste0(basename(tempfile("video")), "_", basename(link)))
    file.symlink(dbfile, unique_link)
    on.exit(unlink(unique_link), add = TRUE)
    link <- unique_link
  }
  args <- c(conf$dependencies$ethoscope_imager, "--path", link, "--id", ids)
  if (video) args <- c(args, "--video", "--fps", fps)
  out <- suppressWarnings(system2(conf$binaries$python, shQuote(args), stdout = TRUE, stderr = FALSE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) stop("ethoscope-imager failed (exit status ", status, ")")
  files <- out[grepl("\\.(jpg|mp4)$", out) & file.exists(out)]
  if (length(files) == 0) stop("ethoscope-imager did not produce any file")
  sort(files)
}

#' The snapshots stored in a .db file (without the images)
#' @return data.table with id, t (ms since the recording started) and datetime
#' @noRd
list_snapshots <- function(dbfile) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), dbfile, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(con))
  shots <- data.table::as.data.table(RSQLite::dbGetQuery(con, "SELECT id, t FROM IMG_SNAPSHOTS ORDER BY t"))
  start <- as.numeric(scopr::get_metadata(dbfile)$date_time)
  shots[, datetime := as.POSIXct(start + t / 1000, origin = "1970-01-01", tz = "GMT")]
  shots
}

#' The snapshot closest in time to a time in the data of a fly
#' @param t time in seconds since ZT0, as in the loaded data
#' @param reference_hour reference hour (ZT0) of the fly
#' @param shift see snapshot_offset
#' @return one row of list_snapshots
#' @noRd
closest_snapshot <- function(dbfile, t, reference_hour, shift = 0) {
  nearest_snapshot(list_snapshots(dbfile), t, snapshot_offset(dbfile, reference_hour, shift))
}

#' Seconds to add to the time since a recording started to get the time since ZT0 of a fly
#' @param shift seconds subtracted from the times of the fly to align it on the SD (see sd_shift_seconds)
#' @noRd
snapshot_offset <- function(dbfile, reference_hour, shift = 0) {
  start <- as.POSIXct(as.numeric(scopr::get_metadata(dbfile)$date_time), origin = "1970-01-01", tz = "GMT")
  # scopr: t since ZT0 = t since the recording started + ms_after_ref / 1000
  scopr::get_ms_after_ref(list(date_time = start), reference_hour) / 1000 - shift
}

#' The snapshot closest to a time
#' @param shots snapshots of a recording (see list_snapshots)
#' @param t time in seconds since ZT0
#' @param offset see snapshot_offset
#' @return one row of shots
#' @noRd
nearest_snapshot <- function(shots, t, offset) {
  # computed outside shots[...]: inside it, t would be the column of the snapshots
  target_ms <- (t - offset) * 1000
  shots[which.min(abs(shots$t - target_ms))]
}

#' The jpeg of one snapshot, read from the .db file (no date banner, unlike the extracted ones)
#' @return raw vector
#' @noRd
read_snapshot <- function(dbfile, id) {
  con <- RSQLite::dbConnect(RSQLite::SQLite(), dbfile, flags = RSQLite::SQLITE_RO)
  on.exit(RSQLite::dbDisconnect(con))
  res <- RSQLite::dbGetQuery(con, "SELECT img FROM IMG_SNAPSHOTS WHERE id = ?", params = list(as.integer(id)))
  if (nrow(res) == 0) stop("snapshot ", id, " is not in the recording")
  res$img[[1]]
}

#' Small preview of a snapshot, with the ROI of the fly outlined
#' @param img jpeg (raw vector) as read by read_snapshot
#' @param roi one row of read_roi_map (the ROI of the fly), or NULL
#' @param crop if TRUE (and roi is given), show only the ROI and a margin around it
#' @param width width of the preview in pixels
#' @param caption text below the picture
#' @noRd
snapshot_preview <- function(img, roi = NULL, crop = FALSE, width = 320, caption = NULL) {
  dims <- jpeg_size(img)
  src <- paste0("data:image/jpeg;base64,", jsonlite::base64_enc(img))
  has_roi <- !is.null(roi) && nrow(roi) == 1
  # the visible part of the frame: x0, y0, width, height
  box <- c(0, 0, dims)
  if (crop && has_roi) {
    margin <- roi$h
    x0 <- max(0, roi$x - margin)
    y0 <- max(0, roi$y - margin)
    box <- c(x0, y0, min(dims[1], roi$x + roi$w + margin) - x0, min(dims[2], roi$y + roi$h + margin) - y0)
  }
  scale <- width / box[3]
  div(
    div(
      style = sprintf("position: relative; overflow: hidden; width: %dpx; height: %dpx;", width, round(box[4] * scale)),
      tags$img(
        src = src,
        style = sprintf("position: absolute; left: %.1fpx; top: %.1fpx; width: %.1fpx; max-width: none;",
                        -box[1] * scale, -box[2] * scale, dims[1] * scale)
      ),
      if (has_roi) tags$svg(
        xmlns = "http://www.w3.org/2000/svg", viewBox = paste(box, collapse = " "),
        style = "position: absolute; top: 0; left: 0; width: 100%; height: 100%;",
        tags$rect(x = roi$x, y = roi$y, width = roi$w, height = roi$h, fill = "none",
                  stroke = "#ffd700", `stroke-width` = 2 / scale)
      )
    ),
    if (!is.null(caption)) div(class = "fsl-snapshot-tip-caption", caption)
  )
}

#' Group snapshots in blocks of SNAPSHOT_BLOCK_SIZE seconds (one block per snapshot if there are few)
#' @return the snapshots with a block column: the id of the first snapshot of the block
#' @noRd
snapshot_blocks <- function(shots) {
  shots <- data.table::copy(shots)
  if (nrow(shots) <= SNAPSHOT_MAX_IDS) {
    shots[, block := id]
  } else {
    shots[, block := id[1], by = .(floor(t / 1000 / SNAPSHOT_BLOCK_SIZE))]
  }
  shots
}

#' Choices of the snapshot selector: block start id -> label with the date and time
#' @noRd
snapshot_choices <- function(blocks) {
  b <- blocks[, .(from = min(datetime), n = .N), by = block]
  choices <- as.character(b$block)
  names(choices) <- sprintf(
    "%s%s", format(b$from, "%Y-%m-%d %H:%M"),
    ifelse(b$n > 1, sprintf(" (%d shots)", b$n), "")
  )
  choices
}

#' Blocks with snapshots during the SD (plus one block before and after it)
#' @noRd
sd_blocks <- function(dbfile, blocks) {
  metadata <- scopr::get_metadata(dbfile)
  date_range <- scopr:::parse_date_range(metadata$selected_options$interactor$kwargs$date_range)
  if (all(date_range == -1)) stop("this recording has no SD schedule")
  t_range <- (date_range[1:2] - as.numeric(metadata$date_time)) * 1000
  margin <- SNAPSHOT_BLOCK_SIZE * 1000
  unique(blocks[t > t_range[1] - margin & t < t_range[2] + margin, block])
}

snapshotViewerUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        width = 4,
        shinydashboard::box(
          width = NULL, title = "Recording", status = "primary", solidHeader = TRUE,
          uiOutput(ns("dbfile_ui")),
          tableOutput(ns("summary"))
        ),
        shinydashboard::box(
          width = NULL, title = "Video",
          numericInput(ns("fps"), label = "Video frames per second", value = 10, min = 1, max = 30),
          downloadButton(ns("video"), "Make .mp4 video of the selected snapshots")
        ),
        # the buttons go above the selected snapshots: with many of them the box grows long
        shinydashboard::box(
          width = NULL, title = "Snapshots to extract",
          div(
            class = "fsl-inline-buttons", style = "margin-top: 0;",
            actionButton(ns("all"), "All snapshots"),
            actionButton(ns("sd"), "SD only"),
            actionButton(ns("clear"), "Clear")
          ),
          actionButton(ns("extract"), "Extract and show", icon = icon("images"), class = "btn-primary"),
          tags$br(), tags$br(),
          selectizeInput(ns("blocks"), label = NULL, choices = NULL, multiple = TRUE, width = "100%",
                         options = list(placeholder = "Choose snapshots, or use the buttons above"))
        )
      ),
      column(
        width = 8,
        shinydashboard::box(
          width = NULL,
          radioButtons(ns("show_rois"), "Show", inline = TRUE, choices = c(
            "All flies" = "all", "Only flies under SD" = "sd", "Only flies not under SD" = "no_sd"
          )),
          # 3.17.0: the flies tracked at the time of the snapshot, and their metadata on hover
          div(
            class = "fsl-shot-switches",
            shinyWidgets::materialSwitch(ns("show_flies"), label = "Show flies", value = FALSE, status = "primary", right = TRUE),
            shinyWidgets::materialSwitch(ns("show_metadata"), label = "Show metadata on hover", value = FALSE,
                                         status = "primary", right = TRUE),
            tags$span(
              class = "fsl-help-tip", icon("question-circle"), tabindex = "0",
              title = paste(
                "Show flies: a circle around each fly tracked at the time of the snapshot (the row of its ROI with that exact time),",
                "sky blue if the loaded fly is asleep then, orange if awake, grey and dashed if unknown (not loaded, or no data at",
                "that time). An ROI without a row at that time gets no circle.",
                "Show metadata on hover (with Show flies on): hover anywhere in an ROI; the panel under the snapshot shows whether its",
                "fly is asleep, its position and time and the metadata of the loaded fly of that ROI; \"not loaded\" if none is."
              )
            )
          ),
          uiOutput(ns("index_ui")),
          uiOutput(ns("snapshot")),
          helpText("ROIs are drawn in white; the ROIs manipulated by the stimulator turn blue while the SD schedule is active.",
                   "With Show flies, the flies tracked at the time of the snapshot are circled: sky blue asleep, orange awake, grey unknown.")
        )
      )
    )
  )
}

#' @param input_rv the loaded dataset: its .db files are offered
#' @param request reactiveVal set by the Raw tab to show the snapshot closest to a time:
#' list(dbfile, t (seconds since ZT0), reference_hour, shift (see snapshot_offset))
#' @noRd
snapshotViewerServer <- function(id, input_rv, request = reactiveVal(NULL)) {
  moduleServer(
    id,
    function(input, output, session) {

      extracted <- reactiveVal(NULL)
      pending <- reactiveVal(NULL)

      # show the snapshot requested from the Raw tab, once its recording is selected
      show_requested <- function() {
        r <- pending()
        pending(NULL)
        safely(context = "finding the closest snapshot", {
          shot <- closest_snapshot(r$dbfile, r$t, r$reference_hour, r$shift %||% 0)
          updateSelectizeInput(session, "blocks", selected = as.character(blocks()[id == shot$id, block]))
          showNotification(sprintf("Snapshot of %s GMT, the closest to ZT %.2f h", format(shot$datetime, "%Y-%m-%d %H:%M"), r$t / 3600), type = "message")
          in_background("ethoscope_imager", list(dbfile = r$dbfile, ids = shot$id), context = "extracting the snapshot", on_done = extracted,
                        cancellable = TRUE)
        })
      }
      observeEvent(request(), {
        pending(request())
        if (identical(input$dbfile, request()$dbfile)) show_requested()
        else updateSelectizeInput(session, "dbfile", selected = request()$dbfile)
      })
      observeEvent(input$dbfile, {
        r <- pending()
        if (!is.null(r) && !identical(input$dbfile, r$dbfile)) updateSelectizeInput(session, "dbfile", selected = r$dbfile)
      })

      output$dbfile_ui <- renderUI({
        meta <- behavr::meta(req(input_rv$data))
        validate(need(!is_dam_dataset(input_rv$data), "Snapshots are only taken by ethoscopes: the loaded data comes from DAM monitors."))
        meta <- unique(meta[, .(machine_name, datetime, path = as.character(unlist(file_info)))], by = "path")
        choices <- meta$path
        names(choices) <- paste(meta$machine_name, meta$datetime)
        selectizeInput(session$ns("dbfile"), "Recording (.db file)", choices = choices, width = "100%")
      })

      blocks <- reactive({
        dbfile <- req(input$dbfile)
        shots <- safely(context = "reading the snapshots", list_snapshots(dbfile))
        validate(need(!is.null(shots) && nrow(shots) > 0, "This recording has no snapshots"))
        snapshot_blocks(shots)
      })

      observeEvent(blocks(), {
        extracted(NULL)
        updateSelectizeInput(session, "blocks", choices = snapshot_choices(blocks()), selected = character(0))
        if (!is.null(pending()) && identical(pending()$dbfile, input$dbfile)) show_requested()
      })

      outputOptions(output, "dbfile_ui", suspendWhenHidden = FALSE)

      stimulation <- reactive(recording_stimulation(req(input$dbfile)))
      roi_map <- reactive(read_roi_map(req(input$dbfile)))

      output$summary <- renderTable({
        b <- blocks()
        s <- stimulation()
        r <- s$date_range
        data.frame(
          Item = c("Snapshots", "From", "To", "Stimulator", "SD schedule"),
          Value = c(
            nrow(b), format(min(b$datetime), "%Y-%m-%d %H:%M"), format(max(b$datetime), "%Y-%m-%d %H:%M"), s$class,
            if (length(r) < 2) "none" else paste(format(as.POSIXct(r, origin = "1970-01-01", tz = "GMT"), "%Y-%m-%d %H:%M"), collapse = " > ")
          )
        )
      }, colnames = FALSE)

      observeEvent(input$all, updateSelectizeInput(session, "blocks", selected = unique(as.character(blocks()$block))))
      observeEvent(input$clear, updateSelectizeInput(session, "blocks", selected = character(0)))
      observeEvent(input$sd, {
        metadata <- scopr::get_metadata(req(input$dbfile))
        if (!nzchar(trimws(paste(metadata$selected_options$interactor$kwargs$date_range, collapse = "")))) {
          showNotification("This recording has no SD schedule", type = "warning")
          return()
        }
        safely(context = "selecting the SD snapshots", {
          selected <- sd_blocks(input$dbfile, blocks())
          if (length(selected) == 0) showNotification("No snapshots were taken during the SD", type = "warning")
          updateSelectizeInput(session, "blocks", selected = as.character(selected))
        })
      })

      selected_ids <- function() {
        ids <- blocks()[as.character(block) %in% input$blocks, id]
        if (length(ids) == 0) {
          showNotification("Select some snapshots first", type = "warning")
          req(FALSE)
        }
        ids
      }

      observeEvent(input$extract, {
        ids <- selected_ids()
        in_background(
          "ethoscope_imager", list(dbfile = input$dbfile, ids = ids),
          context = sprintf("extracting %d snapshot(s)", length(ids)),
          on_done = extracted, cancellable = TRUE
        )
      })

      output$index_ui <- renderUI({
        files <- req(extracted())
        sliderInput(session$ns("index"), "Snapshot", min = 1, max = length(files), value = 1, step = 1,
                    width = "100%", animate = animationOptions(interval = 1000))
      })

      # 3.17.0: positions looked up in the background for all the extracted snapshots when they are 1/60 Hz or slower,
      # otherwise only for the snapshot shown (see SNAPSHOT_PRELOAD_MIN_INTERVAL)
      preloaded <- reactiveVal(0)
      observeEvent(list(extracted(), isTRUE(input$show_flies)), {
        files <- extracted()
        if (!isTRUE(input$show_flies) || length(files) < 2 || !can_preload_flies(blocks())) return()
        in_background("preload_snapshot_flies", list(dbfile = input$dbfile, files = files),
                      context = sprintf("finding the flies of %d snapshots", length(files)),
                      on_done = function(n) preloaded(preloaded() + 1), cancellable = TRUE)
      }, ignoreInit = TRUE)

      # what the circles and the panel need of the loaded flies of the recording: once for the data and the recording,
      # not at each snapshot shown (3.17.3)
      sleep_index <- reactive({
        req(isTRUE(input$show_flies), input$dbfile)
        safely(context = "finding whether the flies are asleep", snapshot_sleep_index(input_rv$data, input$dbfile, roi_map()$roi_value))
      })

      output$snapshot <- renderUI({
        files <- req(extracted())
        file <- files[min(req(input$index), length(files))]
        flies <- tips <- NULL
        if (isTRUE(input$show_flies)) {
          t_ms <- snapshot_file_t(file)
          rm <- roi_map()
          flies <- safely(context = "finding the flies of the snapshot", cached_flies_at(input$dbfile, t_ms, rm))
          # asleep or not, from the scored data of the loaded flies (unknown: grey)
          index <- sleep_index()
          states <- if (!is.null(index)) snapshot_sleep_states_at(index, t_ms) else list()
          if (!is.null(flies)) {
            flies <- data.table::copy(flies)
            flies[, state := vapply(as.character(roi), function(r) (states[[r]] %||% list(state = "unknown"))$state, character(1))]
          }
          if (isTRUE(input$show_metadata)) {
            meta <- if (is.null(index) && !is.null(input_rv$data)) behavr::meta(input_rv$data)
            tips <- stats::setNames(lapply(rm$roi_value, function(r) {
              fly <- if (!is.null(flies)) flies[flies$roi == r]
              m <- if (!is.null(index)) index[[as.character(r)]]$m else loaded_fly_meta(meta, input$dbfile, r)
              fly_snapshot_tip(m, r, t_ms, stimulation()$start, rm[roi_value == r, w][1],
                               fly = fly, sleep = states[[as.character(r)]])
            }), as.character(rm$roi_value))
          }
        }
        snapshot_with_rois(file, roi_map(), stimulation(), input$show_rois %||% "all", flies, tips)
      })

      output$video <- downloadHandler(
        filename = function() paste0(tools::file_path_sans_ext(basename(input$dbfile)), ".mp4"),
        content = function(file) {
          ids <- selected_ids()
          notification <- showNotification(sprintf("Making a video of %d snapshot(s)...", length(ids)), duration = NULL)
          on.exit(removeNotification(notification))
          # the video is made from extracted snapshots: extract them first (already extracted ones are reused)
          ethoscope_imager(input$dbfile, ids)
          video <- ethoscope_imager(input$dbfile, ids, video = TRUE, fps = input$fps)
          on.exit(unlink(video), add = TRUE)
          file.copy(video, file)
        },
        contentType = "video/mp4"
      )
    }
  )
}

# Check of the linked recordings ----

#' Does a .db file have snapshots? (a table IMG_SNAPSHOTS with at least one row)
#'
#' The file is opened as immutable: SQLite then takes no lock and creates no file beside it, which a read-only connection
#' does if the database is in WAL mode. What is still in the -wal (or -journal) of a recording is not seen that way, so without
#' snapshots in such a file nothing can be said.
#' @return list with status ("ok", "missing", "empty" or "unchecked") and detail (why it could not be checked)
#' @noRd
snapshots_status <- function(dbfile) {
  unchecked <- function(why) list(status = "unchecked", detail = why)
  if (!file.exists(dbfile)) return(unchecked("the file does not exist"))
  # SQLite takes a file of 0 bytes as a database without tables
  if (file.size(dbfile) %in% 0) return(unchecked("the file has 0 bytes"))
  status <- tryCatch({
    path <- normalizePath(dbfile)
    for (special in c("%", "?", "#")) path <- gsub(special, utils::URLencode(special, reserved = TRUE), path, fixed = TRUE)
    SQLITE_OPEN_URI <- 64L
    con <- RSQLite::dbConnect(
      RSQLite::SQLite(), sprintf("file:%s?immutable=1", path),
      flags = bitwOr(RSQLite::SQLITE_RO, SQLITE_OPEN_URI), synchronous = NULL
    )
    on.exit(RSQLite::dbDisconnect(con), add = TRUE)
    if (nrow(RSQLite::dbGetQuery(con, "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'IMG_SNAPSHOTS' LIMIT 1")) == 0) "missing"
    else if (nrow(RSQLite::dbGetQuery(con, "SELECT 1 FROM IMG_SNAPSHOTS LIMIT 1")) == 0) "empty"
    else "ok"
  }, error = function(e) unchecked(conditionMessage(e)))
  if (is.list(status)) return(status)
  if (status != "ok" && any(file.size(paste0(dbfile, c("-wal", "-journal"))) > 0, na.rm = TRUE)) {
    return(unchecked("part of its data is still in its -wal or -journal file"))
  }
  list(status = status, detail = "")
}

#' The linked recordings without snapshots, or that could not be checked
#'
#' Each .db file is checked once, every time the flies are linked: a recording still running may be downloaded again later.
#' @param linked linked metadata of ethoscope flies
#' @param remote address each .db file was downloaded from (named character, file name -> URL), if any
#' @return data.table with machine, date, status (see snapshots_status), detail, path and remote (NA if not known), one row per file
#' @noRd
files_without_snapshots <- function(linked, remote = character(0)) {
  files <- data.table::data.table(
    machine = as.character(linked$machine_name), date = fly_date(linked),
    path = vapply(linked$file_info, function(x) as.character(x$path), character(1))
  )
  files <- unique(files[grepl("\\.db$", path)], by = "path")
  checks <- lapply(files$path, snapshots_status)
  files[, status := vapply(checks, function(x) x$status, character(1))]
  files[, detail := vapply(checks, function(x) x$detail, character(1))]
  files[, remote := unname(as.character(remote)[match(basename(path), names(remote))])]
  files[status != "ok"][order(status == "unchecked", date, machine)]
}

#' What is wrong with each file (see files_without_snapshots)
#' @noRd
snapshots_problem <- function(files) {
  ifelse(files$status == "missing", "no table IMG_SNAPSHOTS",
         ifelse(files$status == "empty", "the table IMG_SNAPSHOTS is empty", sprintf("could not be checked: %s", files$detail)))
}

#' Title of the warning
#' @noRd
snapshots_title <- function(files) {
  without <- sum(files$status != "unchecked")
  unchecked <- sum(files$status == "unchecked")
  paste(c(
    if (without > 0) sprintf("%d recording%s no snapshots (IMG_SNAPSHOTS).", without, if (without == 1) " has" else "s have"),
    if (unchecked > 0) sprintf("%d recording%s could not be checked for snapshots.", unchecked, if (unchecked == 1) "" else "s")
  ), collapse = " ")
}

#' The warning, as text for the log of the app
#' @noRd
snapshots_log <- function(files) {
  paste(c(snapshots_title(files), sprintf(
    "  %s, %s, %s: %s%s", files$machine, files$date, snapshots_problem(files), files$path,
    ifelse(is.na(files$remote), "", sprintf(" (remote file: %s)", files$remote))
  )), collapse = "\n")
}

#' The warning, as shown in the app
#' @param wrap FALSE when it is part of a larger warning (see recordings_warning)
#' @noRd
snapshots_warning <- function(files, wrap = TRUE) {
  problem <- snapshots_problem(files)
  content <- tagList(
    tags$b(snapshots_title(files)),
    tags$p("The flies are linked and can be loaded as usual."),
    tags$ul(lapply(seq_len(nrow(files)), function(i) {
      recording_item(files$machine[i], files$date[i], problem[i], files$path[i], files$remote[i])
    }))
  )
  if (wrap) tags$div(class = "fsl-snapshots-warning", content) else tags$div(class = "fsl-snapshots-part", content)
}
