#' Annotate a behavr with a SD treatment progress
#' A new `sd_on` column stating the SD treatment status is added to the passed behavr
#' @param data behavr table
#' @return the same behavr table with a new column `sd_on`.
#' @export
sd_inprogress_annotation <- function(data, time_window_length=10, ...) {

  d <- sleepr::prepare_data_for_motion_detector(data, c("id", "t"), time_window_length=time_window_length, curate=F)
  meta <- behavr::meta(d)
  path <- sapply(meta$file_info, function(x) x$path)
  d_small <- d
  # d_small <- d[!duplicated(t_round), ]
  d_small$t <- NULL
  data.table::setnames(d_small, "t_round", "t")
  # d_small must have keys like the data in a behavr
  data.table::setkey(d_small, id)
  behavr::setmeta(d_small, behavr::meta(data))
  d_small <- parse_sd_daterange(d_small)
  d_small[, sd_on := ((t > xmv(start_sd)) & (t < xmv(end_sd)))]
  return(d_small)
}
attr(sd_inprogress_annotation, "needed_columns") <- function() {
  c()
}
attr(sd_inprogress_annotation, "variables") <- function() {
  c("sd_on")
}
attr(sd_inprogress_annotation, "parameters") <- function() {
  c()
}
attr(sd_inprogress_annotation, "use_meta") <- function() {
  TRUE
}

minimal_micromovement_detector <- function(data,
                                           mm_window_length,
                                           mm_threshold = 20,
                                           masking_duration = 6,
                                           curate=TRUE
                                           ) {

  d <- sleepr::prepare_data_for_motion_detector(data,
                                   c("t", "body_movement"),
                                   mm_window_length,
                                   "has_interacted",
                                   curate=curate)

  ## Masking
  ## Intended to ignore activity within masking_duration (default 6) seconds
  ## after an interaction happens
  ## ----
  if(!"has_interacted" %in% colnames(d)){
    if(masking_duration > 0)
      warning("Data does not contain an `has_interacted` column.
              Cannot apply masking!.
              Set `masking_duration = 0` to ignore masking")
    d[, has_interacted := 0]
  }

  # create a unique identifier for every interaction
  # this is done so we can split d
  # so rows within the same block share last interaction
  d[,interaction_id := cumsum(has_interacted)]

  # masked becomes TRUE if t is within masking_duration
  # after t[1]
  # since the first row of the block
  # represents the last interaction
  # the time of the interaction is t[1]
  d[,
    masked := t < (t[1] + masking_duration),
    by=interaction_id
  ]

  d[ , body_movement := ifelse(masked & interaction_id != 0, 0, body_movement)]

  # remove the interaction_id and masked columns
  # to preserve state
  d[,interaction_id := NULL]
  d[,masked := NULL]


  d_small <- d[, .(
    max_movement = max(body_movement[min(2, .N):.N]),
    interactions = as.integer(sum(has_interacted))
  ), by = "t_round"]

  d_small[, micromovement := max_movement > mm_threshold]

  data.table::setnames(d_small, "t_round", "t")
  return(d_small)
}

microbehavior_annotation <- function(
  data,
  mm_window_length = 10, #s
  mm_time_immobile = 1, #s
  motion_detector_FUN = minimal_micromovement_detector,
  columns_to_keep = c("t", "max_movement", "interactions","microbehavior", "micromovement",
                      "beam_crosses", "is_interpolated"),
  ...
){

  wrapped <- function(d){
    if(nrow(d) < 100) {
      warning("Dataset is very small")
      return(NULL)
    }


    # todo if t not unique, stop
    d_small <- motion_detector_FUN(d, mm_window_length,...)

    if(key(d_small) != "t")
      stop("Key in output of motion_classifier_FUN MUST be `t'")

    if(nrow(d_small) < 1)
      return(NULL)
    # the times to  be queried
    time_map <- data.table::data.table(t = seq(from=d_small[1,t], to=d_small[.N,t], by=mm_window_length),
                                       key = "t")
    missing_val <- time_map[!d_small]

    d_small <- d_small[time_map,roll=T]
    d_small[,is_interpolated := FALSE]
    d_small[missing_val,is_interpolated:=TRUE]
    d_small[is_interpolated == T, max_movement := 0]
    d_small[is_interpolated == T, micromovement := F]
    d_small[, microbehavior := sleepr:::sleep_contiguous(!micromovement,
                                                         fs=1/mm_window_length,
                                                         min_valid_time=mm_time_immobile)]

    d_small <- stats::na.omit(d[d_small,
                                on=c("t"),
                                roll=T])
    d_small[, intersect(columns_to_keep, colnames(d_small)), with=FALSE]
  }

  # browser()

  # the high-resolution ethoscopes (xy_dist_log10x1000) do not record body_movement: say so, instead of sleepr's error
  if (identical(motion_detector_FUN, minimal_micromovement_detector) && !"body_movement" %in% colnames(data)) {
    stop(structure(class = c("fsl_annotation_unavailable", "error", "condition"), list(
      message = "the Microbehavior annotation needs a body_movement column, which this .db file does not have", call = NULL
    )))
  }

  if(is.null(key(data)))
    return(wrapped(data))
  data[,
       wrapped(.SD),
       by=key(data)]

}


attr(microbehavior_annotation, "needed_columns") <- function(motion_detector_FUN = minimal_micromovement_detector,
                                                     ...){
  needed_columns <- attr(motion_detector_FUN, "needed_columns")
  if(!is.null(needed_columns))
    needed_columns(...)
}

attr(microbehavior_annotation, "variables") <- function() {
  c("microbehavior", "micromovement")
}

attr(microbehavior_annotation, "parameters") <- function(motion_detector_FUN = minimal_micromovement_detector, ...) {

  # arguments of microbehavior_annotation
  args <- names(formals(microbehavior_annotation))
  args <- unique(c(args, names(formals(minimal_micromovement_detector))))
  args <- args[args != "..."]
  args <- args[args != "data"]
  args <- args[args != "motion_detector_FUN"]
  return(args)
}

integrate_annotations <- function(data) {

  if (all(c("micromovement", "asleep") %in% colnames(data))) {
    data[, micromovement := micromovement & asleep]
  }
  if (all(c("microbehavior", "asleep") %in% colnames(data))) {
    data[, microbehavior := microbehavior & asleep]
  }
  return(data)
}

#' Distance moved between consecutive frames, as a fraction of the width of the region of interest (ROI)
#'
#' The ethoscope stores, for every frame, xy_dist_log10x1000: 1000 * log10(1 / w + d), truncated to a whole number, where w
#' is the width of the ROI in pixels and d the distance from the position in the previous frame, as a fraction of w.
#' The 1 / w avoids the logarithm of 0: a frame without movement has 1000 * log10(1 / w) (e.g. -2574 for a ROI of 375
#' pixels), the smallest value of the fly. The distance is what is left once that value is taken off: 10^(v / 1000) -
#' 10^(v0 / 1000), with v0 the smallest value of the frames given (those of one fly). sleepr does not take it off: its
#' velocities have the extra 1 / w in every frame (well below the threshold of movement).
#' @param xy_dist_log10x1000 values of the frames of one fly
#' @return numeric, one distance per frame (0 for a frame without movement)
#' @noRd
frame_distances <- function(xy_dist_log10x1000) {
  v <- as.numeric(xy_dist_log10x1000)
  if (all(is.na(v))) return(v)
  pmax(0, 10^(v / 1000) - 10^(min(v, na.rm = TRUE) / 1000))
}

#' The motion detector of sleepr (max_velocity_detector), with the distance moved in each window (sum_distance)
#'
#' max_velocity, moving, interactions and beam_crosses are computed as in sleepr::max_velocity_detector (the same code).
#' sum_distance is the sum of the distances moved between consecutive frames (frame_distances, a fraction of the width
#' of the ROI) of all the frames of the window, each from the frame before it (for the first frame of the window, the
#' last frame of the window before). As for max_velocity, frames masked after an interaction of the sleep depriver
#' (masking_duration) count as 0, and windows with too few frames are removed if curate is TRUE.
#'
#' max_distance (since 3.15.0) is the largest of the distances that sum_distance adds up (so never more than sum_distance):
#' max_velocity times the coefficient, but without the 1 / ROI width offset and with the step into the window.
#'
#' midline_crosses (since 3.15.0) is the number of times the fly crossed the midline of the ROI in the window, with a
#' margin against tracking jitter (see midline_crossings).
#' @param midline_margin margin d around the midline, as a fraction of the ROI width (see DEFAULT_MIDLINE_MARGIN)
#' @param movement_columns FALSE: without max_distance, sum_distance and midline_crosses (not computed), as sleepr's
#' detector (since 3.16.0 they are only computed when asked for: "Compute movement columns" in the Load tab)
#' @noRd
fsl_max_velocity_detector <- function(data, time_window_length, velocity_correction_coef = 3e-3, masking_duration = 6,
                                      curate = TRUE, midline_margin = DEFAULT_MIDLINE_MARGIN, movement_columns = TRUE) {
  dt <- x <- .N <- . <- velocity <- moving <- dist <- beam_cross <- has_interacted <- NULL
  interaction_id <- masked <- interactions <- xy_dist_log10x1000 <- max_velocity <- velocity_corrected <- NULL
  distance <- t_round <- midline_cross <- NULL
  if (!is.numeric(midline_margin) || length(midline_margin) != 1 || is.na(midline_margin) || midline_margin < 0 ||
      midline_margin >= 0.5) {
    stop("the midline margin must be a fraction of the ROI width, from 0 to less than 0.5")
  }
  message(sprintf("Velocity correction coefficient: %#.4f", velocity_correction_coef))
  d <- sleepr::prepare_data_for_motion_detector(data, c("t", "xy_dist_log10x1000", "x"), time_window_length,
                                                "has_interacted", curate = curate)
  # the frame without movement of this fly, from all its frames (also those removed by curate)
  zero <- min(as.numeric(data$xy_dist_log10x1000), na.rm = TRUE)
  d[, dt := c(NA, diff(t))]
  d[, dist := 10^(xy_dist_log10x1000 / 1000)]
  if (movement_columns) d[, distance := pmax(0, dist - 10^(zero / 1000))]
  d[, velocity := dist / dt]
  a <- velocity_correction_coef
  d[, beam_cross := abs(c(0, diff(sign(0.5 - x))))]
  d[, beam_cross := as.logical(beam_cross)]
  if (!"has_interacted" %in% colnames(d)) {
    if (masking_duration > 0) {
      warning("Data does not contain an `has_interacted` column.\n              Cannot apply masking!.\n              Set `masking_duration = 0` to ignore masking")
    }
    d[, has_interacted := 0]
  }
  d[, interaction_id := cumsum(has_interacted)]
  d[, masked := t < (t[1] + masking_duration), by = interaction_id]
  d[, velocity := ifelse(masked & interaction_id != 0, 0, velocity)]
  d[, beam_cross := !masked & beam_cross]
  if (movement_columns) {
    d[, distance := ifelse(masked & interaction_id != 0, 0, distance)]
    d[, midline_cross := midline_crossings(x, midline_margin) & !(masked & interaction_id != 0)]
  }
  d[, interaction_id := NULL]
  d[, masked := NULL]
  d[, velocity_corrected := velocity * dt / a]
  d_small <- if (movement_columns) {
    d[, .(max_velocity = max(velocity_corrected[2:.N]), interactions = as.integer(sum(has_interacted)),
          beam_crosses = as.integer(sum(beam_cross)), sum_distance = sum(distance), max_distance = max(distance),
          midline_crosses = as.integer(sum(midline_cross))), by = "t_round"]
  } else {
    d[, .(max_velocity = max(velocity_corrected[2:.N]), interactions = as.integer(sum(has_interacted)),
          beam_crosses = as.integer(sum(beam_cross))), by = "t_round"]
  }
  d_small[, moving := ifelse(max_velocity > 1, TRUE, FALSE)]
  data.table::setnames(d_small, "t_round", "t")
  data.table::setcolorder(d_small, intersect(c("t", "max_velocity", "interactions", "beam_crosses", "moving",
                                               "max_distance", "sum_distance", "midline_crosses"), names(d_small)))
  d_small
}
#' Margin around the midline of the ROI for midline_crosses, as a fraction of the ROI width (about 7 pixels of 375). In
#' OR88 (61 flies), crossings counted with a margin of 0, 0.005, 0.01, 0.02, 0.04 and 0.06: 1070, 1048, 1029, 1027, 1022
#' and 1014 per fly and day (medians): most of the jitter is gone at 0.01; 0.02 is about half the length of a fly.
#' @noRd
DEFAULT_MIDLINE_MARGIN <- 0.02

#' Frames where the fly crossed the midline of the ROI, with a margin against jitter (hysteresis)
#'
#' The side of the fly is known only when it is more than d from the midline: x < 0.5 - d (one side) or x > 0.5 + d (the
#' other), x as a fraction of the ROI width, as scopr reads it. In the band between, and in frames without a position,
#' the fly keeps the last side known. A crossing is the frame where the side known changes, i.e. where the fly reaches the
#' far edge of the band: entering the band and going back to the same side is not a crossing, and a crossing that starts
#' in one window and ends in the next is counted once, in the window where it ends. The side at the start is that of the
#' first frame outside the band. With d = 0, a frame exactly on the midline keeps the side before.
#' @param x position of the fly in each frame, in time order (fraction of the ROI width)
#' @param d margin, fraction of the ROI width
#' @return logical, one per frame: TRUE where the fly crossed
#' @noRd
midline_crossings <- function(x, d = DEFAULT_MIDLINE_MARGIN) {
  side <- ifelse(x < 0.5 - d, -1L, ifelse(x > 0.5 + d, 1L, NA_integer_))
  # the last side known, frame by frame (NA before the first frame outside the band)
  known <- cummax(ifelse(is.na(side), 0L, seq_along(side)))
  confirmed <- ifelse(known == 0L, NA_integer_, side[pmax(known, 1L)])
  crossed <- c(FALSE, diff(confirmed) != 0)
  crossed & !is.na(crossed)
}

attr(fsl_max_velocity_detector, "needed_columns") <- function(...) c("xy_dist_log10x1000", "x", "has_interacted")

#' The sleep annotation of sleepr (sleep_annotation), with the distance moved in each window (sum_distance)
#'
#' asleep, moving and max_velocity are those of sleepr::sleep_annotation (the same code, with the same motion detector,
#' see fsl_max_velocity_detector). max_distance, sum_distance and midline_crosses are empty (NA) in the windows filled in
#' because the fly was not tracked (is_interpolated), whose max_velocity is that of the window before, as in sleepr.
#' n_points is the number of frames whose time is in the window (0 if none; also in the windows curate removed).
#' @noRd
fsl_sleep_annotation <- function(data, time_window_length = 10, min_time_immobile = 300,
                                 motion_detector_FUN = fsl_max_velocity_detector, movement_columns = FALSE, ...) {
  moving <- .N <- is_interpolated <- .SD <- asleep <- sum_distance <- midline_crosses <- n_points <- NULL
  columns_to_keep <- c("t", "x", "y", "max_velocity", "max_distance", "sum_distance", "n_points", "midline_crosses",
                       "interactions", "beam_crosses", "moving", "asleep", "is_interpolated")
  message(sprintf("Time window length: %s", time_window_length))
  message(sprintf("Min time immobile: %s", min_time_immobile))
  wrapped <- function(d) {
    if (nrow(d) < 100) {
      warning("Dataset is very small")
      return(NULL)
    }
    d_small <- if ("movement_columns" %in% names(formals(motion_detector_FUN))) {
      motion_detector_FUN(d, time_window_length, movement_columns = movement_columns, ...)
    } else {
      motion_detector_FUN(d, time_window_length, ...)
    }
    if (data.table::key(d_small) != "t") stop("Key in output of motion_classifier_FUN MUST be `t'")
    if (nrow(d_small) < 1) return(NULL)
    time_map <- data.table::data.table(t = seq(from = d_small[1, t], to = d_small[.N, t], by = time_window_length), key = "t")
    missing_val <- time_map[!d_small]
    d_small <- d_small[time_map, roll = TRUE]
    d_small[, is_interpolated := FALSE]
    d_small[missing_val, is_interpolated := TRUE]
    d_small[is_interpolated == TRUE, moving := FALSE]
    d_small[, asleep := sleepr:::sleep_contiguous(moving, 1 / time_window_length, min_valid_time = min_time_immobile)]
    d_small <- stats::na.omit(d[d_small, on = c("t"), roll = TRUE])
    # windows filled in: no values of their own (the motion detector had no frames there)
    for (col in intersect(c("sum_distance", "max_distance", "midline_crosses"), names(d_small))) {
      data.table::set(d_small, i = which(d_small$is_interpolated), j = col, value = NA)
    }
    # frames of the fly in each window (scopr leaves out the inferred ones), also those curate removed; 0 if none
    if (movement_columns) {
      frames <- d[, .(n = .N), by = .(t = time_window_length * floor(t / time_window_length))]
      d_small[, n_points := frames$n[match(t, frames$t)]]
      d_small[is.na(n_points), n_points := 0L]
    }
    d_small[, intersect(columns_to_keep, colnames(d_small)), with = FALSE]
  }
  if (is.null(data.table::key(data))) return(wrapped(data))
  data[, wrapped(.SD), by = c(data.table::key(data))]
}
attr(fsl_sleep_annotation, "needed_columns") <- function(motion_detector_FUN = fsl_max_velocity_detector, ...) {
  needed_columns <- attr(motion_detector_FUN, "needed_columns")
  if (!is.null(needed_columns)) needed_columns(...)
}
attr(fsl_sleep_annotation, "variables") <- function() c("asleep", "moving")
attr(fsl_sleep_annotation, "parameters") <- function(motion_detector_FUN = fsl_max_velocity_detector, ...) {
  args <- unique(c(names(formals(fsl_sleep_annotation)), names(formals(fsl_max_velocity_detector))))
  setdiff(args, c("...", "data", "motion_detector_FUN"))
}

#' Annotations the user can choose from in the scoring parameters
#' @noRd
ANNOTATIONS <- list(
  # sleepr::sleep_annotation, with sum_distance (since version 3.14.0)
  `sleep annotation` = fsl_sleep_annotation,
  `distance annotation` = sleepr::sum_movement_detector,
  `SD in-progress annotation` = sd_inprogress_annotation,
  `Microbehavior annotation` = microbehavior_annotation
)


#' Incorporate daterange information to a behavr table
#' @param dt A behavr table
#' @return The same behavior table where the metadata now features columns start_sd and end_sd
#' which contain the number of seconds since ZT0 until SD start and end
#' @noRd
parse_sd_daterange <- function(dt) {

  meta <- behavr::meta(dt)
  # an SD schedule that cannot be read is treated as no schedule (the same start and end), so that it does not stop
  # the load of every recording; load_linked warns about it
  sd_range <- lapply(seq_len(nrow(meta)), function(i) {
    tryCatch(scopr::load_sd_daterange(meta[i, , drop = FALSE]), error = function(e) c(-1, -1))
  })
  daterange <- data.table::data.table(
    id = meta$id,
    start_sd = as.numeric(sapply(sd_range, `[`, 1)),
    end_sd = as.numeric(sapply(sd_range, `[`, 2)),
    key = "id"
  )
  meta <- meta[daterange]
  behavr::setmeta(dt, meta)
  dt
}

#' Parameters of an annotation function, as scopr reads them (its parameters attribute)
#' @noRd
annotation_parameters <- function(FUN) {
  p <- attr(FUN, "parameters")
  if (is.function(p)) as.character(p())
}

#' Several annotations as one function for scopr
#'
#' scopr (load_row) gathers the parameters of the annotations with sapply, which gives a list when they have different
#' numbers of parameters (the sleep annotation has 7, the distance one 1, the Microbehavior one 6): then every fly
#' failed with "invalid subscript type 'list'". The annotations are run here instead, each with its own parameters, and
#' merged by id and t, as scopr (annotate_single_roi) does with a list of them, keeping every window of the first one. The
#' Microbehavior windows are as long as those of the scoring (time_window_length), unless mm_window_length is given. An annotation that cannot be computed
#' from the data of the file (fsl_annotation_unavailable: Microbehavior without body_movement) is left out, with a
#' warning, if another one could; alone, its error stops the fly.
#' @param FUN annotation function, or list of them (NULL: none)
#' @return a function, or NULL
#' @noRd
combine_annotations <- function(FUN) {
  if (is.null(FUN) || is.function(FUN)) return(FUN)
  FUN <- unname(FUN)
  if (length(FUN) == 0) return(NULL)
  # one annotation: as before (a list of one, the same cache key)
  if (length(FUN) == 1) return(FUN)
  parameters <- lapply(FUN, annotation_parameters)
  combined <- function(data, ...) {
    args <- list(...)
    # the Microbehavior windows (10 s by default) are those of the scoring, or the merge by t would lose windows
    if (!"mm_window_length" %in% names(args) && "time_window_length" %in% names(args)) {
      args$mm_window_length <- args$time_window_length
    }
    out <- vector("list", length(FUN))
    unavailable <- character(0)
    for (i in seq_along(FUN)) {
      # the same arguments scopr (get_func_args) would give it
      a <- if (is.null(parameters[[i]])) args else args[intersect(parameters[[i]], names(args))]
      out[i] <- list(tryCatch(
        do.call(FUN[[i]], c(a, list(data = data))),
        fsl_annotation_unavailable = function(e) {
          unavailable <<- c(unavailable, conditionMessage(e))
          NULL
        }
      ))
    }
    out <- Filter(function(d) !is.null(d) && nrow(d) > 0, out)
    if (length(unavailable) > 0) {
      if (length(out) == 0) stop(unavailable[1], call. = FALSE)
      warning(paste(unique(unavailable), collapse = "; "), call. = FALSE)
    }
    if (length(out) == 0) return(NULL)
    Reduce(function(x, y) {
      # every window of the first annotation (the sleep one) is kept
      merge(x, y[, c("id", "t", setdiff(colnames(y), colnames(x))), with = FALSE], by = c("id", "t"), all.x = TRUE)
    }, out)
  }
  attr(combined, "parameters") <- function(...) unique(unlist(parameters))
  attr(combined, "variables") <- function() {
    unique(unlist(lapply(FUN, function(f) if (is.function(attr(f, "variables"))) attr(f, "variables")())))
  }
  combined
}

#' Was an annotation selected but not computed? (the Microbehavior one on .db files without body_movement)
#' @param FUN the annotations of the scoring parameters
#' @param data the loaded behavr table
#' @return character, a warning for the Load tab, or NULL
#' @noRd
missing_annotations_warning <- function(FUN, data) {
  if (is.function(FUN)) FUN <- list(FUN)
  micro <- vapply(FUN, identical, logical(1), microbehavior_annotation)
  if (any(micro) && !"microbehavior" %in% names(data)) {
    return("The Microbehavior annotation was not computed: it needs a body_movement column, which these .db files do not have (the high-resolution ethoscopes do not record it).")
  }
  NULL
}
