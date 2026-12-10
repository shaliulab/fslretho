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

#' The motion detector of sleepr (max_velocity_detector), with the distance moved in each window (sum_velocity)
#'
#' max_velocity, moving, interactions and beam_crosses are computed as in sleepr::max_velocity_detector (the same code).
#' sum_velocity is the sum of the distances moved between consecutive frames (frame_distances, a fraction of the width
#' of the ROI) of all the frames of the window, each from the frame before it (for the first frame of the window, the
#' last frame of the window before). As for max_velocity, frames masked after an interaction of the sleep depriver
#' (masking_duration) count as 0, and windows with too few frames are removed if curate is TRUE.
#' @noRd
fsl_max_velocity_detector <- function(data, time_window_length, velocity_correction_coef = 3e-3, masking_duration = 6,
                                      curate = TRUE) {
  dt <- x <- .N <- . <- velocity <- moving <- dist <- beam_cross <- has_interacted <- NULL
  interaction_id <- masked <- interactions <- xy_dist_log10x1000 <- max_velocity <- velocity_corrected <- NULL
  distance <- t_round <- NULL
  message(sprintf("Velocity correction coefficient: %#.4f", velocity_correction_coef))
  d <- sleepr::prepare_data_for_motion_detector(data, c("t", "xy_dist_log10x1000", "x"), time_window_length,
                                                "has_interacted", curate = curate)
  # the frame without movement of this fly, from all its frames (also those removed by curate)
  zero <- min(as.numeric(data$xy_dist_log10x1000), na.rm = TRUE)
  d[, dt := c(NA, diff(t))]
  d[, dist := 10^(xy_dist_log10x1000 / 1000)]
  d[, distance := pmax(0, dist - 10^(zero / 1000))]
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
  d[, distance := ifelse(masked & interaction_id != 0, 0, distance)]
  d[, beam_cross := !masked & beam_cross]
  d[, interaction_id := NULL]
  d[, masked := NULL]
  d[, velocity_corrected := velocity * dt / a]
  d_small <- d[, .(max_velocity = max(velocity_corrected[2:.N]), interactions = as.integer(sum(has_interacted)),
                   beam_crosses = as.integer(sum(beam_cross)), sum_velocity = sum(distance)), by = "t_round"]
  d_small[, moving := ifelse(max_velocity > 1, TRUE, FALSE)]
  data.table::setnames(d_small, "t_round", "t")
  data.table::setcolorder(d_small, c("t", "max_velocity", "interactions", "beam_crosses", "moving", "sum_velocity"))
  d_small
}
attr(fsl_max_velocity_detector, "needed_columns") <- function(...) c("xy_dist_log10x1000", "x", "has_interacted")

#' The sleep annotation of sleepr (sleep_annotation), with the distance moved in each window (sum_velocity)
#'
#' asleep, moving and max_velocity are those of sleepr::sleep_annotation (the same code, with the same motion detector,
#' see fsl_max_velocity_detector). sum_velocity is empty (NA) in the windows filled in because the fly was not tracked
#' (is_interpolated), whose max_velocity is that of the window before, as in sleepr.
#' @noRd
fsl_sleep_annotation <- function(data, time_window_length = 10, min_time_immobile = 300,
                                 motion_detector_FUN = fsl_max_velocity_detector, ...) {
  moving <- .N <- is_interpolated <- .SD <- asleep <- sum_velocity <- NULL
  columns_to_keep <- c("t", "x", "y", "max_velocity", "sum_velocity", "interactions", "beam_crosses", "moving", "asleep",
                       "is_interpolated")
  message(sprintf("Time window length: %s", time_window_length))
  message(sprintf("Min time immobile: %s", min_time_immobile))
  wrapped <- function(d) {
    if (nrow(d) < 100) {
      warning("Dataset is very small")
      return(NULL)
    }
    d_small <- motion_detector_FUN(d, time_window_length, ...)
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
    if ("sum_velocity" %in% names(d_small)) d_small[is_interpolated == TRUE, sum_velocity := NA_real_]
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
  # sleepr::sleep_annotation, with sum_velocity (since version 3.14.0)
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
