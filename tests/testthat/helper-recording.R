# A recording of two flies that can be scored: they move all day and, at night, 1 minute in 20
# body_movement: with that column too (the high-resolution ethoscopes do not have it)
write_recording <- function(result_dir, machine_id, machine_name, start, hours, sd = NULL, body_movement = FALSE) {
  dir <- file.path(result_dir, machine_id, machine_name, start)
  dir.create(dir, recursive = TRUE)
  date_time <- as.numeric(as.POSIXct(start, format = "%Y-%m-%d_%H-%M-%S", tz = "GMT"))
  con <- RSQLite::dbConnect(RSQLite::SQLite(), file.path(dir, paste0(start, "_", machine_id, ".db")))
  on.exit(RSQLite::dbDisconnect(con))
  class <- if (is.null(sd)) "DefaultStimulator" else "RobustSleepDepriver"
  RSQLite::dbWriteTable(con, "METADATA", data.frame(
    field = c("machine_id", "machine_name", "date_time", "frame_width", "frame_height", "selected_options"),
    value = c(machine_id, machine_name, date_time, 1280, 960, sprintf(
      "{'interactor': {'class': <class 'ethoscope.stimulators.%s'>, 'kwargs': %s, 'args': ()}}",
      class, if (is.null(sd)) "{}" else sprintf("{'date_range': '%s'}", sd)
    ))
  ))
  RSQLite::dbWriteTable(con, "VAR_MAP", data.frame(
    var_name = c("x", "y", "w", "h", "phi", "xy_dist_log10x1000", "is_inferred", "has_interacted"),
    sql_type = c(rep("SMALLINT", 6), "BOOLEAN", "SMALLINT"),
    functional_type = c(rep("distance", 4), "angle", "relative_distance_1e6", "bool", "interaction")
  ))
  RSQLite::dbWriteTable(con, "ROI_MAP", data.frame(roi_idx = 1:2, roi_value = 1:2, x = c(0, 600), y = 0, w = 500, h = 50))
  t <- seq(0, hours * 3600, by = 2)
  zt <- ((date_time + t) / 3600 - 7) %% 24
  for (roi in 1:2) {
    moving <- (zt < 12 | floor(t / 60 + 7 * roi) %% 20 == 0) & t %% 10 < 5
    frames <- data.frame(
      id = seq_along(t), t = round(t * 1000), x = 250 + ifelse(moving, 30 * (-1)^(seq_along(t)), 0), y = 25, w = 20, h = 10, phi = 0,
      xy_dist_log10x1000 = ifelse(moving, -1000, -4000), is_inferred = 0L, has_interacted = 0L
    )
    if (body_movement) frames$body_movement <- ifelse(moving, 50L, 0L)
    RSQLite::dbWriteTable(con, paste0("ROI_", roi), frames)
  }
}
