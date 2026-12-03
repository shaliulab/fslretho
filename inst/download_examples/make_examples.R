# Make the example tables shown in the Download datasets tab (one .csv per dataset in DOWNLOADS)
#
# Loads a real experiment with the app's own functions, with the default parameters of the app
# (scoring, 30 min bins with the mean, periodogram and spectrogram between 16 and 32 h),
# and keeps the first rows of the first fly (or of the average of the flies) of every download.
# Run it inside the Docker image, with this repository mounted at /src:
#   docker run --rm -v $PWD:/src -v /path/to/metadata.csv:/tmp/metadata.csv \
#     -v /ethoscope_data/results:/ethoscope_data/results -v /ethoscope_data/cache:/ethoscope_data/cache \
#     fslretho-v3 Rscript /src/inst/download_examples/make_examples.R /tmp/metadata.csv
args <- commandArgs(trailingOnly = TRUE)
metadata_path <- args[1]
out_dir <- if (length(args) > 1) args[2] else "/src/inst/download_examples"
N_ROWS <- 6

suppressMessages(devtools::load_all("/src", quiet = TRUE))
library(data.table)
options(warn = 1)

conf <- fslretho_conf()
params <- list(
  velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
  FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")])
)
# a few flies are enough for the examples
metadata <- read_metadata(metadata_path)
small <- tempfile(fileext = ".csv")
fwrite(metadata[1:4], small)
loaded <- load_dataset(small, "local", NULL, conf$scopr$folders$results$path, conf$damr$folders$results$path, params)
scored <- loaded$data
stopifnot(!is.null(scored))
meta <- behavr::meta(scored)
first_fly <- as.character(meta$id[1])

sleep_binned <- bin_dataset(scored, 30, mean)
all_sleep_bouts <- compute_bouts(scored)
bouts <- bin_dataset(all_sleep_bouts, 30, mean, sleep_minutes = FALSE)
sleep_summary <- summarise_flies(sleep_binned, meta, "asleep", "total")
setattr(sleep_summary, "value_label", summary_label("asleep", "total"))
bouts_summary <- bout_durations_by_fly(
  summarise_flies(bouts, meta, "duration", "total"), bouts_shown(all_sleep_bouts, bouts, 1800), meta, as.character(meta$id), "total", 1800
)
latency <- sleep_latency(scored, meta, "first", sleep_binned, 1800)
setattr(latency, "value_label", latency_label("first"))
periodogram <- compute_rhythm("Periodogram", sleep_binned, "asleep", "Chi-square", c(16, 32), 0.01)
spectrogram <- compute_rhythm("Spectrogram", sleep_binned, "asleep", "Continuous wavelet transform", c(16, 32))
raw <- load_raw_fly(meta[id == first_fly], c(0, 7 * 24), 100)

datasets <- list(
  `sleep-binned` = sleep_binned, `sleep-binned-average` = sleep_binned, `sleep-scored` = scored, `raw-data` = raw, `bouts` = bouts,
  `bouts-one-per-row` = bouts_shown(all_sleep_bouts, bouts, 1800),
  `sleep-summary` = sleep_by_day(sleep_binned, scored), `sleep-summary-flies` = sleep_summary, `bouts-summary` = bouts_summary, `sleep-latency` = latency,
  `periodogram` = periodogram, `spectrogram` = spectrogram
)
y <- list(`sleep-binned` = "asleep", `sleep-binned-average` = "asleep", `bouts` = "duration")

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
for (name in names(DOWNLOADS)) {
  d <- export_table(name, datasets[[name]], y[[name]], "mean")
  # time series: the first rows of one fly, so the time between rows can be seen
  if (all(c("id", "t") %in% names(d))) d <- d[as.character(id) == as.character(d$id[1])]
  total <- nrow(export_table(name, datasets[[name]], y[[name]], "mean"))
  d <- head(d, N_ROWS)
  # 4 significant digits, but the time keeps its resolution (raw data: fractions of a second)
  num <- setdiff(names(d)[vapply(d, is.double, logical(1))], "t")
  if (length(num)) d[, (num) := lapply(.SD, signif, 4), .SDcols = num]
  if ("t" %in% names(d)) d[, t := round(t, 2)]
  fwrite(d, file.path(out_dir, paste0(name, ".csv")))
  cat(sprintf("%-14s %8d rows, columns: %s\n", name, total, paste(names(d), collapse = ", ")))
}
cat("Flies:", length(unique(meta$id)), "\n")
cat("Raw data files: ", paste(basename(unique(as.character(unlist(meta$file_info)))), collapse = ", "), "\n")
