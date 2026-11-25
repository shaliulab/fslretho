#' Run code with some settings of the configuration changed (e.g. folders in a temporary folder)
with_conf <- function(changes, code) {
  env <- environment(fslretho_conf)
  fslretho_conf()
  old <- get("content", envir = env)
  assign("content", modifyList(old, changes), envir = env)
  on.exit(assign("content", old, envir = env))
  force(code)
}

#' A metadata library with two versions of a sheet, and sheets with different columns
write_sheet <- function(dir, name, lines, time = Sys.time()) {
  path <- file.path(dir, name)
  writeLines(lines, path)
  Sys.setFileTime(path, time)
  path
}

library_dir <- function() {
  dir <- tempfile("library")
  dir.create(dir)
  write_sheet(dir, "workbook3 - DD.csv", c(
    "machine_name,date,region_id,reference_hour,genotype",
    "ETHOSCOPE_001,2023-01-01,1,12,old"
  ), Sys.time() - 3600)
  write_sheet(dir, "workbook4 - DD.csv", c(
    "machine_name,date,region_id,reference_hour,genotype,sex",
    "ETHOSCOPE_001,2024-01-01,1,12,iso31,FEM",
    "ETHOSCOPE_001,2024-01-01,2,12,per01,MAL",
    "NONE,NONE,NONE,12,iso31,FEM",
    "ETHOSCOPE_002,2024-03-01,1,12,iso31,"
  ))
  write_sheet(dir, "workbook4 - mutants.csv", c(
    "machine_name,date,region_id,reference_hour,genotype,experimenter",
    "ETHOSCOPE_005,2024-02-01,3,12,orco,A",
    # the same fly as in DD
    "ETHOSCOPE_001,2024-01-01,1,12,iso31,A"
  ))
  dir
}
