context("about")

test_that("the versions of the dependencies are listed with their source", {
  db <- rbind(
    c(Package = "fslretho", Version = "3.1.0", Priority = NA, Repository = NA, Depends = "R (>= 3.5)", Imports = "shiny, behavr", LinkingTo = NA),
    c(Package = "shiny", Version = "1.6.0", Priority = NA, Repository = "RSPM", Depends = NA, Imports = "httpuv, utils", LinkingTo = NA),
    c(Package = "httpuv", Version = "1.6.1", Priority = NA, Repository = "CRAN", Depends = NA, Imports = NA, LinkingTo = NA),
    c(Package = "behavr", Version = "0.3.3", Priority = NA, Repository = NA, Depends = NA, Imports = NA, LinkingTo = NA),
    c(Package = "utils", Version = "3.6.3", Priority = "base", Repository = NA, Depends = NA, Imports = NA, LinkingTo = NA),
    c(Package = "MASS", Version = "7.3", Priority = "recommended", Repository = NA, Depends = NA, Imports = NA, LinkingTo = NA)
  )
  rownames(db) <- db[, "Package"]
  out <- dependency_versions("fslretho", db = db, loaded = c("MASS", "notinstalled"))
  expect_equal(out$package, c("behavr", "shiny", "httpuv", "utils", "MASS"))
  expect_equal(out$kind, c("direct", "direct", "indirect", "indirect", "loaded"))
  expect_equal(out[package == "utils", source], "base R")
  expect_equal(out[package == "MASS", source], "R (recommended)")
  expect_equal(out[package == "httpuv", source], "CRAN")
  expect_equal(out[package == "shiny", version], "1.6.0")
})
