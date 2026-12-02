context("version")

# text shown by a tag, without its attributes (tooltip, link)
shown <- function(tag) trimws(gsub("<[^>]*>", "", as.character(tag)))

test_that("the version shown is the version of the package", {
  version <- as.character(packageVersion("fslretho"))
  expect_match(version, "^[0-9]+\\.[0-9]+\\.[0-9]+$")
  for (commit in list("885d32a", "885d32a-dirty", NA_character_)) {
    expect_equal(shown(version_label(commit)), paste0("v", version))
  }
  item <- sub("</li>.*", "", sub('.*<li class="[^"]*fsl-version">', "", as.character(get_header())))
  expect_equal(shown(item), paste0("v", version))
  expect_equal(app_title(), paste0("FSLRetho v", strsplit(version, ".", fixed = TRUE)[[1]][1]))

  testServer(aboutServer, {
    expect_match(shown(output$versions$html), paste0("FSLRetho\\s*v", version))
  })
})

test_that("the commit is in the tooltip of the version", {
  label <- as.character(version_label("885d32a"))
  expect_match(label, 'title="[^"]*885d32a')
  expect_match(label, "/commit/885d32a", fixed = TRUE)
  # a commit with uncommitted changes is not on GitHub
  dirty <- as.character(version_label("885d32a-dirty"))
  expect_match(dirty, 'title="[^"]*885d32a-dirty')
  expect_false(grepl("href", dirty))
})

test_that("the changelog starts with the current version", {
  news <- system.file("NEWS.md", package = "fslretho")
  skip_if(news == "", "NEWS.md is not installed")
  expect_equal(readLines(news, n = 1), paste("fslretho", packageVersion("fslretho")))
})
