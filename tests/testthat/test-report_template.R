
# renders the html report for the given files and returns the html contents
render_report <- function(
  file1,
  file2,
  omit = "",
  config = Config$new(FALSE)
) {
  dir <- tempfile("report")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))

  template <- file.path(dir, "report_template.Rmd")
  file.copy(
    system.file(
      "shiny_examples/app/report_template.Rmd",
      package = "verifyr2"
    ),
    template
  )

  results <- lapply(seq_along(file1), function(i) {
    create_comparator(file1[i], file2[i])$vrf_summary(
      config = config,
      omit   = omit
    )
  })

  dt <- tibble::tibble(
    file1            = file1,
    file2            = file2,
    match            = vapply(results, `[[`, logical(1), "match"),
    comparison       = vapply(results, `[[`, character(1), "message"),
    comments_details = ""
  )

  # the template is rendered within the app, where shiny is always attached
  envir <- new.env(parent = asNamespace("shiny"))

  output <- rmarkdown::render(
    template,
    params = list(
      dt       = dt,
      omit_val = omit,
      config   = config,
      version  = "test"
    ),
    envir  = envir,
    quiet  = TRUE
  )

  html <- paste(readLines(output, encoding = "UTF-8"), collapse = " ")
  gsub("\\s+", " ", html)
}

create_file <- function(lines, name) {
  dir <- tempfile("files")
  dir.create(dir)
  path <- file.path(dir, name)
  writeLines(lines, path)
  path
}

test_that("Report states files as identical only when they are identical", {
  skip_on_cran()

  file1 <- create_file(c("Title", "Page 1 of 2"), "file.txt")
  file2 <- create_file(c("Title", "Page 1 of 2"), "file.txt")
  file3 <- create_file(c("Title", "Page 1 of 3"), "file.txt")

  html <- render_report(file1, file2, omit = "Page")
  expect_match(html, "Files are identical.", fixed = TRUE)

  html <- render_report(file1, file3, omit = "Page")
  expect_no_match(html, "Files are identical.", fixed = TRUE)
  expect_match(html, "files are not identical.", fixed = TRUE)
  expect_match(html, "Rows matching the omit pattern", fixed = TRUE)
})

test_that("Report shows the name of files missing from the first folder", {
  skip_on_cran()

  html <- render_report(NA_character_, create_file("Title", "only_two.txt"))

  expect_match(html, "<strong>only_two.txt</strong>", fixed = TRUE)
  expect_match(html, ">only_two.txt</a>", fixed = TRUE)
  expect_match(html, "File not available", fixed = TRUE)
  expect_no_match(html, ">NA<", fixed = TRUE)
})

test_that("Report details use the given configuration without changing it", {
  skip_on_cran()

  file1 <- testthat::test_path("test_outputs/rtf", "base_with_image.rtf")
  file2 <- testthat::test_path(
    "test_outputs/rtf",
    "changes_one_row_content_one_image.rtf"
  )
  file1 <- normalizePath(file1)
  file2 <- normalizePath(file2)

  config <- Config$new(FALSE)
  config$set("details.mode", "full")

  html <- render_report(file1, file2, config = config)
  expect_match(html, "Image version 1", fixed = TRUE)
  expect_equal(config$get("details.mode"), "full")

  config$set("rtf.images", "no")
  html <- render_report(file1, file2, config = config)
  expect_no_match(html, "Image version 1", fixed = TRUE)
})
