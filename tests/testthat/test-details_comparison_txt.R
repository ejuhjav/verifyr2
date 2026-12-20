
base   <- "test_outputs/txt"
config <- Config$new(FALSE)

################################################################################
# Generic file existence checks
################################################################################

test_that(paste(
  "Returns 'File(s) not available; unable to compare.' ",
  "if both of the files do not exist"
), {
  file1 <- testthat::test_path(base, "nonexisting1.txt")
  file2 <- testthat::test_path(base, "nonexisting2.txt")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config)
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(txt_result$contents, "File(s) not available; unable to compare.")
})

test_that(paste(
  "Returns 'File(s) not available; unable to compare.' ",
  "if one file does not exist"
), {
  file1 <- testthat::test_path(base, "base.txt")
  file2 <- testthat::test_path(base, "nonexisting.txt")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config)
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(txt_result$contents, "File(s) not available; unable to compare.")
})

################################################################################
# Simple tests that a S4 object is received for details comparison
################################################################################

test_that(paste(
  "Returns S4 comparison object for two files with same content"
), {
  file1 <- testthat::test_path(base, "base.txt")
  file2 <- testthat::test_path(base, "copy.txt")

  config_local <- Config$new(FALSE)
  config_local$set("details.mode", "summary")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config_local)
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(typeof(txt_result$contents), "S4")

  html_output <- as.character(txt_result$contents)
  html_output <- paste(html_output, collapse = "\n")
  expect_false(grepl("='insert'><span class='diffobj-trim'>\\[", html_output))
})

test_that(paste(
  "Returns S4 comparison object for two files with differences in content"
), {
  file1 <- testthat::test_path(base, "base.txt")
  file2 <- testthat::test_path(base, "changes_one_row.txt")

  config_local <- Config$new(FALSE)
  config_local$set("details.mode", "full")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config_local)
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(typeof(txt_result$contents), "S4")

  html_output <- as.character(txt_result$contents)
  html_output <- paste(html_output, collapse = "\n")
  expect_true(grepl("='insert'><span class='diffobj-trim'>\\[", html_output))
})

test_that(paste(
  "Returns S4 comparison object for two files with differences in content",
  "spacing (generic.spaces option = 'no')"
), {
  file1 <- testthat::test_path(base, "base.txt")
  file2 <- testthat::test_path(base, "additional_spaces_and_tabs.txt")

  config_local <- Config$new(FALSE)
  config_local$set("generic.spaces", "no")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config_local)
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(typeof(txt_result$contents), "S4")

  html_output <- as.character(txt_result$contents)
  html_output <- paste(html_output, collapse = "\n")
  expect_true(grepl("='insert'><span class='diffobj-trim'>\\[", html_output))
})

test_that(paste(
  "Returns S4 comparison object for two files with differences in content",
  "spacing (generic.spaces option = 'yes')"
), {
  file1 <- testthat::test_path(base, "base.txt")
  file2 <- testthat::test_path(base, "additional_spaces_and_tabs.txt")

  config_local <- Config$new(FALSE)
  config_local$set("generic.spaces", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config_local)
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(typeof(txt_result$contents), "S4")

  html_output <- as.character(txt_result$contents)
  html_output <- paste(html_output, collapse = "\n")
  expect_false(grepl("='insert'><span class='diffobj-trim'>\\[", html_output))
})

test_that(paste(
  "Invokes the custom diffObj finalizer with full mode and omit"
), {
  file1 <- testthat::test_path(base, "base.txt")
  file2 <- testthat::test_path(base, "addition_one_row.txt")

  config <- Config$new(FALSE)
  config$set("generic.level", "row")
  config$set("details.mode", "full")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config, omit = "Line 4")
  expect_length(result, 1)

  txt_result = result[[1]]
  expect_equal(txt_result$type, "text")
  expect_equal(typeof(txt_result$contents), "S4")

  # get the result contents to invoke the finalizer callback used for printing
  html_output <- as.character(txt_result$contents)
  html_output <- paste(html_output, collapse = "\n")
  expect_true(grepl("class='ignore'", html_output))
})

test_that("Single line differences get row numbers without warnings", {
  file1 <- tempfile(fileext = ".txt")
  file2 <- tempfile(fileext = ".txt")
  on.exit(unlink(c(file1, file2)))

  writeLines("Median 12.3", file1)
  writeLines("Median 12.9", file2)

  comparator <- create_comparator(file1, file2)

  expect_no_warning(
    result <- comparator$vrf_details(config = config)
  )
  expect_true(grepl("[1]", result[[1]]$contents, fixed = TRUE))
})

################################################################################
# Highlighting of the omitted text
################################################################################

# returns the details comparison html for the given file contents
omit_details <- function(lines1, lines2, omit, level = "character") {
  file1 <- tempfile(fileext = ".txt")
  file2 <- tempfile(fileext = ".txt")
  on.exit(unlink(c(file1, file2)))

  writeLines(lines1, file1)
  writeLines(lines2, file2)

  config_local <- Config$new(FALSE)
  config_local$set("generic.level", level)

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_details(config = config_local, omit = omit)
  paste(as.character(result[[1]]$contents), collapse = "\n")
}

highlighted <- function(text) {
  paste0("<span class='diffobj-word-highlight ignore'>", text, "</span>")
}

test_that("Omitted text is highlighted and not replaced with the pattern", {
  omit <- "versicolor|Page [0-9]+ of [0-9]+"
  html <- omit_details(
    c("Title", "a versicolor b", "Page 1 of 2"),
    c("Title", "a versicolor c", "Page 1 of 3"),
    omit
  )

  expect_match(html, highlighted("versicolor"), fixed = TRUE)
  expect_match(html, highlighted("Page 1 of 2"), fixed = TRUE)
  expect_match(html, highlighted("Page 1 of 3"), fixed = TRUE)
  expect_no_match(html, omit, fixed = TRUE)
  expect_no_match(html, "[0-9]+", fixed = TRUE)
})

test_that("Omitted text is highlighted when split by changed words", {
  html <- omit_details(
    c("Title", "Page 1 of 2"),
    c("Title", "Page 1 of 3"),
    "Page [0-9]+ of [0-9]+",
    level = "word"
  )

  expect_match(html, highlighted("Page 1 of "), fixed = TRUE)
  expect_match(html, highlighted("2"), fixed = TRUE)
  expect_match(html, highlighted("3"), fixed = TRUE)
  expect_no_match(html, "diffobj-word (insert|delete)'>[23]<")
})

test_that("Omit pattern does not match the markup or the row numbers", {
  html <- omit_details("my class x", "my class y", "class")
  expect_match(html, paste("my", highlighted("class"), "x"), fixed = TRUE)
  expect_no_match(html, "<div <span", fixed = TRUE)

  html <- omit_details("abc x", "abc y", "[0-9]")
  expect_no_match(html, "class='ignore'", fixed = TRUE)
})

test_that("Omit pattern matches special characters", {
  html <- omit_details("p <0.05", "p <0.06", "p <0")
  expect_match(html, highlighted("p &lt;0"), fixed = TRUE)
})
