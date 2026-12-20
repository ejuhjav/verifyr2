
base   <- "test_outputs/rtf"
config <- Config$new(FALSE)

################################################################################
# Generic file existence checks
################################################################################

test_that(paste(
  "Returns 'File(s) not available; unable to compare.'",
  "if one file does not exist"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "nonexisting.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, "File(s) not available; unable to compare.")
})

################################################################################
# WITHOUT omits
################################################################################

test_that(paste(
  "Returns 'No differences.' for identical files"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'Different number of lines in compared content.'",
  "for files with additional line in the content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'Different number of lines in compared content.'",
  "for files with additional line in the content"
), {
  file1 <- testthat::test_path(base, "addition_one_row_content.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'No differences.'",
  "for files with additional line in the footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'No differences.'",
  "for files with additional line in the footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s).'",
  "for files with a single different row in content"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, "File content has changes in 1 place(s).")
})

test_that(paste(
  "Returns 'No differences.'",
  "for files with a single different row in footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'File content has changes in 2 place(s).'",
  "for files with two different rows in content"
), {
  file1 <- testthat::test_path(base, "changes_two_rows_content.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, "File content has changes in 2 place(s).")
})

test_that(paste(
  "Return 'No differences.'",
  "for files with two different rows in footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_two_rows_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

################################################################################
# WITH omits
################################################################################

test_that(paste(
  "Returns 'No differences.'",
  "with 'omit' parameter that is not present in either file"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "copy.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "Nothing")

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Return 'No differences.'",
  "with 'omit' catching the one row cells in changed rows in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "setosa")

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'No differences.'",
  "with 'omit' catching the row name cell in additional row in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "setosa")

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'No differences.'",
  "with 'omit' catching the two row cells in additional row in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_two_rows_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "unknown")

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'Different number of lines in compared content.'",
  "with 'omit' catching one of the row cells in additional row in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_two_rows_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "unknown1")

  expect_false(result$match)
  expect_equal(result$message, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s).'",
  "with 'omit' catching one of the row cells in changed rows in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_two_rows_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "setosa")

  expect_false(result$match)
  expect_equal(result$message, "File content has changes in 1 place(s).")
})

################################################################################
# CONTENT comparison with images
################################################################################

test_that(paste(
  "Returns 'No differences. No differences in embedded images.'",
  "for identical files"
), {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_true(result$match)
  expect_equal(
    result$message,
    "No differences. No differences in embedded images."
  )
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s). 1/1 embedded images",
  "have differences.' for files with a single different row in content",
  "and differences in the single embedded image"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "File content has changes in 1 place(s).",
    "1/1 embedded images have differences."
  ))
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s)' for files with",
  "with a single different row in content and differences in the single",
  "embedded image (images disabled)"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.images", "no")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, "File content has changes in 1 place(s).")
})

################################################################################
# CONTENT comparison with images - magick library not available
################################################################################

test_that(paste(
  "Returns 'File content has changes in 1 place(s)' for files with",
  "with a single different row in content and differences in the single",
  "embedded image (images disabled)"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.images", "no")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, "File content has changes in 1 place(s).")
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s).' for files with a single",
  "different row in content and embedded image differences with magick",
  "library not available"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  # mock the magick available method to return false to replicate situation
  # that magick library is not installed.
  local_mocked_bindings(
    check_magick_available = function() FALSE
  )

  config_local <- Config$new(FALSE)

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "File content has changes in 1 place(s)."
  ))
})

################################################################################
# Corrupted RTF files
################################################################################

test_that(paste(
  "Returns 'File content has changes in 5 place(s).' for corrupted",
  "RTF files"
), {
  file1 <- testthat::test_path(base, "changes_five_rows_content_corrupted.rtf")
  file2 <- testthat::test_path(base, "base_corrupted.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "File content has changes in 5 place(s)."
  ))
})

################################################################################
# Header and footer comparison (rtf.header_footer option)
################################################################################

test_that(paste(
  "Returns differences for files with a different row in footer",
  "when header and footer comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_footer.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.header_footer", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'No differences.' for footer changes that match the omit",
  "pattern when header and footer comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_footer.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.header_footer", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(
    config = config_local,
    omit   = "generated"
  )

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that(paste(
  "Returns 'No differences.' for identical files",
  "when header and footer comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "copy.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.header_footer", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_true(result$match)
  expect_equal(result$message, "No differences.")
})

test_that("Header and footer text is extracted from the raw RTF", {
  file <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file, file)
  result     <- comparator$vrf_header_footer(file)

  expect_equal(result$header, "Page  of")
  expect_equal(result$footer, c(
    "Test RTF file generated 2024-02-06",
    "For verifyr2 testing purposes"
  ))
})

################################################################################
# Error handling
################################################################################

test_that(paste(
  "Returns 'Error reading file contents: ...' when the comparison fails"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "copy.rtf")

  FailingComparator <- R6::R6Class(
    "FailingComparator",
    inherit = RtfFileComparator,
    public = list(
      vrf_summary_inner = function(config, omit) {
        stop("test failure")
      }
    )
  )

  comparator <- FailingComparator$new(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, "Error reading file contents: test failure")
})

################################################################################
# Embedded image text comparison (generic.images_text option)
################################################################################

# These tests run the real OCR library on example figures (no mocking).
test_that("Returns image text differences when the text in an image changes", {
  file1 <- testthat::test_path(base, "image_text_base.rtf")
  file2 <- testthat::test_path(base, "image_text_changed.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("generic.images_text", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "No differences.",
    "1/1 embedded images have differences.",
    "1/1 embedded images have text differences."
  ))
})

test_that("Returns no image text differences when only the colour changes", {
  file1 <- testthat::test_path(base, "image_text_base.rtf")
  file2 <- testthat::test_path(base, "image_text_same_new_colour.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("generic.images_text", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "No differences.",
    "1/1 embedded images have differences.",
    "0/1 embedded images have text differences."
  ))
})

test_that("Image text rows matching the omit pattern are ignored", {
  file1 <- testthat::test_path(base, "image_text_base.rtf")
  file2 <- testthat::test_path(base, "image_text_changed.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("generic.images_text", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local, omit = "Average")

  expect_false(result$match)
  expect_equal(result$message, paste(
    "No differences.",
    "1/1 embedded images have differences.",
    "0/1 embedded images have text differences."
  ))
})

test_that(paste(
  "Does not compare image text when image text comparison is disabled"
), {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "File content has changes in 1 place(s).",
    "1/1 embedded images have differences."
  ))
})

test_that("Image text comparison is not done without tesseract", {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")

  local_mocked_bindings(
    check_tesseract_available = function() FALSE
  )

  config_local <- Config$new(FALSE)
  expect_equal(config_local$get("generic.images_text"), "no")
  schema_item <- config_local$get_schema_item("generic.images_text")
  expect_equal(schema_item$options, "no")

  # even if set explicitly, OCR is skipped when tesseract is not available
  config_local$set("generic.images_text", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_false(result$match)
  expect_equal(result$message, paste(
    "File content has changes in 1 place(s).",
    "1/1 embedded images have differences."
  ))
})

test_that("OCR text lines are cleaned from graphical symbols", {
  lines <- c(
    "—— Group A (average 26.1)",
    "■ Group B",
    "Result 0.0021",
    "T T T T T T T",
    "5 10 15 20 25 30 35",
    "Difference −1.5 (−2.0, 1.2)",
    "x ≤ 0.001",
    "",
    "n = 104"
  )

  expect_equal(clean_ocr_lines(lines), c(
    "Group A (average 26.1)",
    "Group B",
    "Result 0.0021",
    "5 10 15 20 25 30 35",
    "Difference -1.5 (-2.0, 1.2)",
    "x <= 0.001",
    "n = 104"
  ))
})

test_that("OCR text cleaning keeps letters, numbers and symbols", {
  lines <- c(
    "Volume 10l", "Port IO5", "Code 5O2", "Cost $10", "Cost €10", "Angle 20°",
    "5 ± 2", "file_name", "Ready?"
  )

  expect_equal(clean_ocr_lines(lines), lines)
})
