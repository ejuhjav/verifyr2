
base1 <- "test_outputs/bin"
base2 <- "test_outputs/rtf"

################################################################################
# Generic file existence checks
################################################################################

test_that("returns null if both of the folders do not exist", {
  folder1 <- testthat::test_path("test_outputs/nonexisting_folder1")
  folder2 <- testthat::test_path("test_outputs/nonexisting_folder2")

  result <- list_folder_files(folder1, folder2)
  expect_null(result)
})

test_that("returns null if one of the folders does not exist", {
  folder1 <- testthat::test_path(base1)
  folder2 <- testthat::test_path("test_outputs/nonexisting_folder2")

  result <- list_folder_files(folder1, folder2)
  expect_null(result)
})

################################################################################
# Successfull cases
################################################################################

test_that("Returns tibble when both folders exist", {
  folder1 <- testthat::test_path(base1)
  folder2 <- testthat::test_path(base2)

  result <- list_folder_files(folder1, folder2)

  expect_s3_class(result, "tbl_df")
  expect_named(result, c("file1", "file2"))
})

test_that("Leaves out office lock and temporary files", {
  folder1 <- file.path(tempdir(), "lock_test_folder1")
  folder2 <- file.path(tempdir(), "lock_test_folder2")
  dir.create(folder1, showWarnings = FALSE)
  dir.create(folder2, showWarnings = FALSE)
  on.exit(unlink(c(folder1, folder2), recursive = TRUE))

  for (folder in c(folder1, folder2)) {
    file.create(file.path(folder, "t_14_1.rtf"))
    file.create(file.path(folder, "~$t_14_1.rtf"))
    file.create(file.path(folder, ".~lock.t_14_1.rtf#"))
  }

  result <- list_folder_files(folder1, folder2)

  expect_equal(nrow(result), 1)
  expect_equal(basename(result$file1), "t_14_1.rtf")
  expect_equal(basename(result$file2), "t_14_1.rtf")
})
