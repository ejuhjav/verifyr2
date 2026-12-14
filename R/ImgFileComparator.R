#' ImgFileComparator.R
#'
#' Specialiced comparator for image file (jpg, jpef, png)  comparison.
#' This comparator contains the custom handling for handling only img content
#' part for the comparison.
#'
#' @import base64enc
#' @import htmltools
#'
#' @include BinaryFileComparator.R
#'
#' @field image1_raw extracted raw data for image1.
#' @field image2_raw extracted raw data for image2.
#'
#' @examples
#'
#' # The normal way for creating a comparator would be to call the generic
#' # factory method verifyr2::create_comparator that will automatically create
#' # the correct comparator instance based on the file types.
#'
#' file1 <- 'my_file1.jpg'
#' file2 <- 'my_file2.jpg'
#' comparator <- verifyr2::create_comparator(file1, file2)
#'
#' # If needed, an explicit comparator can be created as well.
#'
#' file1 <- 'my_file1.png'
#' file2 <- 'my_file2.png'
#' comparator <- ImgFileComparator$new(file1, file2)
#'
#' # This comparator has also second explicit creation method that is used
#' # by the library for processing embedded image contents.
#'
#' image1_raw <- 'raw hex vector data'
#' image2_raw <- 'raw hex vector data'
#' comparator <- ImgFileComparator$new(NULL, NULL, image1_raw, image2_raw)
#'
#' @export
#'
# Disable cyclomatic complexity lint for the R6 class definition as lintr
# considers the whole class definition as a single function.
#
# nolint start: cyclocomp_linter
ImgFileComparator <- R6::R6Class(
  "ImgFileComparator",
  inherit = BinaryFileComparator,
  public = list(
    image1_raw = NULL,
    image2_raw = NULL,

    #' @description
    #' Initialize a ImgFileComparator instance
    #'
    #' @param file1 First file to compare.
    #' @param file2 Second file to compare.
    #' @param raw1  First image in raw format to compare.
    #' @param raw2  Second image in raw format to compare.
    #'
    initialize = function(
      file1 = NULL,
      file2 = NULL,
      raw1  = NULL,
      raw2  = NULL
    ) {
      self$image1_raw <- raw1
      self$image2_raw <- raw2
      super$initialize(file1, file2)
    },

    #' @description
    #' Method for comparing the inner part for the details query. This method
    #' can be overwritten by more specialized comparator classes. This method is
    #' intended to be called only by the comparator classes in the processing
    #' and shouldn't be called directly by the user.
    #'
    #' @param config configuration values
    #' @param omit   string pattern to omit from the comparison
    #'
    vrf_details_inner = function(config, omit) {
      self$vrf_open_debug("Img::vrf_details_inner", config)

      if ("no" == super$vrf_option_value(config, "generic.images")) {
        result <- list(
          list(
            type = "text",
            contents = "Image comparison disabled; no comparison done."
          )
        )

        self$vrf_close_debug()
        return(result)
      }

      if (is.null(self$image1_raw) || is.null(self$image2_raw)) {
        result <- self$vrf_details_inner_from_files(config, omit)

        self$vrf_close_debug()
        return(result)
      }

      result <- self$vrf_details_inner_from_raw(config, omit)

      self$vrf_close_debug()
      result
    },

    #' @description
    #' Internal method for comparing the earlier populated raw image contents in
    #' details and generating the difference highlight image in case differences
    #' are found. If the 'generic.images_text' option is enabled, the text
    #' inside the changed images is read with OCR and the text differences are
    #' shown below the images.
    #'
    #' @param config configuration values
    #' @param omit   string pattern to omit from the image text comparison
    #*
    vrf_details_inner_from_raw = function(config, omit = NULL) {
      self$vrf_open_debug("Img::vrf_details_inner_from_raw", config)

      png_prefix <- "data:image/png;base64,"
      image1_raw <- self$image1_raw
      image2_raw <- self$image2_raw
      image3_base64 <- NULL

      if (!identical(image1_raw, image2_raw)) {
        image1 <- magick::image_read(image1_raw)
        image2 <- magick::image_read(image2_raw)

        diff      <- magick::image_compare(image1, image2, metric = "AE")
        highlight <- magick::image_composite(image1, diff, operator = "atop")

        image3_raw    <- magick::image_write(highlight, format = "png")
        image3_base64 <- paste0(png_prefix, base64enc::base64encode(image3_raw))
      }

      image1_base64 <- paste0(png_prefix, base64enc::base64encode(image1_raw))
      image2_base64 <- paste0(png_prefix, base64enc::base64encode(image2_raw))

      contents <- self$vrf_render_image_diff(
        image1_base64,
        image2_base64,
        image3_base64
      )

      # OCR text comparison is only done for changed images. The text diff is
      # included in the same image result item so that it's displayed together
      # with the image highlight.
      if (!is.null(image3_base64) && image_text_enabled(config)) {
        self$vrf_add_debug("Comparing image text with OCR")
        contents <- htmltools::tagList(
          contents,
          self$vrf_render_text_diff(config, omit)
        )
      }

      result <- list(
        type     = "image",
        contents = contents
      )

      self$vrf_close_debug()
      list(result)
    },

    #' @description
    #' Method for comparing the inner part for the details query with the file
    #' names as the base arguments. This is a part of a group of image
    #' processing functions that work with different image abstractions (file,
    #' image, raw image). These methods are intended to improve the performance
    #' so that best suiting method version can be used depending on what data is
    #' available from the earlier method calls to the same comparator instance.
    #'
    #' @param config configuration values
    #' @param omit   string pattern to omit from the image text comparison
    #'
    vrf_details_inner_from_files = function(config, omit = NULL) {
      self$vrf_open_debug("Img::vrf_details_inner_from_files", config)

      file1_size <- file.info(self$file1)$size
      self$image1_raw <- readBin(self$file1, what = "raw", n = file1_size)

      file2_size <- file.info(self$file2)$size
      self$image2_raw <- readBin(self$file2, what = "raw", n = file2_size)

      result <- self$vrf_details_inner_from_raw(config, omit)

      self$vrf_close_debug()
      result
    },

    #' @description
    #' Method for rendering the OCR text comparison of the two raw images as
    #' a side-by-side text difference.
    #'
    #' @param config configuration values
    #' @param omit   string pattern to omit from the image text comparison
    #'
    vrf_render_text_diff = function(config, omit = NULL) {
      text1 <- image_text_lines(self$image1_raw)
      text2 <- image_text_lines(self$image2_raw)

      if (identical(omit_lines(text1, omit), omit_lines(text2, omit))) {
        return(htmltools::tags$div(
          class = "custom-img-diffobj-text",
          htmltools::tags$p("Image text (OCR): no differences.")
        ))
      }

      my_finalizer_with_omit <- function(x, x.chr) {
        my_finalizer(x, x.chr, omit)
      }

      style <- diffobj::StyleHtmlLightRgb(
        html.output = "diff.w.style",
        finalizer = my_finalizer_with_omit
      )

      diff_print <- diffobj::diffChr(
        text1,
        text2,
        tar.banner = "Image version 1 text",
        cur.banner = "Image version 2 text",
        context = -1,
        style = style,
        mode = "sidebyside",
        word.diff = ("word" == self$vrf_option_value(config, "generic.level"))
      )

      htmltools::tags$div(
        class = "custom-img-diffobj-text",
        htmltools::tags$p("Image text (OCR) differences:"),
        htmltools::HTML(as.character(diff_print))
      )
    },

    #' @description
    #' Inherited method for indicating whether detailed comparison is available
    #' with the current comparator. Returns an empty string if the comparator is
    #' is supported, otherwise a string that will be concatenated with the
    #' summary string.
    #'
    #' @param config configuration values
    #'
    vrf_details_supported = function(config) {
      if ("no" == super$vrf_option_value(config, "generic.images")) {
        return("Image details comparison disabled.")
      }
      ""
    },

    #' @description
    #' Method for rendering image differences as HTML.
    #'
    #' @param image1 first image as base64 decoded string
    #' @param image2 second image as base64 decoded string
    #' @param image3 differences image as base64 decoded string
    #'
    vrf_render_image_diff = function(image1, image2, image3) {
      image3_display <- if (!is.null(image3)) {
        htmltools::tags$img(
          src = image3,
          alt = "Difference Image"
        )
      } else {
        htmltools::tags$div(
          class = "custom-img-diffobj-image-display-empty",
          htmltools::tags$div(
            "No differences"
          )
        )
      }

      htmltools::tags$div(
        class = "custom-img-diffobj-wrapper",

        # Top labels row
        htmltools::tags$div(
          class = "custom-img-diffobj-container top",
          htmltools::tags$div(
            class = "custom-img-diffobj-display-wrapper",
            htmltools::tags$div(
              class = "custom-img-diffobj-image custom-img-diffobj-img1",
              htmltools::tags$span("Image version 1")
            )
          ),
          htmltools::tags$div(
            class = "custom-img-diffobj-display-wrapper",
            htmltools::tags$div(
              class = "custom-img-diffobj-image custom-img-diffobj-img2",
              htmltools::tags$span("Image version 2")
            )
          ),
          htmltools::tags$div(
            class = "custom-img-diffobj-display-wrapper",
            htmltools::tags$div(
              class = "custom-img-diffobj-image custom-img-diffobj-img3",
              htmltools::tags$span("Image difference")
            )
          )
        ),

        # Bottom images row
        htmltools::tags$div(
          class = "custom-img-diffobj-container bottom",
          htmltools::tags$div(
            class = "custom-img-diffobj-display-wrapper",
            htmltools::tags$div(
              class = "custom-img-diffobj-image-display",
              htmltools::tags$img(
                src = image1,
                alt = "Image1"
              )
            )
          ),
          htmltools::tags$div(
            class = "custom-img-diffobj-display-wrapper",
            htmltools::tags$div(
              class = "custom-img-diffobj-image-display",
              htmltools::tags$img(
                src = image2,
                alt = "Image2"
              )
            )
          ),
          htmltools::tags$div(
            class = "custom-img-diffobj-display-wrapper",
            htmltools::tags$div(
              class = "custom-img-diffobj-image-display",
              image3_display
            )
          )
        )
      )
    }
  )
)
# nolint end: cyclocomp_linter

# Read the text from a raw image with OCR. The image is converted to grayscale
# and enlarged before OCR, which improves recognition of the small annotation
# text typical in figures. Returns the cleaned non-empty text lines.
image_text_lines <- function(raw) {
  image <- magick::image_read(raw)
  image <- magick::image_convert(image, colorspace = "gray")
  image <- magick::image_resize(image, "200%")

  text <- image_ocr_text(image)

  clean_ocr_lines(strsplit(text, "\n", fixed = TRUE)[[1]])
}

# Run OCR on a magick image (separate function so that it can be mocked).
image_ocr_text <- function(image) {
  magick::image_ocr(image)
}

# Clean OCR text lines so that the comparison focuses on the readable text and
# numbers rather than OCR noise:
# - typographic symbols are mapped to plain ones (unicode minus to "-", "<=")
# - other symbols, such as legend line glyphs read from plot lines and
#   markers, are removed
# - letters misread inside numbers are corrected (O to 0, l/I to 1)
# - lines made only of single characters (e.g. axis ticks read as "T T T")
#   are dropped
clean_ocr_lines <- function(lines) {
  lines <- enc2utf8(as.character(lines))

  # map typographic symbols to plain equivalents
  lines <- gsub("[\u2212\u2013\u2014]", "-", lines, perl = TRUE)
  lines <- gsub("\u2264", "<=", lines, perl = TRUE)
  lines <- gsub("\u2265", ">=", lines, perl = TRUE)

  # remove symbols outside letters, digits and common statistics punctuation
  symbols <- "[^\\p{L}\\p{N}\\s.,:;%=<>()\\[\\]+*/'-]"
  lines   <- gsub(symbols, " ", lines, perl = TRUE)

  # remove dashes left over from legend line glyphs at the start of a line
  lines <- sub("^[\\s-]+(?=\\p{L})", "", lines, perl = TRUE)

  # correct letters misread inside numbers, e.g. "0.O5" -> "0.05"
  lines <- vapply(lines, fix_ocr_numbers, character(1), USE.NAMES = FALSE)

  lines <- trimws(gsub("\\s+", " ", lines, perl = TRUE))

  # drop empty lines and lines made only of single characters
  single <- grepl("^(\\S( \\S)*)?$", lines, perl = TRUE) & !grepl("\\d", lines)
  lines[!single]
}

# Correct O/o to 0 and l/I to 1 in number-like parts of the line that contain
# at least one digit (letters inside words, e.g. "CI", are left as they are).
fix_ocr_numbers <- function(line) {
  pattern <- "(?<!\\p{L})[0-9OolI][0-9OolI.,]*(?!\\p{L})"
  matches <- gregexpr(pattern, line, perl = TRUE)

  regmatches(line, matches) <- lapply(regmatches(line, matches), function(x) {
    fix <- grepl("[0-9]", x)
    x[fix] <- chartr("OolI", "0011", x[fix])
    x
  })

  line
}

# Remove the lines matching the omit pattern (if given).
omit_lines <- function(lines, omit) {
  if (is.null(omit) || "" == paste0(omit)) {
    return(lines)
  }

  stringr::str_subset(lines, paste0(omit), negate = TRUE)
}
