#' RtfFileComparator.R
#'
#' Specialiced comparator for RTF file comparison.
#' This comparator contains the custom handling for handling only RTF content
#' part for the comparison.
#'
#' @import striprtf
#'
#' @include TxtWithImagesComparator.R
#'
#' @examples
#'
#' # The normal way for creating a comparator would be to call the generic
#' # factory method verifyr2::create_comparator that will automatically create
#' # the correct comparator instance based on the file types.
#'
#' file1 <- 'my_file1.rtf'
#' file2 <- 'my_file2.rtf'
#' comparator <- verifyr2::create_comparator(file1, file2)
#'
#' # If needed, an explicit comparator can be created as well.
#'
#' file1 <- 'my_file1.rtf'
#' file2 <- 'my_file2.rft'
#' comparator <- RtfFileComparator$new(file1, file2)
#'
#' @export
#'
RtfFileComparator <- R6::R6Class(
  "RtfFileComparator",
  inherit = TxtWithImagesFileComparator,
  public = list(

    #' @description
    #' Method for getting the single file contents for the comparison. The
    #' method returns the file contents in two separate vectors inside a list.
    #' The first vector is the file contents and the second one is the file
    #' contents with the rows matching the omit string excluded. This method
    #' can be overwritten by more specialized comparator classes. This method
    #' is intended to be called only by the comparator classes in the processing
    #' and shouldn't be called directly by the user.
    #'
    #' For RtfComparator, only the RTF file content part is returned for
    #' comparison by default. If the 'rtf.header_footer' option is enabled,
    #' the page header text is added before and the page footer text after
    #' the content part.
    #'
    #' @param file   file for which to get the contents
    #' @param config configuration values
    #' @param omit   string pattern to omit from the comparison
    #'
    vrf_contents = function(file, config, omit) {
      self$vrf_open_debug("Rtf::vrf_contents", config)

      # Get the RTF text content
      contents <- self$safe_read_rtf(file = file)

      if ("yes" == super$vrf_option_value(config, "rtf.header_footer")) {
        self$vrf_add_debug("Including RTF header and footer contents")
        header_footer <- self$vrf_header_footer(file)
        contents <- c(header_footer$header, contents, header_footer$footer)
      }

      result   <- self$vrf_contents_inner(contents, config, omit)

      self$vrf_close_debug()
      result
    },

    #' @description
    #' "Abstract" method for getting the raw image hex vector array from the
    #' given source file.
    #'
    #' @param file   file for which to get the embedded image details
    #' @param config configuration values
    #'
    vrf_images = function(file, config) {
      self$vrf_open_debug("Rtf::vrf_images", config)

      # return empty list if embedded image processing is disabled
      if ("no" == super$vrf_option_value(config, "rtf.images")) {
        self$vrf_close_debug()
        return(list())
      }

      # return empty list if image processing is disabled
      if ("no" == super$vrf_option_value(config, "generic.images")) {
        self$vrf_close_debug()
        return(list())
      }

      result <- list()

      #  Read the RTF file embedded images
      rtf_content <- readLines(file, warn = FALSE)
      rtf_content <- paste(rtf_content, collapse = "\n")

      # regexp for finding the png pictures from the raw RTF content.
      pattern <- "\\\\pict\\\\pngblip[^{]+([A-Za-z0-9+/=]+)"
      matches <- stringr::str_extract_all(rtf_content, pattern)[[1]]

      if (length(matches) > 0) {
        for (index in seq_along(matches)) {
          split_parts <- strsplit(matches[index], " ")[[1]]
          base64_data_with_braces <- split_parts[2]
          base64_data <- strsplit(base64_data_with_braces, "}")[[1]][1]

          if (!is.na(base64_data) && nchar(base64_data) > 0) {
            raw_data <- self$hex2raw(base64_data)
            result <- c(result, list(raw_data))
          }
        }
      }

      self$vrf_close_debug()
      result
    },

    #' @description
    #' Method for getting the page header and footer text from an RTF file.
    #' striprtf skips the header and footer destinations entirely, so these
    #' groups are extracted from the raw RTF and converted separately.
    #' Repeated identical lines (e.g. the same header in every section) are only
    #' included once.
    #'
    #' @param file file for which to get the header and footer text
    #'
    vrf_header_footer = function(file) {
      text <- paste(readLines(file, warn = FALSE), collapse = "\n")

      list(
        header = rtf_destination_text(text, "header"),
        footer = rtf_destination_text(text, "footer")
      )
    },

    #' @description
    #' RTF content reading method with some fallback options to fix simple
    #' file content issues.
    #'
    #' @param file file for which to get the embedded image details
    #'
    safe_read_rtf = function(file) {
      tryCatch({
        striprtf::read_rtf(file)
      }, error = function(e) {
        txt <- readLines(file, warn = FALSE)

        if (!any(grepl("\\\\ansicpg0", txt, fixed = FALSE))) {
          stop(e)
        }

        txt_fixed  <- sub("\\\\ansicpg0", "\\\\ansicpg1252", txt)
        txt_single <- paste(txt_fixed, collapse = "\n")

        striprtf::strip_rtf(txt_single)
      })
    }
  )
)

# Extract the plain text from all the RTF groups of the given destination type
# (e.g. "header" also covers \headerl, \headerr and \headerf). The groups are
# located with brace depth matching on the raw RTF text and converted
# separately with striprtf, since striprtf drops these destinations.
rtf_destination_text <- function(text, destination) {
  start_pattern <- paste0("\\{\\\\", destination, "[lrf]?(?![A-Za-z])")
  starts <- gregexpr(start_pattern, text, perl = TRUE)[[1]]

  if (starts[1] == -1) {
    return(character(0))
  }

  # unescaped brace positions and the running brace depth after each brace
  braces <- gregexpr("(?<!\\\\)[{}]", text, perl = TRUE)[[1]]
  chars  <- substring(text, braces, braces)
  depth  <- cumsum(ifelse(chars == "{", 1, -1))

  code_page <- stringr::str_match(text, "\\\\ansicpg([0-9]+)")[, 2]
  prefix    <- if (is.na(code_page)) "" else paste0("\\ansicpg", code_page, " ")

  result <- character(0)

  for (start in starts) {
    index <- match(start, braces)

    if (is.na(index)) {
      next
    }

    # group ends at the first later brace that returns to the outer depth
    after <- which(seq_along(braces) > index & depth == depth[index] - 1)

    if (length(after) == 0) {
      next
    }

    group <- substr(text, start, braces[after[1]])

    # drop the destination control word so that striprtf keeps the text
    group <- sub(start_pattern, "{", group, perl = TRUE)
    lines <- striprtf::strip_rtf(paste0("{\\rtf1\\ansi", prefix, group, "}"))
    lines <- trimws(lines)
    result <- c(result, lines[lines != ""])
  }

  unique(result)
}
