#' Call for shiny example where the user can test verifyr2 package functions
#'
#' @include Config.R
#'
#' \code{verifyr2::run_example} returns simple Shiny App where user can see how
#' the verifyr2 functions work

if (!"verifyr2" %in% loadedNamespaces()) {
  library(verifyr2)
}

# initialize the configuration and possible debug override option
config <- verifyr2::Config$new()
debug  <- getOption("verifyr2.debug", default = FALSE)

if (isTRUE(debug)) {
  config$set("generic.debug", "yes")
}

# ==============================================================================
# Custom input functions
# ==============================================================================

# preset options for the omit rows input; users can also type their own
# regular expressions. multiple selections are combined with "|". the presets
# are kept few, domain neutral and specific enough to not match actual data.
omit_presets <- c(
  "example files: iris species" = "versicolor",
  "page numbering"              = "Page [0-9]+ of [0-9]+",
  "date with time"              = paste0(
    "[0-9]{4}-[0-9]{2}-[0-9]{2}[ T]",
    "[0-9]{2}:[0-9]{2}"
  )
)

# show the regular expression itself together with the short description
names(omit_presets) <- paste0(omit_presets, " (", names(omit_presets), ")")

vrf_omit_input <- function(input_id) {
  shiny::selectizeInput(
    input_id,
    "Omit rows with text (regex)",
    choices  = omit_presets,
    selected = "versicolor",
    multiple = TRUE,
    options  = list(create = TRUE, placeholder = "Select or type text to omit")
  )
}

collapse_patterns <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return("")
  }

  paste(x, collapse = "|")
}

# file pair choices for the "Files to compare" checklist; files that exist in
# only one of the folders are highlighted so that the user can see the gap
file_pair_choices <- function(folder1, folder2, pattern) {
  files <- verifyr2::list_folder_files(folder1, folder2, pattern)

  if (is.null(files) || nrow(files) == 0) {
    return(list(names = list(), values = character(0), only1 = 0, only2 = 0))
  }

  files  <- sort_files(files)
  values <- pair_names(files)
  labels <- lapply(seq_along(values), function(i) {
    if (is.na(files$file2[i])) {
      file_item_label(values[i], "only1")
    } else if (is.na(files$file1[i])) {
      file_item_label(values[i], "only2")
    } else {
      file_item_label(values[i])
    }
  })

  list(
    names  = labels,
    values = values,
    only1  = sum(is.na(files$file2)),
    only2  = sum(is.na(files$file1))
  )
}

file_item_label <- function(name, only = NULL) {
  ext <- tools::file_ext(name)

  shiny::span(
    class = paste("vrf-file", if (!is.null(only)) paste0("vrf-", only)),
    title = name,
    shiny::span(class = "vrf-file-name", name),
    if (ext != "") shiny::span(class = "vrf-file-ext", ext),
    if (identical(only, "only1")) {
      shiny::span(class = "vrf-file-tag", "only in folder 1")
    },
    if (identical(only, "only2")) {
      shiny::span(class = "vrf-file-tag", "only in folder 2")
    }
  )
}

# toggle button for filtering the "Files to compare" checklist; disabled when
# there are no files to show
files_filter_button <- function(only, label, count) {
  shiny::tags$button(
    type           = "button",
    class          = "btn btn-xs btn-default vrf-legend",
    title          = "Click to show only these files, click again to show all",
    `data-filter`  = paste0("vrf-", only),
    `aria-pressed` = "false",
    disabled       = if (count == 0) NA,
    shiny::span(class = paste0("vrf-legend-dot vrf-dot-", only)),
    paste0(label, " (", count, ")")
  )
}

pair_names <- function(files) {
  basename(dplyr::coalesce(files$file1, files$file2))
}

# natural sort by file name (file2 before file10); used for both the "Files to
# compare" checklist and the summary table so that the order is the same
sort_files <- function(files) {
  natural_key <- function(x) {
    parts <- strsplit(x, "(?<=\\D)(?=\\d)|(?<=\\d)(?=\\D)", perl = TRUE)[[1]]
    nums  <- suppressWarnings(as.numeric(parts))
    paste(
      ifelse(is.na(nums), parts, sprintf("%020.0f", nums)), collapse = "\t"
    )
  }

  files[order(vapply(pair_names(files), natural_key, character(1))), ]
}

# file name pattern choices from the file extensions in the two folders;
# multiple selections are combined with "|"
file_pattern_choices <- function(folder1, folder2) {
  files <- c(list.files(folder1), list.files(folder2))
  exts  <- sort(unique(tools::file_ext(files)))
  exts  <- exts[exts != ""]

  stats::setNames(paste0("\\.", exts, "$"), paste0("*.", exts))
}

vrf_folder_input <- function(input_id, label, value = "", ...) {
  label_class  <- "control-label"
  input_class  <- "shiny-input-text form-control"
  folder_value <- system.file(value, package = "verifyr2")

  shiny::div(class = "form-group form-group-custom shiny-input-container",
    shinyFiles::shinyDirButton(
      paste0(input_id, "_select"),
      NULL,
      "Select folder",
      icon = shiny::icon("folder-open")
    ),

    shiny::tags$label(
      label,
      `for` = input_id,
      class = label_class
    ),

    shiny::tags$input(
      id    = input_id,
      type  = "text",
      class = input_class,
      value = folder_value,
      ...
    ),
  )
}

vrf_file_input <- function(input_id, label, value = "", ...) {
  label_class <- "control-label"
  input_class <- "shiny-input-text form-control"
  file_value  <- system.file(value, package = "verifyr2")

  shiny::div(class = "form-group form-group-custom shiny-input-container",
    shinyFiles::shinyFilesButton(
      paste0(input_id, "_select"),
      NULL,
      "Select file",
      FALSE,
      icon = shiny::icon("folder-open")
    ),

    shiny::tags$label(
      label,
      `for` = input_id,
      class = label_class
    ),

    shiny::tags$input(
      id    = input_id,
      type  = "text",
      class = input_class,
      value = file_value,
      ...
    ),
  )
}

# ==============================================================================
# Interface definition
# ==============================================================================

javascript_additions <- function() {
  shiny::tags$head(
    shiny::tags$script(htmltools::HTML("
      Shiny.addCustomMessageHandler('highlightRow', function(message) {
        $('.dataTable tr').removeClass('row_highlighted');
        $('.dataTable #process_' + message.row_id)
          .closest('tr')
          .addClass('row_highlighted');
      });
    "))
  )
}

page_icon <- function() {
  shiny::tags$head(
    shiny::tags$link(rel = "icon", type = "image/x-icon", href = "verifyr2.ico")
  )
}

search_container <- function() {
  shiny::div(
    shiny::headerPanel("File content comparison"),
    shiny::wellPanel(
      shiny::tabsetPanel(id = "compare_tabs",
        shiny::tabPanel("Compare folder contents", value = "tabs_folder",
          shiny::fluidRow(
            shiny::column(6,
              vrf_folder_input(
                "folder1",
                "Folder 1",
                "/extdata/base_files"
              ),

              vrf_folder_input(
                "folder2",
                "Folder 2",
                "/extdata/compare_files"
              ),
            ),
            shiny::column(6,
              vrf_omit_input("omit_rows"),

              shiny::selectizeInput(
                "file_name_pattern",
                "File Name Pattern",
                choices  = NULL,
                multiple = TRUE,
                options  = list(create = TRUE, placeholder = "All files")
              ),
            ),
          ),
          shiny::fluidRow(
            shiny::column(12,
              shiny::div(class = "vrf-files-panel",
                shiny::div(class = "vrf-files-header",
                  shiny::span(class = "vrf-files-title", "Files to compare"),
                  shiny::uiOutput("files_count", inline = TRUE),
                  shiny::uiOutput("files_legend", inline = TRUE),
                  shiny::span(class = "vrf-files-actions",
                    shiny::tags$input(
                      type        = "search",
                      class       = "form-control input-sm vrf-files-search",
                      placeholder = "Search files"
                    ),
                    shiny::tags$button(
                      type  = "button",
                      class = "btn btn-xs btn-default vrf-files-select",
                      title = "Tick all files currently shown",
                      "Select all"
                    ),
                    shiny::tags$button(
                      type  = "button",
                      class = "btn btn-xs btn-default vrf-files-clear",
                      title = "Untick all files currently shown",
                      "Clear"
                    )
                  )
                ),
                shiny::div(class = "vrf-files-filter-note"),
                shiny::div(class = "vrf-files-body",
                  shiny::checkboxGroupInput(
                    "files_selected",
                    label   = NULL,
                    choices = character(0)
                  )
                )
              )
            ),
          ),
        ),
        shiny::tabPanel("Compare specific files", value = "tabs_file",
          shiny::fluidRow(
            shiny::column(6,
              vrf_file_input(
                "file1",
                "File 1",
                "/extdata/base_files/file2_additional_rows.rtf"
              ),

              vrf_file_input(
                "file2",
                "File 2",
                "/extdata/compare_files/file3_changed_rows.rtf"
              ),
            ),
            shiny::column(6,
              vrf_omit_input("omit_file_rows"),
            ),
          ),
        ),
      ),
      shiny::fluidRow(
        shiny::column(12,
          shiny::actionButton("go", "Go"),
          shiny::actionButton("configure", "Configure"),
        ),
      ),
    ),
  )
}

summary_container <- function() {
  shiny::column(12,
    shiny::h2("Summary comparison (vrf_summary):"),
    DT::dataTableOutput("summary_out"),
    shiny::textOutput("summary_text_output"),
    shiny::downloadButton(
      "download_csv",
      "Download Comparison Results as CSV"
    ),
    shiny::downloadButton(
      "download_html",
      "Download Comparison Report as HTML"
    ),
  )
}

details_container <- function() {
  shiny::column(12,
    shiny::h2("Details comparison (vrf_details):"),
    shiny::fluidRow(
      shiny::column(6,
        shiny::downloadLink(
          "file1_link",
          shiny::textOutput("file1_link_output")
        ),
      ),
      shiny::column(6,
        shiny::downloadLink(
          "file2_link",
          shiny::textOutput("file2_link_output")
        ),
      ),
    ),
    shiny::tabsetPanel(id = "details_tabs",
      shiny::tabPanel("Summary contents", value = "tabs_details_summary",
        shiny::htmlOutput("details_out_summary"),
      ),
      shiny::tabPanel("Full file contents", value = "tabs_details_full",
        shiny::htmlOutput("details_out_full"),
      ),
    ),
    shiny::htmlOutput("details_out_generic"),
    shiny::textOutput("details_text_output"),
    shiny::fluidRow(
      id = "comparison_comments_container",
      shiny::column(12,
        shiny::textAreaInput(
          "details_out_comments",
          "Comments",
          width = "100%"
        ),

        shiny::actionButton("save_comments", "Save comments"),
        shiny::actionButton("clear_comments", "Clear comments"),
      ),
    ),
  )
}

ui <- shiny::fluidPage(
  shinyjs::useShinyjs(),
  shiny::includeCSS("styles.css"),
  shiny::includeCSS("image_diff_styles.css"),
  shiny::includeScript("files_filter.js"),
  javascript_additions(),
  page_icon(),
  search_container(),
  shiny::fluidRow(
    summary_container(),
    details_container(),
  ),
)

# ==============================================================================
# Server helper functions
# ==============================================================================

update_download_links <- function(output, row, file1_link, file2_link) {
  file1_link("")
  file2_link("")

  if (!is.na(row$file1)) {
    filename <- basename(row$file1)
    file1_link(paste0("Open ", row$file1))
    output$file1_link <- shiny::downloadHandler(
      filename = function() {
        paste0("old_", filename)
      },
      content = function(file) {
        file.copy(paste0(row$file1), file)
      }
    )
  }

  if (!is.na(row$file2)) {
    filename <- basename(row$file2)
    file2_link(paste0("Open ", row$file2))
    output$file2_link <- shiny::downloadHandler(
      filename = function() {
        paste0("new_", filename)
      },
      content = function(file) {
        file.copy(paste0(row$file2), file)
      }
    )
  }
}

# Helper method for getting the comparator related to specific row index
# or creating a new comparator instance if one is not found from local
# storage.
get_comparator <- function(row_index, file1, file2, comparators_rv) {
  row_index_str <- as.character(row_index)
  cache <- comparators_rv()

  if (row_index_str %in% names(cache)) {
    return(cache[[row_index_str]])
  }

  comparator <- verifyr2::create_comparator(file1, file2)
  cache[[row_index_str]] <- comparator
  comparators_rv(cache)

  comparator
}

update_details_comparison <- function(
  input,
  output,
  session,
  config_param,
  row,
  row_index,
  mode,
  omit,
  comparators_rv
) {
  file1 <- paste0(row[1])
  file2 <- paste0(row[2])

  options <- config_param$clone(deep = TRUE)
  options$set("details.mode", mode)

  # empty and hide the display elements by default before redrawing the contents
  set_visibility("details_tabs", FALSE)

  output$details_out_summary <- shiny::renderUI({
    shiny::HTML("")
  })

  output$details_out_full <- shiny::renderUI({
    shiny::HTML("")
  })

  output$details_out_generic <- shiny::renderUI({
    shiny::HTML("")
  })

  shiny::withProgress(
    message = "Processing comparison details...",
    value = 0,
    {
      comparator <- get_comparator(row_index, file1, file2, comparators_rv)
      details <- comparator$vrf_details(
        omit   = omit,
        config = options
      )

      shiny::incProgress(1)
    }
  )

  lapply(seq_along(details), function(index) {
    instance_data <- details[[index]]

    if ("text" == instance_data$type) {
      set_visibility("details_tabs", TRUE)

      if ("full" == mode) {
        output$details_out_full <- shiny::renderUI({
          shiny::HTML(
            as.character(
              instance_data$content
            )
          )
        })
      } else {
        output$details_out_summary <- shiny::renderUI({
          shiny::HTML(
            as.character(
              instance_data$content
            )
          )
        })
      }
    }
  })

  output$details_out_generic <- shiny::renderUI({
    lapply(seq_along(details), function(index) {
      instance_data <- details[[index]]

      if ("image" == instance_data$type) {
        shiny::HTML(
          as.character(
            instance_data$content
          )
        )
      }
    })
  })
}

update_folder_selections <- function(input, session, roots) {
  if (!is.integer(input$folder1_select)) {
    shiny::updateTextInput(session, "folder1",
      NULL,
      shinyFiles::parseDirPath(roots, input$folder1_select)
    )
  }

  if (!is.integer(input$folder2_select)) {
    shiny::updateTextInput(session, "folder2",
      NULL,
      shinyFiles::parseDirPath(roots, input$folder2_select)
    )
  }
}

update_file_selections <- function(input, session, roots) {
  if (!is.integer(input$file1_select)) {
    shiny::updateTextInput(session, "file1",
      NULL,
      paste0(shinyFiles::parseFilePaths(roots, input$file1_select)$datapath)
    )
  }

  if (!is.integer(input$file2_select)) {
    shiny::updateTextInput(session, "file2",
      NULL,
      paste0(shinyFiles::parseFilePaths(roots, input$file2_select)$datapath)
    )
  }
}

set_visibility <- function(id, visible) {
  if (visible) {
    del <- "'custom_hiddon'"
    add <- "'custom_visible'"
  } else {
    del <- "'custom_visible'"
    add <- "'custom_hidden'"
  }

  element <- paste0("$('#", id, "')")
  shinyjs::runjs(paste0(element, ".removeClass(", del, ").addClass(", add, ")"))
}

set_reactive_text <- function(reactive_id, text, class = "") {
  do.call(reactive_id, list(text))
}

# ==============================================================================
# Server definition
# ==============================================================================

server <- function(input, output, session) {

  # ============================================================================
  # Element initializations
  # ============================================================================

  roots  <- c(
    Home = fs::path_home(),
    Examples = fs::path_package("verifyr2", "extdata")
  )

  params <- list(
    roots = roots,
    session = session,
    restrictions = system.file(package = "base"),
    allowDirCreate = FALSE
  )

  do.call(shinyFiles::shinyDirChoose, c(list(input, "folder1_select"), params))
  do.call(shinyFiles::shinyDirChoose, c(list(input, "folder2_select"), params))

  params <- list(
    roots = roots,
    session = session,
    restrictions = system.file(package = "base")
  )

  do.call(shinyFiles::shinyFileChoose, c(list(input, "file1_select"), params))
  do.call(shinyFiles::shinyFileChoose, c(list(input, "file2_select"), params))

  shiny::observeEvent(list(input$folder1, input$folder2), {
    shiny::updateSelectizeInput(
      session,
      "file_name_pattern",
      choices  = file_pattern_choices(input$folder1, input$folder2),
      selected = shiny::isolate(input$file_name_pattern)
    )
  })

  file_pairs <- shiny::reactive({
    file_pair_choices(
      input$folder1,
      input$folder2,
      collapse_patterns(input$file_name_pattern)
    )
  })

  # all files are selected by default whenever the folders or pattern change
  shiny::observe({
    choices <- file_pairs()
    shiny::updateCheckboxGroupInput(
      session, "files_selected",
      choiceNames  = choices$names,
      choiceValues = choices$values,
      selected     = choices$values
    )
  })

  output$files_count <- shiny::renderUI({
    total    <- length(file_pairs()$values)
    selected <- length(input$files_selected)

    shiny::span(
      class = paste("vrf-files-count", if (selected == 0) "vrf-none"),
      paste(selected, "of", total, "selected")
    )
  })

  # buttons for showing only the files missing from the other folder (see
  # files_filter.js)
  output$files_legend <- shiny::renderUI({
    pairs <- file_pairs()

    shiny::span(class = "vrf-files-legend",
      shiny::span(class = "vrf-files-legend-label", "Filter:"),
      files_filter_button("only1", "Only in folder 1", pairs$only1),
      files_filter_button("only2", "Only in folder 2", pairs$only2)
    )
  })

  default1 <- paste0(
    "Select the compared file folders and execute the summary",
    "comparison by clicking on the 'Go' button."
  )

  default2 <- paste0(
    "Click on a row in the summary comparison result to view",
    "the side-by-side details comparison."
  )

  list_of_files   <- shiny::reactiveVal(NULL)
  summary_text    <- shiny::reactiveVal(default1)
  details_text    <- shiny::reactiveVal(default2)
  file1_link      <- shiny::reactiveVal("")
  file2_link      <- shiny::reactiveVal("")
  prev_comments   <- shiny::reactiveVal(c())
  reprocess       <- shiny::reactiveVal(0)
  comparators_rv  <- shiny::reactiveVal(list())
  row_index_rv    <- shiny::reactiveVal(NULL)
  current_mode_rv <- shiny::reactiveVal(NULL)
  current_omit_rv <- shiny::reactiveVal(NULL)
  dt_data_rv      <- shiny::reactiveVal(NULL)

  dt_proxy <- DT::dataTableProxy("summary_out")

  output$summary_text_output <- shiny::renderText(summary_text())
  output$details_text_output <- shiny::renderText(details_text())

  output$file1_link_output <- shiny::renderText(file1_link())
  output$file2_link_output <- shiny::renderText(file2_link())

  output$download_csv <- shiny::downloadHandler(
    filename = function() {
      paste0(
        "verifyr2_comparison_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".csv"
      )
    },
    content = function(file) {
      col_exclude <- c("comments", "process_button")
      dt_current  <- dt_data_rv()
      dt_subset   <- dt_current[, !(names(dt_current) %in% col_exclude)]
      prev_comments(dt_current[["comments_details"]])
      write.csv(dt_subset, file, row.names = FALSE)
    }
  )

  # Enable/disable HTML report button based on required package availability
  shiny::observe({
    has_deps <- requireNamespace("rmarkdown", quietly = TRUE)
    shinyjs::toggleState("download_html", condition = has_deps)
    if (!has_deps) {
      shinyjs::runjs(paste0(
        "$('#download_html').attr('title', 'Missing packages: rmarkdown');"
      ))
    }
  })

  output$download_html <- shiny::downloadHandler(
    filename = function() {
      paste0(
        "Verifyr2_Comparison_Report_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".html"
      )
    },
    content = function(file) {
      dt <- dt_data_rv()
      if (is.null(dt)) {
        writeLines("<html><body><p>No data available.</p></body></html>", file)
        return()
      }

      version  <- as.character(utils::packageVersion("verifyr2"))
      tmp_dir  <- tempdir()
      tmp_rmd  <- file.path(tmp_dir, "report_template.Rmd")
      tmp_file <- file.path(tmp_dir, "report_output.html")

      # Files that need to be copied to tmp dir for HTML export generation
      files_to_copy <- c(
        file.path(getwd(), "report_template.Rmd"),
        file.path(getwd(), "report_styles.css"),
        file.path(getwd(), "image_diff_styles.css"),
        file.path(getwd(), "www", "verifyr2.ico")
      )

      file.copy(
        from = files_to_copy,
        to   = file.path(tmp_dir, basename(files_to_copy)),
        overwrite = TRUE
      )

      shiny::withProgress(message = "Generating HTML report...", value = 0, {
        tryCatch({
          rmarkdown::render(
            input  = tmp_rmd,
            output_file = tmp_file,
            params = list(
              dt       = dt,
              omit_val = current_omit_rv(),
              config   = config,
              version  = version
            ),
            envir = new.env(parent = globalenv())
          )
          prev_comments(dt[["comments_details"]])
          file.copy(tmp_file, file, overwrite = TRUE)
        }, error = function(e) {
          msg <- conditionMessage(e)
          writeLines(paste0(
            "<html><body>",
            "<h2 style='color:red;'>Report generation failed</h2>",
            "<pre>", htmltools::htmlEscape(msg), "</pre>",
            "</body></html>"
          ), file)
        })
        shiny::incProgress(1)
      })
    }
  )

  output$summary_out <- DT::renderDataTable({
    shiny::req(summary_verify())
    dt <- summary_verify()

    options <- list(
      columnDefs = list(
        list(visible = FALSE, targets = c("match", "comments_details")),
        list(orderable = FALSE, targets = c("process_button"))
      )
    )

    colnames <- c(
      names(dt)[-ncol(dt)],
      "Actions"
    )

    DT::datatable(
      dt,
      selection = "none",
      escape    = FALSE,
      options   = options,
      colnames  = colnames
    )
  })

  # ============================================================================
  # Reactive elements and observe triggers
  # ============================================================================

  shiny::observeEvent(input$go, {
    check_comment_changes(
      input,
      prev_comments,
      dt_data_rv,
      on_confirm = function() {
        comparators_rv(list())
        result <- list_files(input, summary_text, current_omit_rv)
        list_of_files(result)
      }
    )
  })

  shiny::observeEvent(input$details_tabs, {
    if (!is.null(current_mode_rv())) {
      mode <- sub("^tabs_details_", "", input$details_tabs)

      if (mode != current_mode_rv()) {
        current_mode_rv(mode)

        new_row_index <- input$process_row
        row <- summary_verify()[new_row_index, ]

        update_details_comparison(
          input,
          output,
          session,
          config,
          row,
          new_row_index,
          current_mode_rv(),
          current_omit_rv(),
          comparators_rv
        )
      }
    } else {
      current_mode_rv(config$get("details.mode"))
    }
  })

  shiny::observeEvent(input$save_comments, {
    idx     <- row_index_rv()
    comment <- input$details_out_comments

    dt <- dt_data_rv()
    dt[idx, "comments_details"] <- comment
    dt[idx, "comments"] <- ifelse(comment != "", "yes", "no")
    dt_data_rv(dt)

    DT::replaceData(dt_proxy, dt_data_rv(), resetPaging = FALSE)
    shinyjs::delay(100, {
      session$sendCustomMessage(
        "highlightRow",
        list(row_id = idx)
      )
    })
  })

  shiny::observeEvent(input$clear_comments, {
    idx <- row_index_rv()
    dt  <- dt_data_rv()

    if (!is.null(dt)) {
      if ("" != dt[idx, "comments_details"]) {
        dt[idx, "comments_details"] <- ""
        dt[idx, "comments"] <- "no"
        dt_data_rv(dt)

        DT::replaceData(dt_proxy, dt_data_rv(), resetPaging = FALSE)
        shinyjs::delay(100, {
          session$sendCustomMessage(
            "highlightRow",
            list(row_id = idx)
          )
        })
      }
    }

    shiny::updateTextAreaInput(session, "details_out_comments", value = "")
  })

  shiny::observeEvent(input$configure, {
    ui_elems <- generate_config_ui_grouped(config$schema, config)

    shiny::showModal(shiny::modalDialog(
      shiny::tags$h2("Comparison configuration"),
      shiny::tagList(ui_elems),

      footer = shiny::tagList(
        shiny::actionButton("reset_config_modal", "Reset"),
        shiny::actionButton("submit_apply", "Apply"),
        shiny::actionButton("submit_apply_save", "Apply and Save"),
        shiny::actionButton("cancel_config_modal", "Cancel"),
      )
    ))
  })

  shiny::observeEvent(input$submit_apply, {
    apply_config(
      session,
      input,
      prev_comments,
      reprocess,
      config,
      dt_data_rv,
      save = FALSE
    )
  })

  shiny::observeEvent(input$submit_apply_save, {
    apply_config(
      session,
      input,
      prev_comments,
      reprocess,
      config,
      dt_data_rv,
      save = TRUE
    )
  })

  shiny::observeEvent(input$reset_config_modal, {
    reset_config(session, config)
  })

  shiny::observeEvent(input$cancel_config_modal, {
    cancel_config(session, config)
    shiny::removeModal()
  })

  summary_verify <- shiny::reactive({
    # processing requires changes in list_of_files or force reprocess() update
    shiny::req(list_of_files())
    reprocess()

    files_sorted <- sort_files(list_of_files())

    dt_file_list <- tibble::tibble(files_sorted) |>
      dplyr::mutate(
        omitted = current_omit_rv(),
        match = "",
        comparison = NA_character_,
        comments = "no",
        comments_details = "",
        process_button = purrr::pmap_chr(
          .l = list(row_id = dplyr::row_number()),
          .f = function(row_id) {
            as.character(
              shiny::actionButton(
                inputId = paste0("process_", row_id),
                label   = "Compare",
                class   = "process_button",
                onclick = sprintf(
                  "Shiny.setInputValue('process_row', %d)", row_id
                )
              )
            )
          }
        )
      )

    shiny::withProgress(
      message = "Processing comparison summaries...",
      value = 0,
      {
        n_rows <- nrow(dt_file_list)

        results <- purrr::pmap(
          .l = list(
            file1     = dt_file_list$file1,
            file2     = dt_file_list$file2,
            omitted   = dt_file_list$omitted,
            row_index = seq_len(n_rows)
          ),
          .f = function(file1, file2, omitted, row_index) {
            shiny::setProgress(detail = file1)

            # Process a single row
            comparator <- get_comparator(
              row_index,
              file1,
              file2,
              comparators_rv
            )

            res <- comparator$vrf_summary(
              omit   = omitted,
              config = config
            )

            # Update progress
            shiny::incProgress(1 / n_rows)
            res
          }
        )

        dt_file_list <- dt_file_list |>
          dplyr::mutate(
            match      = purrr::map_lgl(results, "match"),
            comparison = purrr::map_chr(results, "message")
          )
      }
    )

    dt_file_list
  })

  shiny::observeEvent(summary_verify(), {
    dt_data_rv(summary_verify())
    row_index_rv(NULL)
    shiny::updateTextAreaInput(session, "details_out_comments", value = "")
  })

  shiny::observe({
    # handle changes in folder selections
    update_folder_selections(input, session, roots)
    update_file_selections(input, session, roots)

    shiny::req(input$process_row)
    new_row_index <- input$process_row

    # clear/initialize comparison specific comment value when selecting a row
    if (!is.null(row_index_rv())) {
      if (row_index_rv() != new_row_index) {
        dt <- dt_data_rv()

        if (!is.null(dt)) {
          row_comment <- paste0(dt[new_row_index, "comments_details"])
        } else {
          row_comment <- ""
        }

        shiny::updateTextAreaInput(
          session,
          "details_out_comments",
          value = row_comment
        )
      }
    }

    set_visibility("comparison_comments_container", TRUE)
    set_visibility("details_tabs", TRUE)

    row_index_rv(new_row_index)
    row <- summary_verify()[new_row_index, ]

    # list side-by-side comparison
    details_text("")
    update_details_comparison(
      input,
      output,
      session,
      config,
      row,
      new_row_index,
      current_mode_rv(),
      current_omit_rv(),
      comparators_rv
    )

    # set up the file download links for the compared files
    update_download_links(output, row, file1_link, file2_link)

    # set the compared row as highlighted in the table
    session$sendCustomMessage(
      "highlightRow",
      list(row_id = new_row_index)
    )
  })

}

list_files <- function(input, summary_text, current_omit_rv) {
  if (input$compare_tabs == "tabs_folder") {
    current_omit_rv(collapse_patterns(input$omit_rows))

    if (file.exists(input$folder1) && file.exists(input$folder2)) {
      set_visibility("comparison_comments_container", FALSE)
      shinyjs::runjs("$('#download_csv').css('display', 'inline-block');")
      shinyjs::runjs("$('#download_html').css('display', 'inline-block');")
      set_reactive_text(summary_text, "")

      files <- verifyr2::list_folder_files(
        input$folder1,
        input$folder2,
        collapse_patterns(input$file_name_pattern)
      )

      files <- files[pair_names(files) %in% input$files_selected, ]

      if (nrow(files) == 0) {
        set_reactive_text(summary_text, "No files selected for comparison")
        return(NULL)
      }

      files
    } else {
      set_reactive_text(
        summary_text,
        "No folder selected or folders do not exist"
      )
      NULL
    }
  } else {
    current_omit_rv(collapse_patterns(input$omit_file_rows))

    if (file.exists(input$file1) && file.exists(input$file2)) {
      set_visibility("comparison_comments_container", FALSE)
      shinyjs::runjs("$('#download_csv').css('display', 'inline-block');")
      shinyjs::runjs("$('#download_html').css('display', 'inline-block');")
      set_reactive_text(summary_text, "")

      verifyr2::list_files(
        input$file1,
        input$file2
      )
    } else {
      set_reactive_text(
        summary_text,
        "No files selected or files do not exist"
      )
      NULL
    }
  }
}

generate_config_ui_inputs <- function(schema, config, prefix = "") {
  inputs <- list()

  for (key in names(schema)) {
    full_key <- if (prefix == "") key else paste(prefix, key, sep = ".")
    entry    <- schema[[key]]

    if (is.list(entry)) {
      if (!is.null(entry$options) && !is.null(entry$title)) {
        inputs[[full_key]] <- shiny::selectInput(
          inputId  = full_key,
          label    = entry$title,
          choices  = entry$options,
          selected = config$get(full_key)
        )
      } else {
        sub_inputs <- generate_config_ui_inputs(entry, config, full_key)
        inputs     <- c(inputs, sub_inputs)
      }
    }
  }
  inputs
}

generate_config_ui_grouped <- function(schema, config, prefix = "") {
  groups <- list()

  for (group in names(schema)) {
    entries    <- schema[[group]]
    group_desc <- group

    if (!is.null(entries$title)) {
      group_desc <- entries$title
    }

    # Exclude "title" key itself from leaf scanning
    keys <- setdiff(names(entries), "title")

    inputs <- list()
    for (key in keys) {
      full_key <- paste(group, key, sep = ".")
      entry    <- entries[[key]]

      # Recurse if it's nested
      if (is.list(entry)) {
        if (!is.null(entry$options) && !is.null(entry$title)) {
          inputs[[full_key]] <- shiny::selectInput(
            inputId  = full_key,
            label    = shiny::tagList(
              entry$title,
              " ",
              shiny::tags$span(
                shiny::icon("question-circle"),
                title = entry$desc,
                style = "color:#6c757d; margin-left:5px;"
              )
            ),
            choices  = entry$options,
            selected = config$get(full_key)
          )
        }
      }
    }

    groups[[group]] <- shiny::tagList(
      shiny::tags$h4(group_desc),
      inputs
    )
  }
  groups
}

apply_config <- function(
  session,
  input,
  prev_comments,
  reprocess,
  config,
  dt_data_rv,
  save
) {
  schema <- config$schema
  keys   <- names(generate_config_ui_inputs(schema, config))
  reload <- FALSE

  for (key in keys) {
    val <- input[[key]]
    if (!is.null(val) && val != config$get(key)) {
      reload <- reload || config$get_schema_item(key)$reload
    }
  }

  # possible reload is wrapped in the confirmation dialog check
  if (reload) {
    check_comment_changes(
      input,
      prev_comments,
      dt_data_rv,
      on_confirm = function() {
        store_config(input, keys, config, save)

        # force current file reprocessing
        reprocess(reprocess() + 1)
      }, on_cancel = function() {
        cancel_config(session, config)
      }
    )
  } else {
    store_config(input, keys, config, save)
  }
}

store_config <- function(input, keys, config, save) {
  for (key in keys) {
    val <- input[[key]]
    if (!is.null(val) && val != config$get(key)) {
      config$set(key, val)
    }
  }

  if (save) {
    config$save()
    shiny::showNotification("Configuration saved and applied", type = "message")
  } else {
    shiny::showNotification("Configuration applied", type = "message")
  }

  shiny::removeModal()
}

# set values from existing config to options popup
cancel_config <- function(session, config) {
  keys <- names(generate_config_ui_inputs(config$schema, config))
  for (key in keys) {
    shiny::updateSelectInput(session, key, selected = config$get(key))
  }
}

# set default values from config schema to options popup
reset_config <- function(session, config) {
  keys <- names(generate_config_ui_inputs(config$schema, config))
  for (key in keys) {
    default_value <- config$get_schema_item(key)$default
    shiny::updateSelectInput(session, key, selected = default_value)
  }
}

check_comment_changes <- function(
  input,
  prev_contents,
  dt_data_rv,
  on_confirm,
  on_cancel = function(...) {}
) {
  comments <- dt_data_rv()[["comments_details"]]

  # if the current comment data is empty don't show the modal
  skip <- length(comments) == 0 || all(is.na(comments) | trimws(comments) == "")

  if (!skip && !identical(prev_contents(), comments)) {
    shiny::showModal(
      shiny::modalDialog(
        title = "Confirm file reloading",
        paste0(
          "You have unsaved comparison comments added after the last export. ",
          "Reloading the files will reprocess the comparisons and remove all ",
          "current comments."
        ),
        footer = shiny::tagList(
          shiny::actionButton("cancel_proceed", "Cancel"),
          shiny::actionButton("confirm_proceed", "Confirm")
        )
      )
    )

    shiny::observeEvent(input$confirm_proceed, {
      shiny::removeModal()
      on_confirm()
    }, once = TRUE, ignoreInit = TRUE)

    shiny::observeEvent(input$cancel_proceed, {
      shiny::removeModal()
      on_cancel()
    }, once = TRUE, ignoreInit = TRUE)
  } else {
    on_confirm()
  }
}

shiny::shinyApp(ui, server)
