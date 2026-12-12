#' @title Import data from a URL
#'
#' @description Let user paste link to a JSON then import the data.
#'
#' @inheritParams import-globalenv
#'
#' @template module-import
#'
#' @export
#' @name import-url
#'
#' @importFrom htmltools tags
#'
#' @example examples/from-url.R
import_url_ui <- function(id, title = TRUE) {

  ns <- shiny::NS(id)

  if (isTRUE(title)) {
    title <- tags$h4(
      i18n("Import Url"),
      class = "datamods-title"
    )
  }

  tags$div(
    class = "datamods-import",
    html_dependency_datamods(),
    title,
    shinyWidgets::textInputIcon(
      inputId = ns("link"),
      label = i18n("Enter URL to data:"),
      icon = phosphoricons::ph("link"),
      width = "100%"
    ),
    tags$div(
      id = ns("import-placeholder"),
      alert(
        id = ns("import-result"),
        status = "info",
        tags$b(i18n("Nothing pasted yet!")),
        i18n("Please paste a valid link in the dialog box above."),
        i18n("You can import from flat table format supported by"),
        tags$a(
          href = "https://CRAN.R-project.org/package=rio/vignettes/rio.html#Supported_file_formats",
          "package rio"
        ),
        dismissible = TRUE
      )
    ),
    shiny::uiOutput(
      outputId = ns("container_confirm_btn"),
      style = "margin-top: 20px;"
    )
  )
}

#' @inheritParams import_globalenv_server
#'
#' @export
#'
#' @importFrom shiny moduleServer
#' @importFrom shiny reactiveValues observeEvent removeUI reactive req debounce
#' @importFrom htmltools tags tagList
#'
#' @rdname import-url
import_url_server <- function(id,
                              btn_show_data = TRUE,
                              show_data_in = c("popup", "modal"),
                              trigger_return = c("button", "change"),
                              return_class = c("data.frame", "data.table", "tbl_df", "raw"),
                              reset = reactive(NULL)) {

  trigger_return <- match.arg(trigger_return)
  return_class <- match.arg(return_class)

  module <- function(input, output, session) {

    ns <- session$ns
    imported_rv <- reactiveValues(data = NULL, name = NULL)
    temporary_rv <- reactiveValues(data = NULL, name = NULL, status = NULL)

    observeEvent(reset(), {
      temporary_rv$data <- NULL
      temporary_rv$name <- NULL
      temporary_rv$status <- NULL
      imported_rv$data <- NULL
      imported_rv$name <- NULL
    })

    output$container_confirm_btn <- renderUI({
      if (identical(trigger_return, "button")) {
        button_import()
      }
    })

    # avoid trying to import data at each keystroke
    link_r <- debounce(
      r = reactive(input$link),
      millis = getOption("datamods.import_url.debounce", default = 1000)
    )

    observeEvent(link_r(), {
      link <- link_r()
      req(link)

      if (!is_valid_url(link)) {
        imported <- try(stop(i18n("Please paste a valid link in the dialog box above.")), silent = TRUE)
      } else {
        imported <- try(rio::import(link), silent = TRUE)
        if (inherits(imported, "try-error")) # retry with explicit json format
          imported <- try(rio::import(link, format = "json"), silent = TRUE)
      }

      if (inherits(imported, "try-error") || NROW(imported) < 1) {
        toggle_widget(inputId = "confirm", enable = FALSE)
        # pass error message to UI
        insert_error(mssg = get_error_message(imported))
        temporary_rv$status <- "error"
        temporary_rv$data <- NULL
        temporary_rv$name <- NULL
      } else {
        toggle_widget(inputId = "confirm", enable = TRUE)
        insert_alert(
          selector = ns("import"),
          status = "success",
          make_success_alert(
            imported,
            trigger_return = trigger_return,
            btn_show_data = btn_show_data
          )
        )
        temporary_rv$status <- "success"
        temporary_rv$data <- imported
        temporary_rv$name <- basename(link)
      }
    })

    observeEvent(input$see_data, {
      show_data(temporary_rv$data, title = i18n("Imported data"), type = show_data_in)
    })

    observeEvent(input$confirm, {
      imported_rv$data <- temporary_rv$data
      imported_rv$name <- temporary_rv$name
    })

    if (identical(trigger_return, "button")) {
      return(list(
        status = reactive(temporary_rv$status),
        name = reactive(imported_rv$name),
        data = reactive(as_out(imported_rv$data, return_class))
      ))
    } else {
      return(list(
        status = reactive(temporary_rv$status),
        name = reactive(temporary_rv$name),
        data = reactive(as_out(temporary_rv$data, return_class))
      ))
    }
  }

  moduleServer(
    id = id,
    module = module
  )
}


# utils -------------------------------------------------------------------

#' Check that a link can be imported
#'
#' Only remote URLs (http, https, ftp) are accepted: a local path or a
#' `file://` URL would allow to read files on the server running the application.
#' R serialized formats (`.rds`, `.rda`, `.RData`) are refused since
#' unserializing untrusted data can be unsafe,
#' set `options("datamods.import_url.allow_rdata" = TRUE)` to allow them.
#'
#' @param x A `character` string.
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
is_valid_url <- function(x) {
  if (!is.character(x) || length(x) != 1)
    return(FALSE)
  x <- trimws(x)
  if (!grepl("^(https?|ftp)://[^/]+", x, ignore.case = TRUE))
    return(FALSE)
  if (!isTRUE(getOption("datamods.import_url.allow_rdata", default = FALSE))) {
    ext <- tolower(tools::file_ext(sub("[?#].*$", "", x)))
    if (ext %in% c("rds", "rda", "rdata"))
      return(FALSE)
  }
  TRUE
}
