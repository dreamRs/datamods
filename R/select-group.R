#' @title Select Group Input Module
#'
#' @description Group of mutually dependent select menus for filtering `data.frame`'s columns (like in Excel).
#'
#' @param id Module's id.
#' @param params A list of parameters passed to each [shinyWidgets::virtualSelectInput()],
#'  you can use :
#'   * `inputId`: mandatory, must correspond to variable name.
#'   * `label`: Display label for the control.
#'   * `placeholder`: Text to show when no options selected.
#' @param label Character, global label on top of all labels.
#' @param btn_reset_label Character, reset button label. If `NULL` no button is added.
#' @param inline If `TRUE` (the default),
#'  select menus are horizontally positioned, otherwise vertically.
#' @param vs_args Arguments passed to all [shinyWidgets::virtualSelectInput()] created.
#'
#' @return A [shiny::reactive()] function containing data filtered with an attribute `inputs` containing a named list of selected inputs.
#' @export
#'
#' @name select-group
#'
#' @importFrom utils modifyList
#' @importFrom htmltools tagList tags css
#' @importFrom shiny NS actionLink icon singleton
#' @importFrom shinyWidgets virtualSelectInput
#'
#' @example examples/select-group-default.R
#' @example examples/select-group-selected.R
select_group_ui <- function(
  id,
  params,
  label = NULL,
  btn_reset_label = i18n("Reset filters"),
  inline = TRUE,
  vs_args = list()
) {
  ns <- NS(id)

  button_reset <- if (!is.null(btn_reset_label)) {
    actionLink(
      inputId = ns("reset_all"),
      label = tagList(
        phosphoricons::ph("x", title = btn_reset_label),
        btn_reset_label
      ),
      icon = NULL,
      style = "text-align: right;"
    )
  }
  label_tag <- if (!is.null(label)) tags$b(label, class = "select-group-label")

  sel_tag <- lapply(
    X = seq_along(params),
    FUN = function(x) {
      input <- params[[x]]
      input_id <- make_select_id(input$inputId)
      vs_args <- modifyList(
        x = vs_args,
        val = list(
          inputId = ns(input_id),
          label = input$label,
          placeholder = input$placeholder,
          choices = input$selected,
          selected = input$selected,
          multiple = ifelse(is.null(input$multiple), TRUE, input$multiple),
          width = "100%"
        ),
        keep.null = TRUE
      )
      if (is.null(vs_args$showValueAsTags)) vs_args$showValueAsTags <- TRUE
      if (is.null(vs_args$zIndex)) vs_args$zIndex <- 10
      if (is.null(vs_args$disableSelectAll)) vs_args$disableSelectAll <- TRUE
      tags$div(
        class = "select-group-item",
        id = ns(paste0("container-", input_id)),
        do.call(shinyWidgets::virtualSelectInput, vs_args)
      )
    }
  )

  if (isTRUE(inline)) {
    sel_tag <- tags$div(
      class = "select-group-container",
      style = htmltools::css(
        display = "grid",
        gridTemplateColumns = sprintf("repeat(%s, 1fr)", length(params)),
        gridColumnGap = "5px"
      ),
      sel_tag
    )
  }

  tags$div(
    class = "select-group",
    label_tag,
    sel_tag,
    button_reset,
    html_dependency_datamods()
  )
}


#' @param data_r Either a [data.frame()] or a [shiny::reactive()]
#'  function returning a `data.frame` (do not use parentheses).
#' @param vars_r character, columns to use to create filters,
#'  must correspond to variables listed in `params`. Can be a
#'  [shiny::reactive()] function, but values must be included in the initial ones (in `params`).
#' @param selected_r [shiny::reactive()] function returning a named list with selected values to set.
#'
#' @export
#'
#' @rdname select-group
#' @importFrom shiny observeEvent observe reactiveValues reactive is.reactive isolate isTruthy
#' @importFrom shinyWidgets updateVirtualSelect
#' @importFrom rlang %||%
select_group_server <- function(id, data_r, vars_r, selected_r = reactive(list())) {
  moduleServer(
    id = id,
    module = function(input, output, session) {
      # Namespace
      ns <- session$ns
      hideUI(selector = paste0("#", ns("reset_all")))

      # data <- as.data.frame(data)
      rv <- reactiveValues(data = NULL, vars = NULL)
      observe({
        if (is.reactive(data_r)) {
          rv$data <- data_r()
        } else {
          rv$data <- as.data.frame(data_r)
        }
        if (is.reactive(vars_r)) {
          rv$vars <- vars_r()
        } else {
          rv$vars <- vars_r
        }
        for (var in names(rv$data)) {
          var_id <- make_select_id(var)
          if (var %in% rv$vars) {
            showUI(id = paste0("container-", var_id))
          } else {
            hideUI(id = paste0("container-", var_id))
          }
        }
      })

      observe({
        selected <- selected_r()
        if (!is.list(selected)) selected <- list()
        data <- rv$data
        vars <- rv$vars
        if (is.null(data) || length(vars) < 1) {
          return()
        }
        sel_values <- lapply(
          X = setNames(vars, vars),
          FUN = function(x) {
            selected[[x]] %||% isolate(input[[make_select_id(x)]])
          }
        )
        indicator_all <- compute_select_indicator(data, vars, sel_values)
        if (all(indicator_all)) {
          hideUI(selector = paste0("#", ns("reset_all")))
        } else {
          showUI(selector = paste0("#", ns("reset_all")))
        }
        lapply(
          X = vars,
          FUN = function(x) {
            x_id <- make_select_id(x)
            ovars <- vars[vars != x]
            if (!isTruthy(sel_values[[x]]) && length(ovars) > 0) {
              indicator <- compute_select_indicator(data, ovars, sel_values)
              vals <- sort(unique(data[[x]][indicator]))
            } else {
              vals <- sort(unique(data[[x]]))
            }
            shinyWidgets::updateVirtualSelect(
              session = session,
              inputId = x_id,
              choices = vals,
              selected = sel_values[[x]]
            )
          }
        )
      })

      observeEvent(input$reset_all, {
        lapply(
          X = rv$vars,
          FUN = function(x) {
            vals <- sort(unique(rv$data[[x]]))
            shinyWidgets::updateVirtualSelect(
              session = session,
              inputId = make_select_id(x),
              choices = vals
            )
          }
        )
      })

      # observers created for each variable, destroyed when variables change
      observers_vars <- list()
      observe({
        vars <- rv$vars
        for (obs in observers_vars) {
          obs$destroy()
        }
        observers_vars <<- lapply(
          X = vars,
          FUN = function(x) {
            x_id <- make_select_id(x)
            ovars <- vars[vars != x]

            observeEvent(
              input[[x_id]],
              {
                data <- rv$data
                values <- lapply(
                  X = setNames(vars, vars),
                  FUN = function(v) input[[make_select_id(v)]]
                )
                indicator <- compute_select_indicator(data, vars, values)
                data <- data[indicator, , drop = FALSE]

                if (all(indicator)) {
                  hideUI(selector = paste0("#", ns("reset_all")))
                } else {
                  showUI(selector = paste0("#", ns("reset_all")))
                }

                for (i in ovars) {
                  i_id <- make_select_id(i)
                  if (!isTruthy(input[[i_id]])) {
                    shinyWidgets::updateVirtualSelect(
                      session = session,
                      inputId = i_id,
                      choices = sort(unique(data[[i]]))
                    )
                  }
                }

                if (!isTruthy(input[[x_id]])) {
                  shinyWidgets::updateVirtualSelect(
                    session = session,
                    inputId = x_id,
                    choices = sort(unique(data[[x]]))
                  )
                }
              },
              ignoreNULL = FALSE,
              ignoreInit = TRUE
            )
          }
        )
      })

      return(reactive({
        data <- rv$data
        vars <- rv$vars
        if (is.null(data)) {
          return(NULL)
        }
        values <- lapply(
          X = setNames(vars, vars),
          FUN = function(x) input[[make_select_id(x)]]
        )
        indicator <- compute_select_indicator(data, vars, values)
        data <- data[indicator, , drop = FALSE]
        attr(data, "inputs") <- values
        return(data)
      }))
    }
  )
}


#' Sanitize variable name into a valid HTML/Shiny inputId
#'
#' Preserves simple ASCII identifiers for backward compatibility and encodes
#' names containing spaces or special characters with [makeId()].
#'
#' @noRd
make_select_id <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  vapply(
    X = as.character(x),
    FUN = function(y) {
      if (grepl("^[A-Za-z][A-Za-z0-9._-]*$", y)) {
        y
      } else {
        paste0("var_", makeId(y))
      }
    },
    FUN.VALUE = character(1),
    USE.NAMES = FALSE
  )
}


#' Compute logical row indicator for select_group filters
#'
#' @noRd
compute_select_indicator <- function(data, vars, values) {
  if (is.null(data) || length(vars) < 1) {
    return(rep_len(TRUE, NROW(data)))
  }
  indicator <- lapply(
    X = vars,
    FUN = function(v) {
      data[[v]] %inT% values[[v]]
    }
  )
  Reduce(f = `&`, x = indicator)
}
