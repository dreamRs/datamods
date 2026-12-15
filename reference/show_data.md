# Display a table in a window

Display a table in a window

## Usage

``` r
show_data(
  data,
  title = NULL,
  options = NULL,
  show_classes = TRUE,
  type = c("popup", "modal", "winbox"),
  width = "65%",
  ...,
  session = shiny::getDefaultReactiveDomain()
)
```

## Arguments

- data:

  a data object (either a `matrix` or a `data.frame`).

- title:

  Title to be displayed in window.

- options:

  Arguments passed to
  [`toastui::datagrid()`](https://dreamrs.github.io/toastui/reference/datagrid.html).

- show_classes:

  Show variables classes under variables names in table header.

- type:

  Display table in a pop-up with
  [`shinyWidgets::show_alert()`](https://dreamrs.github.io/shinyWidgets/reference/sweetalert.html),
  in modal window with
  [`shiny::showModal()`](https://rdrr.io/pkg/shiny/man/showModal.html)
  or in a WinBox window with
  [`shinyWidgets::WinBox()`](https://dreamrs.github.io/shinyWidgets/reference/WinBox.html).

- width:

  Width of the window, only used if `type = "popup"` or
  `type = "winbox"`.

- ...:

  Additional options, such as `wbOptions = wbOptions()` or
  `wbControls = wbControls()`.

- session:

  The `session` object passed to function given to `shinyServer`.

## Value

No value.

## Note

If you use `type = "winbox"`, you'll need to use
[`shinyWidgets::html_dependency_winbox()`](https://dreamrs.github.io/shinyWidgets/reference/html_dependency_winbox.html)
somewhere in your UI.

## Examples

``` r

library(shiny)
library(datamods)

ui <- fluidPage(
  theme = bslib::bs_theme(version = 5L),
  shinyWidgets::html_dependency_winbox(),
  actionButton(
    inputId = "show1",
    label = "Show data in popup",
    icon = icon("eye")
  ),
  actionButton(
    inputId = "show2",
    label = "Show data in modal",
    icon = icon("eye")
  ),
  actionButton(
    inputId = "show3",
    label = "Show data without classes",
    icon = icon("eye")
  ),
  actionButton(
    inputId = "show4",
    label = "Show data in Winbox",
    icon = icon("eye")
  )
)

server <- function(input, output, session) {
  observeEvent(input$show1, {
    show_data(MASS::Cars93, title = "MASS::Cars93 dataset", type = "popup")
  })
  observeEvent(input$show2, {
    show_data(MASS::Cars93, title = "MASS::Cars93 dataset", type = "modal")
  })
  observeEvent(input$show3, {
    show_data(
      data = MASS::Cars93,
      title = "MASS::Cars93 dataset",
      show_classes = FALSE,
      options = list(pagination = 10),
      type = "modal"
    )
  })
  observeEvent(input$show4, {
    show_data(
      MASS::Cars93,
      title = "MASS::Cars93 dataset",
      type = "winbox",
      wbOptions = shinyWidgets::wbOptions(background = "forestgreen")
    )
  })
}

if (interactive())
  shinyApp(ui, server)
```
