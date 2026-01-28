mod_crosstabs_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      class = "tab-description",
      tags$h4("How to use this tab"),
      tags$ul(
        tags$li("Choose one categorical column variable and one or more row variables."),
        tags$li("Selections can be prefilled from the Data Dictionary tab."),
        tags$li("Use the toggle to include or ignore global filters."),
        tags$li("When multiple row variables are selected, each table is shown separately."),
        tags$li("Download exports a tidy cross-tab table to .xlsx.")
      )
    ),
    sidebarLayout(
      sidebarPanel(
        tags$h4("Column"),
        selectInput(ns("col_super"), "Super Category", choices = NULL),
        selectInput(ns("col_category"), "Category", choices = NULL),
        selectInput(ns("col_var"), "Variable", choices = NULL),
        tags$hr(),
        tags$h4("Rows"),
        selectInput(ns("row_super"), "Super Category", choices = NULL),
        selectInput(ns("row_category"), "Category", choices = NULL),
        selectizeInput(ns("row_vars"), "Variables", choices = NULL, multiple = TRUE),
        tags$hr(),
        radioButtons(
          ns("apply_filters"),
          "Apply Global Filters?",
          choices = c("Yes", "No"),
          selected = "Yes",
          inline = TRUE
        ),
        downloadButton(ns("download_crosstab"), "Download Cross-tab (.xlsx)")
      ),
      mainPanel(
        uiOutput(ns("crosstab_table"))
      )
    )
  )
}

mod_crosstabs_server <- function(id, dict, data, type_map, state, filtered_data, active_tab) {
  moduleServer(id, function(input, output, session) {
    categorical_vars <- names(type_map)[type_map == "categorical"]

    observe({
      updateSelectInput(session, "col_super", choices = sort(unique(dict$super_category)))
      updateSelectInput(session, "row_super", choices = sort(unique(dict$super_category)))
    })

    observeEvent(input$col_super, {
      categories <- sort(unique(dict$category[dict$super_category == input$col_super]))
      updateSelectInput(session, "col_category", choices = categories, selected = categories[1])
    })

    observeEvent(input$row_super, {
      categories <- sort(unique(dict$category[dict$super_category == input$row_super]))
      updateSelectInput(session, "row_category", choices = categories, selected = categories[1])
    })

    observeEvent(input$col_category, {
      vars <- dict$var[
        dict$super_category == input$col_super &
          dict$category == input$col_category &
          dict$var %in% categorical_vars
      ]
      selected <- if (!is.null(state$crosstab_col_var) && state$crosstab_col_var %in% vars) {
        state$crosstab_col_var
      } else {
        vars[1]
      }
      updateSelectInput(session, "col_var", choices = vars, selected = selected)
    })

    observeEvent(input$row_category, {
      vars <- dict$var[
        dict$super_category == input$row_super &
          dict$category == input$row_category
      ]
      selected <- if (length(state$crosstab_row_vars) > 0) {
        intersect(state$crosstab_row_vars, vars)
      } else {
        character(0)
      }
      updateSelectizeInput(session, "row_vars", choices = vars, selected = selected)
    })

    observeEvent(active_tab(), {
      if (!identical(active_tab(), "tab_crosstab")) {
        return()
      }

      if (!is.null(state$crosstab_col_var)) {
        row <- dict[dict$var == state$crosstab_col_var, , drop = FALSE]
        if (nrow(row) > 0) {
          updateSelectInput(session, "col_super", selected = row$super_category[1])
          updateSelectInput(session, "col_category", selected = row$category[1])
          updateSelectInput(session, "col_var", selected = row$var[1])
        }
      }

      if (length(state$crosstab_row_vars) > 0) {
        row <- dict[dict$var == state$crosstab_row_vars[1], , drop = FALSE]
        if (nrow(row) > 0) {
          updateSelectInput(session, "row_super", selected = row$super_category[1])
          updateSelectInput(session, "row_category", selected = row$category[1])
          vars <- dict$var[
            dict$super_category == row$super_category[1] &
              dict$category == row$category[1]
          ]
          selected <- intersect(state$crosstab_row_vars, vars)
          updateSelectizeInput(session, "row_vars", choices = vars, selected = selected)
        }
      }
    }, ignoreInit = TRUE)

    data_for_crosstab <- reactive({
      if (identical(input$apply_filters, "Yes")) {
        filtered_data()
      } else {
        data
      }
    })

    output$crosstab_table <- renderUI({
      if (is.null(input$col_var) || !nzchar(input$col_var)) {
        return(tags$em("Select a column variable to view the cross tab."))
      }
      if (is.null(input$row_vars) || length(input$row_vars) == 0) {
        return(tags$em("Select one or more row variables to view the cross tab."))
      }
      if (!input$col_var %in% names(data_for_crosstab())) {
        return(tags$em("Selected column variable not found in dataset."))
      }
      if (!all(input$row_vars %in% names(data_for_crosstab()))) {
        return(tags$em("One or more selected row variables not found in dataset."))
      }

      title <- tags$h3(
        class = "crosstab-title",
        sprintf("Cross-Table of %s", input$col_var)
      )

      show_row_titles <- length(input$row_vars) > 1
      table_blocks <- lapply(input$row_vars, function(row_var) {
        form <- stats::as.formula(paste("~", row_var, "|", input$col_var))
        block_contents <- list()
        if (isTRUE(show_row_titles)) {
          block_contents <- c(block_contents, list(tags$h4(class = "crosstab-row-title", row_var)))
        }
        block_contents <- c(block_contents, list(table1::table1(form, data = data_for_crosstab())))
        tags$div(class = "crosstab-table-block", block_contents)
      })

      tagList(title, table_blocks)
    })

    output$download_crosstab <- downloadHandler(
      filename = function() {
        "crosstab.xlsx"
      },
      content = function(file) {
        df <- build_crosstab_df(
          data_for_crosstab(),
          row_vars = input$row_vars,
          col_var = input$col_var,
          type_map = type_map
        )
        if (is.null(df)) {
          df <- data.frame(Message = "No cross-tab selections.", stringsAsFactors = FALSE)
        }
        writexl::write_xlsx(df, file)
      }
    )
  })
}
