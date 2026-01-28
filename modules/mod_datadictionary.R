mod_datadictionary_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      class = "tab-description",
      tags$h4("How to use this tab"),
      tags$ul(
        tags$li("Search, sort, or filter the dictionary rows."),
        tags$li("Use 'View Report' to jump to Variable Report with that variable preselected."),
        tags$li("Choose one categorical variable as the cross-tab column."),
        tags$li("Choose any number of row variables; selections are remembered for Cross Tabulations.")
      )
    ),
    DTOutput(ns("dict_table")),
    tags$script(HTML(sprintf(
      "$(document).on('click', '#%s .view-report', function(e) {\n  e.preventDefault();\n  var v = $(this).data('var');\n  Shiny.setInputValue('%s', v, {priority: 'event'});\n});\n$(document).on('change', '#%s .crosstab-col', function() {\n  var v = $(this).val();\n  Shiny.setInputValue('%s', v, {priority: 'event'});\n});\n$(document).on('change', '#%s .crosstab-row', function() {\n  var vals = [];\n  $('#%s .crosstab-row:checked').each(function() {\n    vals.push($(this).val());\n  });\n  Shiny.setInputValue('%s', vals, {priority: 'event'});\n});",
      ns("dict_table"),
      ns("view_report_var"),
      ns("dict_table"),
      ns("crosstab_col_var"),
      ns("dict_table"),
      ns("dict_table"),
      ns("crosstab_row_vars")
    )))
  )
}

mod_datadictionary_server <- function(id, dict, type_map, state) {
  moduleServer(id, function(input, output, session) {
    output$dict_table <- renderDT({
      display_cols <- c(
        "var", "title", "var_type", "super_category",
        "category", "detail_1", "present"
      )
      data_view <- dict[, display_cols, drop = FALSE]

      links <- vapply(seq_len(nrow(data_view)), function(i) {
        var_name <- as.character(data_view$var[i])
        is_categorical <- !is.null(type_map[[var_name]]) && type_map[[var_name]] == "categorical"
        col_disabled <- if (is_categorical) "" else "disabled=\"disabled\""
        col_checked <- if (!is.null(state$crosstab_col_var) && state$crosstab_col_var == var_name) {
          "checked=\"checked\""
        } else {
          ""
        }
        row_checked <- if (!is.null(state$crosstab_row_vars) && var_name %in% state$crosstab_row_vars) {
          "checked=\"checked\""
        } else {
          ""
        }

        view_link <- sprintf(
          "<a href='#' class='view-report' data-var='%s'>View Report</a>",
          var_name
        )
        col_radio <- sprintf(
          "<input type='radio' class='crosstab-col' name='crosstab_col' value='%s' %s %s />",
          var_name,
          col_checked,
          col_disabled
        )
        row_check <- sprintf(
          "<input type='checkbox' class='crosstab-row' value='%s' %s />",
          var_name,
          row_checked
        )
        paste(view_link, col_radio, row_check, sep = " ")
      }, character(1))

      table_data <- cbind(Links = links, data_view)
      datatable(
        table_data,
        escape = FALSE,
        selection = "none",
        rownames = FALSE,
        options = list(
          pageLength = 10,
          autoWidth = TRUE
        )
      )
    })

    observeEvent(input$view_report_var, {
      if (is.null(input$view_report_var) || !nzchar(input$view_report_var)) {
        return()
      }
      state$report_var <- input$view_report_var
    })

    observeEvent(input$crosstab_col_var, {
      state$crosstab_col_var <- input$crosstab_col_var
    })

    observeEvent(input$crosstab_row_vars, {
      if (is.null(input$crosstab_row_vars)) {
        state$crosstab_row_vars <- character(0)
      } else {
        state$crosstab_row_vars <- input$crosstab_row_vars
      }
    })
  })
}
