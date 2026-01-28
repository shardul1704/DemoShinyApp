mod_report_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      class = "tab-description",
      tags$h4("How to use this tab"),
      tags$ul(
        tags$li("Choose a variable to view dictionary details, frequencies, statistics, and plots."),
        tags$li("Value Frequencies include missing values labeled as 'Missing/NA'."),
        tags$li("Statistics exclude missing values by design (continuous ignores -1)."),
        tags$li("Use the toggle to include or ignore global filters.")
      )
    ),
    sidebarLayout(
      sidebarPanel(
        selectInput(ns("super_category"), "Super Category", choices = NULL),
        selectInput(ns("category"), "Category", choices = NULL),
        selectInput(ns("var"), "Variable", choices = NULL),
        radioButtons(
          ns("apply_filters"),
          "Apply Global Filters?",
          choices = c("Yes", "No"),
          selected = "Yes",
          inline = TRUE
        )
      ),
      mainPanel(
        tabsetPanel(
          tabPanel("Description", tableOutput(ns("description_table"))),
          tabPanel(
            "Value Frequencies",
            uiOutput(ns("freq_summary")),
            tableOutput(ns("freq_table"))
          ),
          tabPanel("Statistics", uiOutput(ns("stats_output"))),
          tabPanel("Plot", plotlyOutput(ns("plot"), height = "450px"))
        )
      )
    )
  )
}

mod_report_server <- function(id, dict, data, type_map, state, filtered_data) {
  moduleServer(id, function(input, output, session) {
    super_choices <- sort(unique(dict$super_category))

    observe({
      updateSelectInput(
        session,
        "super_category",
        choices = super_choices,
        selected = super_choices[1]
      )
    })

    observeEvent(input$super_category, {
      categories <- sort(unique(dict$category[
        dict$super_category == input$super_category
      ]))
      updateSelectInput(
        session,
        "category",
        choices = categories,
        selected = categories[1]
      )
    })

    observeEvent(input$category, {
      vars <- dict$var[
        dict$super_category == input$super_category &
          dict$category == input$category
      ]
      updateSelectInput(session, "var", choices = vars, selected = vars[1])
    })

    observeEvent(state$report_var, {
      if (is.null(state$report_var)) {
        return()
      }
      row <- dict[dict$var == state$report_var, , drop = FALSE]
      if (nrow(row) == 0) {
        return()
      }
      updateSelectInput(
        session,
        "super_category",
        selected = row$super_category[1]
      )
      updateSelectInput(session, "category", selected = row$category[1])
      updateSelectInput(session, "var", selected = row$var[1])
    })

    data_for_report <- reactive({
      if (identical(input$apply_filters, "Yes")) {
        filtered_data()
      } else {
        data
      }
    })

    selected_var <- reactive({
      if (is.null(input$var) || !nzchar(input$var)) {
        return(NULL)
      }
      input$var
    })

    output$description_table <- renderTable(
      {
        var_name <- selected_var()
        if (is.null(var_name) || !var_name %in% dict$var) {
          return(data.frame(Message = "Select a variable to see details."))
        }
        row <- dict[dict$var == var_name, , drop = FALSE]
        fields <- c(
          "var",
          "title",
          "var_type",
          "super_category",
          "category",
          "detail_1",
          "detail_2",
          "detail_3",
          "present"
        )
        values <- as.character(row[1, fields])
        data.frame(Field = fields, Value = values, stringsAsFactors = FALSE)
      },
      striped = TRUE,
      bordered = TRUE
    )

    output$freq_summary <- renderUI({
      var_name <- selected_var()
      if (is.null(var_name) || !var_name %in% names(data_for_report())) {
        return(tags$em("Select a variable to see frequency details."))
      }
      vec <- data_for_report()[[var_name]]
      type <- type_map[[var_name]]
      if (type == "continuous") {
        display_vec <- label_missing(vec, missing_value = -1)
      } else {
        display_vec <- label_missing(vec)
      }
      total_records <- length(display_vec)
      total_unique <- length(unique(display_vec))
      freq_tbl <- sort(table(display_vec, useNA = "ifany"), decreasing = TRUE)
      reporting_values <- min(length(freq_tbl), 100)
      tagList(
        tags$p(sprintf("Total Records: %s", total_records)),
        tags$p(sprintf("Total Unique Values: %s", total_unique)),
        tags$p(sprintf("Reporting Values (max 100): %s", reporting_values))
      )
    })

    output$freq_table <- renderTable(
      {
        var_name <- selected_var()
        if (is.null(var_name) || !var_name %in% names(data_for_report())) {
          return(NULL)
        }
        vec <- data_for_report()[[var_name]]
        type <- type_map[[var_name]]
        if (type == "continuous") {
          display_vec <- label_missing(vec, missing_value = -1)
        } else {
          display_vec <- label_missing(vec)
        }
        total_records <- length(display_vec)
        freq_tbl <- sort(table(display_vec, useNA = "ifany"), decreasing = TRUE)
        freq_df <- data.frame(
          value = names(freq_tbl),
          n = as.integer(freq_tbl),
          stringsAsFactors = FALSE
        )
        freq_df <- freq_df[seq_len(min(nrow(freq_df), 100)), , drop = FALSE]
        freq_df$percent <- round(100 * freq_df$n / total_records, 2)
        freq_df
      },
      striped = TRUE,
      bordered = TRUE
    )

    output$stats_output <- renderUI({
      var_name <- selected_var()
      if (is.null(var_name) || !var_name %in% names(data_for_report())) {
        return(tags$em("Select a variable to see statistics."))
      }
      vec <- data_for_report()[[var_name]]
      type <- type_map[[var_name]]

      if (type == "continuous") {
        vec <- vec[vec != -1]
        vec <- vec[!is.na(vec)]
        if (length(vec) == 0) {
          return(tags$em("No non-missing values available."))
        }
        descr_obj <- summarytools::descr(
          vec,
          stats = "common",
          transpose = TRUE,
          round.digits = 2
        )
        summarytools:::print.summarytools(
          descr_obj,
          method = "render",
          report.title = NA_character_
        )
      } else if (type == "categorical") {
        vec <- vec[!is.na(vec)]
        if (length(vec) == 0) {
          return(tags$em("No non-missing values available."))
        }
        freq_obj <- summarytools::freq(vec, round.digits = 2)
        summarytools:::print.summarytools(
          freq_obj,
          method = "render",
          report.title = NA_character_
        )
      } else {
        vec <- vec[!is.na(vec)]
        if (length(vec) == 0) {
          return(tags$em("No non-missing values available."))
        }
        stats_df <- data.frame(
          Metric = c("Min", "Max", "Count"),
          Value = c(min(vec), max(vec), length(vec)),
          stringsAsFactors = FALSE
        )
        rows <- lapply(seq_len(nrow(stats_df)), function(i) {
          tags$tr(tags$td(stats_df$Metric[i]), tags$td(stats_df$Value[i]))
        })
        tags$table(
          class = "table table-striped",
          tags$thead(tags$tr(tags$th("Metric"), tags$th("Value"))),
          tags$tbody(rows)
        )
      }
    })

    output$plot <- renderPlotly({
      var_name <- selected_var()
      if (is.null(var_name) || !var_name %in% names(data_for_report())) {
        return(NULL)
      }
      vec <- data_for_report()[[var_name]]
      type <- type_map[[var_name]]

      if (type == "continuous") {
        plot_vec <- vec[!is.na(vec) & vec != -1]
        plot_ly(x = plot_vec, type = "histogram", name = var_name) |>
          layout(
            title = paste("Distribution of", var_name),
            xaxis = list(title = var_name),
            yaxis = list(title = "Count"),
            showlegend = FALSE
          )
      } else if (type == "categorical") {
        display_vec <- label_missing(vec)
        freq_tbl <- sort(table(display_vec, useNA = "ifany"), decreasing = TRUE)
        max_levels <- 30
        if (length(freq_tbl) > max_levels) {
          top_tbl <- freq_tbl[1:max_levels]
          other_count <- sum(freq_tbl[(max_levels + 1):length(freq_tbl)])
          freq_tbl <- c(top_tbl, Other = other_count)
        }
        plot_ly(
          x = names(freq_tbl),
          y = as.integer(freq_tbl),
          type = "bar",
          name = "Count"
        ) |>
          layout(
            title = paste("Counts by", var_name),
            xaxis = list(title = var_name, tickangle = 45),
            yaxis = list(title = "Count"),
            showlegend = TRUE
          )
      } else {
        plot_vec <- vec[!is.na(vec)]
        plot_ly(x = plot_vec, type = "histogram", name = var_name) |>
          layout(
            title = paste("Distribution of", var_name),
            xaxis = list(title = var_name),
            yaxis = list(title = "Count"),
            showlegend = FALSE
          )
      }
    })
  })
}
