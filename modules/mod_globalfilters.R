mod_globalfilters_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(
      class = "tab-description",
      tags$h4("How to use this tab"),
      tags$ul(
        tags$li("Pick a super category and category to reveal filters for that group."),
        tags$li("Filters apply globally when other tabs choose 'Apply Global Filters? = Yes'."),
        tags$li("Continuous missing values are encoded as -1 so sliders include them by default."),
        tags$li("Categorical and date missing values appear as 'Missing/NA' and can be included or excluded.")
      )
    ),
    sidebarLayout(
      sidebarPanel(
        selectInput(ns("super_category"), "Super Category", choices = NULL),
        selectInput(ns("category"), "Category", choices = NULL),
        tags$div(
          class = "record-count",
          strong(textOutput(ns("record_count")))
        )
      ),
      mainPanel(
        uiOutput(ns("filters_ui"))
      )
    )
  )
}

mod_globalfilters_server <- function(id, dict, data, type_map, state, filtered_data) {
  moduleServer(id, function(input, output, session) {
    super_choices <- sort(unique(dict$super_category))

    observe({
      updateSelectInput(session, "super_category", choices = super_choices, selected = super_choices[1])
    })

    observeEvent(input$super_category, {
      categories <- sort(unique(dict$category[dict$super_category == input$super_category]))
      updateSelectInput(session, "category", choices = categories, selected = categories[1])
    })

    current_vars <- reactive({
      if (is.null(input$super_category) || is.null(input$category)) {
        return(character(0))
      }
      dict$var[dict$super_category == input$super_category & dict$category == input$category]
    })

    output$filters_ui <- renderUI({
      ns <- session$ns
      vars <- current_vars()
      if (length(vars) == 0) {
        return(tags$em("No variables available for this selection."))
      }

      tagList(lapply(vars, function(var_name) {
        safe_id <- make_safe_id(var_name)
        type <- type_map[[var_name]]
        filter_def <- state$filters[[var_name]]

        if (type == "continuous") {
          vec <- data[[var_name]]
          min_val <- min(vec, na.rm = TRUE)
          max_val <- max(vec, na.rm = TRUE)
          if (is.null(filter_def$value)) {
            selected <- c(min_val, max_val)
          } else {
            selected <- filter_def$value
          }
          sliderInput(
            inputId = ns(paste0("filter_", safe_id)),
            label = var_name,
            min = min_val,
            max = max_val,
            value = selected
          )
        } else if (type == "date") {
          vec <- data[[var_name]]
          date_vals <- vec[!is.na(vec)]
          if (length(date_vals) == 0) {
            min_val <- Sys.Date()
            max_val <- Sys.Date()
          } else {
            min_val <- min(date_vals)
            max_val <- max(date_vals)
          }
          if (is.null(filter_def$value)) {
            selected <- c(min_val, max_val)
          } else {
            selected <- filter_def$value
          }
          include_missing <- if (is.null(filter_def$include_missing)) TRUE else filter_def$include_missing
          tagList(
            dateRangeInput(
              inputId = ns(paste0("filter_", safe_id)),
              label = var_name,
              start = selected[1],
              end = selected[2],
              min = min_val,
              max = max_val
            ),
            checkboxInput(
              inputId = ns(paste0("filter_", safe_id, "_missing")),
              label = "Include Missing/NA",
              value = include_missing
            )
          )
        } else {
          vec <- data[[var_name]]
          display_vec <- label_missing(vec)
          values <- sort(unique(display_vec))
          if (is.null(filter_def$value)) {
            selected <- values
          } else {
            selected <- filter_def$value
          }
          selectizeInput(
            inputId = ns(paste0("filter_", safe_id)),
            label = var_name,
            choices = values,
            selected = selected,
            multiple = TRUE,
            options = list(placeholder = "Select values")
          )
        }
      }))
    })

    observe({
      vars <- current_vars()
      filters <- state$filters
      if (is.null(filters)) {
        filters <- list()
      }
      for (var_name in vars) {
        safe_id <- make_safe_id(var_name)
        type <- type_map[[var_name]]

        if (type == "continuous") {
          val <- input[[paste0("filter_", safe_id)]]
          if (!is.null(val)) {
            filters[[var_name]] <- list(type = "continuous", value = val)
          }
        } else if (type == "date") {
          range_val <- input[[paste0("filter_", safe_id)]]
          missing_val <- input[[paste0("filter_", safe_id, "_missing")]]
          if (!is.null(range_val)) {
            filters[[var_name]] <- list(
              type = "date",
              value = range_val,
              include_missing = isTRUE(missing_val)
            )
          }
        } else {
          val <- input[[paste0("filter_", safe_id)]]
          if (!is.null(val)) {
            filters[[var_name]] <- list(type = "categorical", value = val)
          }
        }
      }
      state$filters <- filters
    })

    output$record_count <- renderText({
      sprintf("Total records in current selection: %s", nrow(filtered_data()))
    })
  })
}
