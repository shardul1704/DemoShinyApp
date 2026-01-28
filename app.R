library(shiny)
library(bslib)
library(DT)
library(plotly)
library(summarytools)
library(table1)
library(writexl)
library(readxl)

source("R/utils.R")
source("modules/mod_datadictionary.R")
source("modules/mod_globalfilters.R")
source("modules/mod_report.R")
source("modules/mod_crosstabs.R")

raw_dict <- readxl::read_xlsx("Data/DataDictionary.xlsx")
dictionary <- normalize_dictionary(raw_dict)

raw_data <- readRDS("Data/Dataset.rds")
coerced <- coerce_dataset(raw_data)
data <- coerced$data
type_map <- coerced$type_map

dictionary <- validate_dictionary_vars(dictionary, data)

dict_present <- dictionary[dictionary$present == "Yes", , drop = FALSE]

state <- reactiveValues(
  filters = list(),
  crosstab_col_var = NULL,
  crosstab_row_vars = character(0),
  report_var = NULL
)

filtered_data <- reactive({
  apply_global_filters(data, state$filters)
})

theme <- bslib::bs_theme(version = 5, bootswatch = "flatly")

ui <- navbarPage(
  title = "Shinyfy Data Explorer",
  id = "main_tab",
  theme = theme,
  header = tagList(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  tabPanel("Data Dictionary", value = "tab_datadict", mod_datadictionary_ui("datadict")),
  tabPanel("Global Variable Filters", value = "tab_filters", mod_globalfilters_ui("filters")),
  tabPanel("Variable Report", value = "tab_report", mod_report_ui("report")),
  tabPanel("Cross Tabulations", value = "tab_crosstab", mod_crosstabs_ui("crosstab"))
)

server <- function(input, output, session) {
  active_tab <- reactive(input$main_tab)

  mod_datadictionary_server(
    "datadict",
    dict = dictionary,
    type_map = type_map,
    state = state
  )

  mod_globalfilters_server(
    "filters",
    dict = dict_present,
    data = data,
    type_map = type_map,
    state = state,
    filtered_data = filtered_data
  )

  mod_report_server(
    "report",
    dict = dict_present,
    data = data,
    type_map = type_map,
    state = state,
    filtered_data = filtered_data
  )

  mod_crosstabs_server(
    "crosstab",
    dict = dict_present,
    data = data,
    type_map = type_map,
    state = state,
    filtered_data = filtered_data,
    active_tab = active_tab
  )

  observeEvent(state$report_var, {
    if (is.null(state$report_var) || !nzchar(state$report_var)) {
      return()
    }
    updateTabsetPanel(session, "main_tab", selected = "tab_report")
  }, ignoreInit = TRUE)
}

shinyApp(ui, server)
