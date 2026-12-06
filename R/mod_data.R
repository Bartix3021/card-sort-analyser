mod_data_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fileInput(ns("file"), "Upload card sort (CSV / Excel)",
      accept = c(".csv", ".xlsx", ".xls")
    ),
    helpText("Long format with columns: participant, card, category."),
    actionLink(ns("use_sample"), "Use sample data")
  )
}

mod_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    data <- reactiveVal(read_cardsort("data/sample_cardsort.csv"))

    observeEvent(input$file, {
      result <- tryCatch(
        read_cardsort(input$file$datapath, tools::file_ext(input$file$name)),
        error = \(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (!is.null(result)) data(result)
    })

    observeEvent(input$use_sample, data(read_cardsort("data/sample_cardsort.csv")))

    data
  })
}
