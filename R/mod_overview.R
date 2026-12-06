mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    layout_columns(
      value_box("Participants", textOutput(ns("participants")), showcase = icon("users")),
      value_box("Cards", textOutput(ns("cards")), showcase = icon("clone")),
      value_box("Unique categories", textOutput(ns("categories")), showcase = icon("folder")),
      value_box("Avg. groups / participant", textOutput(ns("avg_groups")), showcase = icon("layer-group"))
    ),
    card(card_header("Raw data"), DT::DTOutput(ns("table")))
  )
}

mod_overview_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    stats <- reactive(summary_stats(data()))
    output$participants <- renderText(stats()$participants)
    output$cards <- renderText(stats()$cards)
    output$categories <- renderText(stats()$unique_categories)
    output$avg_groups <- renderText(stats()$avg_groups)
    output$table <- DT::renderDT(data(), filter = "top", options = list(pageLength = 15))
  })
}
