library(shiny)
library(bslib)

ui <- page_navbar(
  title = "Card Sort Analyser",
  theme = bs_theme(version = 5, preset = "shiny"),
  header = tags$head(tags$elink(rel = "stylesheet", href = "styles.css")),
  sidebar = sidebar(mod_data_ui("data")),
  nav_panel("Overview", mod_overview_ui("overview")),
  nav_panel("Similarity", mod_similarity_ui("similarity"))
)

server <- function(input, output, session) {
  data <- mod_data_server("data")
  mod_overview_server("overview", data)
  mod_similarity_server("similarity", data)
}

shinyApp(ui, server)
