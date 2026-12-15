library(shiny)

placeholder <- function(label) p(class = "csa-placeholder", sprintf("This is the %s tab.", label))

csa_tabs <- list(
  about        = list("About", mod_about_ui("about")),
  data         = list("Data", mod_data_ui("data")),
  similarity   = list("Similarity", placeholder("Similarity")),
  distance     = list("Distance", placeholder("Distance")),
  histogram    = list("Histogram", placeholder("Histogram")),
  cooccurrence = list("Co-Occurrence", placeholder("Co-Occurrence")),
  map          = list("Similarity Map", placeholder("Similarity Map")),
  dendrogram   = list("Dendrogram", placeholder("Dendrogram")),
  results      = list("Results", placeholder("Results"))
)

csa_shell <- function(tabs) {
  ids <- names(tabs)
  div(
    class = "csa-app",
    tags$header(
      class = "csa-top",
      div(class = "csa-brand", h2("csa"), span("Card Sorting Analysis")),
      tags$nav(
        class = "csa-toolbar", `aria-label` = "Sections",
        lapply(ids, \(id) tagList(
          tags$input(
            type = "radio", name = "csa-tab", id = paste0("tab-", id), value = id,
            checked = if (id == ids[[1]]) NA
          ),
          tags$label(`for` = paste0("tab-", id), tabs[[id]][[1]])
        ))
      )
    ),
    tags$main(
      class = "csa-panels",
      lapply(ids, \(id) div(class = "csa-panel", `data-tab` = id, tabs[[id]][[2]]))
    )
  )
}

ui <- tagList(
  tags$head(
    tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title("csa · Card Sorting Analysis"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(HTML(
      "document.addEventListener('change', e => {
        if (e.target.name !== 'csa-tab') return;
        window.scrollTo(0, 0);
        $(e.target).trigger('shown');
      });"
    ))
  ),
  csa_shell(csa_tabs)
)

server <- function(input, output, session) {
  mod_about_server("about")
  data <- mod_data_server("data")
}

shinyApp(ui, server)
