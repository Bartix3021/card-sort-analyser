mod_similarity_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      selectInput(ns("method"), "Linkage method",
        choices = c("average", "complete", "single", "ward.D2")
      ),
      sliderInput(ns("k"), "Number of clusters", min = 2, max = 10, value = 4)
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("Similarity matrix"), plotly::plotlyOutput(ns("heatmap"))),
      card(full_screen = TRUE, card_header("Dendrogram"), plotOutput(ns("dendrogram")))
    )
  )
}

mod_similarity_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    sim <- reactive(similarity_matrix(data()))
    hc <- reactive(cluster_cards(sim(), input$method))

    observe({
      n <- nrow(sim())
      updateSliderInput(session, "k", max = max(2, n - 1), value = min(input$k, n - 1))
    })

    output$heatmap <- plotly::renderPlotly({
      ord <- hc()$labels[hc()$order]
      m <- sim()[ord, ord]
      plotly::plot_ly(
        x = colnames(m), y = rownames(m), z = round(m * 100),
        type = "heatmap", colors = "Blues",
        hovertemplate = "%{y} + %{x}: %{z}%<extra></extra>"
      ) |>
        plotly::layout(xaxis = list(title = ""), yaxis = list(title = ""))
    })

    output$dendrogram <- renderPlot({
      dend <- stats::as.dendrogram(hc()) |>
        dendextend::color_branches(k = input$k) |>
        dendextend::color_labels(k = input$k)
      par(mar = c(3, 1, 1, 12))
      plot(dend, horiz = TRUE)
    })
  })
}
