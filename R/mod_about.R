sample_path <- "data/sample_cardsort.csv"

# Numbered step in "How it works".
about_step <- function(n, title, body) {
  tags$li(
    class = "about-step",
    span(class = "about-step-num", n),
    div(div(class = "about-step-title", title), div(class = "about-muted", body))
  )
}

# The first rows of the sample file, shown as the long layout example.
about_example_table <- function(n = 6) {
  df <- utils::head(utils::read.csv(sample_path, stringsAsFactors = FALSE), n)
  tags$table(
    class = "about-example",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(
      lapply(seq_len(nrow(df)), \(i) tags$tr(lapply(unlist(df[i, ]), tags$td))),
      tags$tr(tags$td(
        colspan = ncol(df), class = "about-example-more",
        "… one row for every card each participant sorted"
      ))
    )
  )
}

about_wide_table <- function(participants = 4, cards = 5) {
  m <- sort_grid(read_cardsort(sample_path))
  m <- m[seq_len(min(participants, nrow(m))), seq_len(min(cards, ncol(m))), drop = FALSE]
  tags$table(
    class = "about-example",
    tags$thead(tags$tr(tags$th(class = "about-example-id"), lapply(colnames(m), tags$th))),
    tags$tbody(lapply(seq_len(nrow(m)), \(i) tags$tr(
      tags$td(class = "about-example-id", rownames(m)[i]),
      lapply(m[i, ], tags$td)
    )))
  )
}

mod_about_ui <- function(id) {
  ns <- NS(id)
  readme <- if (file.exists("README.md")) paste(readLines("README.md", warn = FALSE), collapse = "\n") else ""

  div(
    class = "about",

    tags$section(
      class = "about-section about-hero",
      h1("Turn your card sort into a clear structure."),
      p(
        class = "about-lead",
        "Upload the results of an open card sort and csa shows you which cards people group together: ",
        "similarity and distance matrices, a co-occurrence table, a similarity map and a dendrogram you can cut into categories."
      ),
      div(
        class = "about-actions",
        tags$label(`for` = "tab-data", class = "csa-btn csa-btn--primary", "Upload your results"),
        tags$a(
          id = ns("sample"), class = "csa-btn shiny-download-link",
          href = "", target = "_blank", download = NA,
          "Download sample CSV"
        ),
        span(class = "about-subtle", "CSV or Excel (.xlsx, .xls), wide or long layout, detected automatically.")
      )
    ),

    tags$section(
      class = "about-section",
      h3("How it works"),
      tags$ol(
        class = "about-steps",
        about_step(1, "Prepare your results file",
          "A CSV or Excel file in either the wide or the long layout shown below. Keep the category names participants gave, written as they named them, not numbers."),
        about_step(2, "Upload it on the Data tab",
          "Check the summary and the raw data table to confirm your sorts read correctly, or try the app with the sample data first."),
        about_step(3, "Explore the tabs left to right",
          "Start with Similarity and Co-Occurrence to spot strong pairs, then use the Similarity Map and Dendrogram to see clusters, and read the proposed groups under Results.")
      )
    ),

    tags$section(
      class = "about-section",
      h3("What your file can look like"),
      p(
        class = "about-muted about-intro",
        "Each card keeps the ", tags$b("name of the category"), " the participant put it in, not a number. ",
        "In an open sort everyone names groups differently, and that is expected."
      ),
      h4("Wide: one row per participant"),
      p(class = "about-muted about-h4-sub", "Card labels in the header row, one column per card."),
      about_wide_table(),
      p(class = "about-note", "P1, P2, … are shown for reading only; the file can start with the card labels."),
      h4(class = "about-h4-next", "Long: one row per card placement"),
      p(
        class = "about-muted about-h4-sub",
        "Three columns: participant, card and category. Many online card sorting tools export raw results this way."
      ),
      about_example_table(),
      p(
        class = "about-note",
        "In both layouts, cards count as grouped together when one participant gave them the same category name, ",
        "so names do not have to match across participants."
      )
    ),

    tags$section(
      class = "about-section about-readme",
      div(
        class = "about-readme-head",
        h3("Readme"),
        span(class = "about-note", "Scroll for the full text")
      ),
      tags$pre(class = "readme", readme)
    ),

    tags$footer(
      class = "about-footer",
      "Based on ideas from Donna Spencer, ",
      tags$a(class = "csa-link", href = "http://rosenfeldmedia.com/books/card-sorting/", target = "_blank", "Card Sorting")
    )
  )
}

mod_about_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$sample <- downloadHandler(
      filename = "sample_cardsort.csv",
      content = \(file) file.copy(sample_path, file)
    )
  })
}
