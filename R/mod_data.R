file_icon <- function() {
  HTML('<svg class="data-file-icon" width="28" height="34" viewBox="0 0 28 34" fill="none" aria-hidden="true">
<path d="M3 1h15l7 7v24a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1V2a1 1 0 0 1 1-1z" stroke="currentColor" stroke-width="1.5"/>
<path d="M18 1v7h7" stroke="currentColor" stroke-width="1.5"/>
<path d="M7 16h14M7 21h14M7 26h9" stroke="currentColor" stroke-width="1.5"/></svg>')
}

csa_select <- function(id, choices, disabled = FALSE) {
  tags$select(
    id = id, disabled = if (disabled) NA,
    lapply(seq_along(choices), \(i) tags$option(value = choices[[i]], names(choices)[[i]]))
  )
}
csa_field <- function(id, label, control, hint) {
  div(
    class = "csa-field",
    tags$label(class = "csa-field-label", `for` = id, label),
    div(class = "csa-field-box", control),
    span(class = "csa-field-hint", hint)
  )
}

csa_stat <- function(value, label) {
  div(class = "csa-stat", span(class = "csa-stat-value", value), span(class = "csa-stat-label", label))
}

format_bytes <- function(b) {
  if (b < 1024) paste(b, "B") else if (b < 1024^2) sprintf("%.1f KB", b / 1024) else sprintf("%.1f MB", b / 1024^2)
}

plural <- function(n, word, many = paste0(word, "s")) paste(n, if (n == 1) word else many)

delim_name <- function(d) if (is.na(d)) NULL else names(delimiters)[match(d, delimiters)]

sorts_shown <- 9

mod_data_ui <- function(id) {
  ns <- NS(id)
  div(
    class = "data-page",

    tags$section(
      class = "data-section",
      h3("Import your sort results"),
      p(class = "data-lead", "CSV or Excel (.xlsx, .xls), in the wide or long layout. Category names, not numbers."),

      tags$label(
        class = "input-group data-drop",
        file_icon(),
        span(class = "data-drop-title", "Drop your results file here"),
        span(class = "data-drop-or", "or", span(class = "csa-btn csa-btn--primary", "Browse...")),
        span(class = "data-drop-types", ".csv · .xlsx · .xls"),
        tags$input(id = ns("file"), type = "file", accept = ".csv,.xlsx,.xls", class = "data-drop-input")
      ),
      div(id = ns("file_progress"), class = "shiny-file-input-progress data-progress", div(class = "progress-bar")),

      uiOutput(ns("file_card")),
      uiOutput(ns("notice")),

      div(
        class = "data-options",
        csa_field(ns("delim"), "Separator",
          csa_select(ns("delim"), c("Auto-detect" = "auto", "Comma ( , )" = ",", "Semicolon ( ; )" = ";", "Tab" = "\t", "Pipe ( | )" = "|")),
          textOutput(ns("delim_hint"), inline = TRUE)),
        csa_field(ns("sheet"), "Sheet",
          uiOutput(ns("sheet_select"), inline = TRUE),
          textOutput(ns("sheet_hint"), inline = TRUE)),
        csa_field(ns("layout"), "Layout",
          csa_select(ns("layout"), c("Auto-detect" = "auto", "Wide" = "wide", "Long" = "long")),
          textOutput(ns("layout_hint"), inline = TRUE)),
        csa_field(ns("encoding"), "Encoding",
          csa_select(ns("encoding"), c("Auto-detect" = "auto", "UTF-8" = "UTF-8", "Latin-1 (ISO-8859-1)" = "ISO-8859-1", "Windows-1252" = "windows-1252")),
          textOutput(ns("encoding_hint"), inline = TRUE))
      )
    ),

    tags$section(class = "data-section when-loaded", uiOutput(ns("stats"))),

    tags$details(
      class = "data-fold when-loaded", open = NA,
      tags$summary(h3("Raw data"), span(class = "data-fold-note", textOutput(ns("raw_note"), inline = TRUE))),
      div(class = "data-raw", uiOutput(ns("raw")))
    ),

    tags$details(
      class = "data-fold when-loaded", open = NA,
      tags$summary(h3("Sorts by participant")),
      p(class = "data-lead", "The categories each participant made, with the cards they put in them."),
      uiOutput(ns("sorts"))
    ),

    tags$section(
      class = "data-section when-empty",
      h3("Raw data"),
      div(
        class = "data-empty",
        div(class = "data-empty-title", "No data loaded yet"),
        p("Once a file is imported you will see every sort here, followed by each participant's categories."),
        div(
          class = "data-empty-links",
          actionLink(ns("use_sample"), "Load sample data", class = "csa-link"),
          downloadLink(ns("sample"), "Download sample CSV", class = "csa-link"),
          tags$label(`for` = "tab-about", class = "csa-link", "See the file layouts on About")
        )
      )
    )
  )
}

mod_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    source <- reactiveVal(NULL)
    observeEvent(input$file, source(list(
      path = input$file$datapath, name = input$file$name, size = input$file$size, time = Sys.time()
    )))
    observeEvent(input$use_sample, source(list(
      path = sample_path, name = basename(sample_path), size = file.size(sample_path), time = Sys.time()
    )))
    observeEvent(input$remove, source(NULL))

    ext <- reactive(tolower(tools::file_ext(source()$name %||% "")))
    sheets <- reactive(if (is_excel(ext())) readxl::excel_sheets(source()$path) else character())

    result <- reactive({
      src <- source()
      if (is.null(src)) return(NULL)
      tryCatch(
        import_cardsort(src$path, ext(),
          delim = input$delim %||% "auto", sheet = input$sheet,
          layout = input$layout %||% "auto", encoding = input$encoding %||% "auto"
        ),
        error = \(e) list(error = conditionMessage(e))
      )
    })
    ok <- reactive(!is.null(result()) && is.null(result()$error))
    data <- reactive(if (ok()) result()$data)
    info <- reactive(if (ok()) result()$info)

    output$file_card <- renderUI({
      src <- req(source())
      div(
        class = "data-file", `data-ok` = if (ok()) NA,
        file_icon(),
        div(
          class = "data-file-text",
          div(class = "data-file-name", src$name),
          div(class = "data-file-meta", format_bytes(src$size), " · imported today at ", format(src$time, "%H:%M"))
        ),
        tags$label(`for` = ns("file"), class = "csa-btn", "Replace file..."),
        actionLink(ns("remove"), "Remove", class = "csa-link")
      )
    })

    output$notice <- renderUI({
      r <- req(result())
      if (!is.null(r$error)) {
        return(div(class = "csa-notice csa-notice--danger", tags$b("Could not read this file. "), r$error))
      }
      i <- r$info
      d <- r$data
      how <- if (is_excel(i$ext)) sprintf("from sheet “%s”", i$sheet) else paste(delim_name(i$delim), "separated")
      empty <- if (i$empty == 0) "No empty cells." else paste0(plural(i$empty, if (i$layout == "wide") "empty cell" else "incomplete row"), " skipped.")
      div(
        class = "csa-notice",
        "Read ", tags$b(plural(dplyr::n_distinct(d$participant), "sort")),
        " of ", tags$b(plural(dplyr::n_distinct(d$card), "card")),
        sprintf(" in the %s layout, %s. %s", i$layout, how, empty)
      )
    })

    detected <- \(value, fallback) if (is.null(value) || is.na(value)) fallback else paste("Detected:", value)
    output$delim_hint <- renderText(
      if (!identical(input$delim, "auto")) "Only used for CSV files"
      else detected(if (ok()) delim_name(info()$delim), "Only used for CSV files")
    )
    output$layout_hint <- renderText(
      if (ok() && identical(input$layout, "auto")) detected(info()$layout, "")
      else "Wide: one row per participant. Long: one row per card."
    )
    output$encoding_hint <- renderText(
      if (ok() && identical(input$encoding, "auto")) detected(info()$encoding, "UTF-8 recommended")
      else "UTF-8 recommended"
    )
    output$sheet_select <- renderUI({
      s <- sheets()
      if (length(s)) csa_select(ns("sheet"), stats::setNames(s, s))
      else csa_select(ns("sheet"), c("Choose an Excel file" = ""), disabled = TRUE)
    })
    output$sheet_hint <- renderText(if (length(sheets()) > 1) plural(length(sheets()), "sheet") else "Only for Excel files")

    output$stats <- renderUI({
      s <- summary_stats(req(data()))
      div(
        class = "data-stats",
        csa_stat(s$participants, "participants"),
        csa_stat(s$cards, "cards"),
        csa_stat(s$unique_categories, "distinct category names"),
        csa_stat(s$avg_groups, "categories per participant (avg)")
      )
    })

    grid <- reactive(sort_grid(req(data())))

    output$raw_note <- renderText(sprintf(
      "%s × %s · scroll sideways for all cards",
      plural(nrow(grid()), "row"), plural(ncol(grid()), "column")
    ))

    output$raw <- renderUI({
      m <- grid()
      tags$table(
        tags$thead(tags$tr(tags$th(class = "data-raw-id", "#"), lapply(colnames(m), tags$th))),
        tags$tbody(lapply(seq_len(nrow(m)), \(i) tags$tr(
          tags$td(class = "data-raw-id", rownames(m)[i]),
          lapply(m[i, ], tags$td)
        )))
      )
    })

    output$sorts <- renderUI({
      sorts <- participant_sorts(req(data()))
      n <- length(sorts)
      div(
        class = "data-sorts",
        if (n > sorts_shown) tags$input(type = "checkbox", id = ns("sorts_all"), class = "data-sorts-toggle"),
        div(
          class = "data-masonry",
          lapply(names(sorts), \(p) tags$article(
            class = "data-card",
            div(class = "data-card-head", span(p), span(class = "data-card-meta", plural(length(sorts[[p]]), "category", "categories"))),
            lapply(names(sorts[[p]]), \(g) div(
              class = "data-group",
              div(class = "data-group-head", span(g), span(class = "data-group-count", length(sorts[[p]][[g]]))),
              lapply(sorts[[p]][[g]], \(card) div(class = "data-group-card", card))
            ))
          ))
        ),
        if (n > sorts_shown) tags$label(
          `for` = ns("sorts_all"), class = "csa-link data-sorts-more",
          span(class = "data-sorts-more-off", sprintf("Show all %d participants", n)),
          span(class = "data-sorts-more-on", "Show fewer")
        )
      )
    })

    output$sample <- downloadHandler(
      filename = "sample_cardsort.csv",
      content = \(file) file.copy(sample_path, file)
    )

    data
  })
}
