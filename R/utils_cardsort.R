REQUIRED_COLS <- c("participant", "card", "category")

#' Read a card-sort export (CSV or Excel) in long format:
#' one row per participant x card, with the category it was placed in.
read_cardsort <- function(path, ext = tools::file_ext(path)) {
  df <- switch(tolower(ext),
    csv  = readr::read_csv(path, show_col_types = FALSE),
    xlsx = ,
    xls  = readxl::read_excel(path),
    stop("Unsupported file type: .", ext, call. = FALSE)
  )
  validate_cardsort(df)
}

validate_cardsort <- function(df) {
  names(df) <- tolower(trimws(names(df)))
  missing <- setdiff(REQUIRED_COLS, names(df))
  if (length(missing)) {
    stop("Missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  df |>
    dplyr::select(dplyr::all_of(REQUIRED_COLS)) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), \(x) trimws(as.character(x)))) |>
    dplyr::filter(!is.na(card), card != "")
}

#' Card x card similarity: share of participants who put both cards in the same group.
similarity_matrix <- function(df) {
  groups <- interaction(df$participant, df$category, drop = TRUE)
  incidence <- table(groups, df$card) > 0
  co <- crossprod(incidence * 1)
  co / dplyr::n_distinct(df$participant)
}

#' Hierarchical clustering on 1 - similarity.
cluster_cards <- function(sim, method = "average") {
  stats::hclust(stats::as.dist(1 - sim), method = method)
}

summary_stats <- function(df) {
  per_participant <- dplyr::count(dplyr::distinct(df, participant, category), participant)
  list(
    participants = dplyr::n_distinct(df$participant),
    cards = dplyr::n_distinct(df$card),
    unique_categories = dplyr::n_distinct(tolower(df$category)),
    avg_groups = round(mean(per_participant$n), 1)
  )
}
