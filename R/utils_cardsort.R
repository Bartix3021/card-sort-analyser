required_cols <- c("participant", "card", "category")
delimiters <- c(comma = ",", semicolon = ";", tab = "\t", pipe = "|")

is_excel <- function(ext) tolower(ext) %in% c("xlsx", "xls")

import_cardsort <- function(path, ext = tools::file_ext(path), delim = "auto", sheet = NULL,
                            layout = "auto", encoding = "auto") {
  ext <- tolower(ext)
  info <- list(ext = ext, delim = NA_character_, encoding = NA_character_,
               sheet = NA_character_, sheets = character())

  if (is_excel(ext)) {
    info$sheets <- readxl::excel_sheets(path)
    info$sheet <- if (!is.null(sheet) && sheet %in% info$sheets) sheet else info$sheets[[1]]
    raw <- readxl::read_excel(path, sheet = info$sheet, col_types = "text", .name_repair = "minimal")
  } else if (ext == "csv") {
    info$encoding <- if (identical(encoding, "auto")) detect_encoding(path) else encoding
    info$delim <- if (identical(delim, "auto")) detect_delim(path, info$encoding) else delim
    raw <- readr::read_delim(
      path, delim = info$delim, locale = readr::locale(encoding = info$encoding),
      col_types = readr::cols(.default = "c"), name_repair = "minimal", progress = FALSE
    )
  } else {
    stop("Unsupported file type: .", ext, call. = FALSE)
  }

  raw <- as.data.frame(raw, check.names = FALSE)
  info$layout <- if (identical(layout, "auto")) detect_layout(raw) else layout
  long <- if (info$layout == "long") raw else wide_to_long(raw)
  data <- validate_cardsort(long)
  info$empty <- nrow(long) - nrow(data)
  if (!nrow(data)) stop("No sorted cards found in this file.", call. = FALSE)
  list(data = data, info = info)
}

read_cardsort <- function(path, ext = tools::file_ext(path), ...) import_cardsort(path, ext, ...)$data

detect_delim <- function(path, encoding = "UTF-8") {
  first <- readr::read_lines(path, n_max = 1, locale = readr::locale(encoding = encoding))
  if (!length(first)) return(",")
  counts <- vapply(delimiters, \(d) sum(gregexpr(d, first, fixed = TRUE)[[1]] > 0), integer(1))
  if (all(counts == 0)) "," else unname(delimiters[which.max(counts)])
}

detect_encoding <- function(path) {
  guess <- readr::guess_encoding(path, n_max = 1000)
  enc <- if (nrow(guess)) guess$encoding[[1]] else "UTF-8"
  if (enc %in% c("ASCII", "UTF-8")) "UTF-8" else enc
}

detect_layout <- function(raw) {
  if (all(required_cols %in% tolower(trimws(names(raw))))) "long" else "wide"
}

wide_to_long <- function(raw) {
  first <- tolower(trimws(names(raw)[1]))
  has_id <- ncol(raw) > 1 && (is.na(first) || first %in% c("", "participant", "participant id", "participant_id", "id", "sort"))
  ids <- if (has_id) trimws(as.character(raw[[1]])) else rep(NA_character_, nrow(raw))
  unnamed <- is.na(ids) | ids == ""
  ids[unnamed] <- paste0("P", which(unnamed))
  cards <- if (has_id) raw[-1] else raw
  if (!ncol(cards)) stop("No card columns found.", call. = FALSE)
  data.frame(
    participant = rep(ids, each = ncol(cards)),
    card = rep(names(cards), times = nrow(cards)),
    category = as.vector(t(as.matrix(cards))),
    stringsAsFactors = FALSE
  )
}

validate_cardsort <- function(df) {
  names(df) <- tolower(trimws(names(df)))
  missing <- setdiff(required_cols, names(df))
  if (length(missing)) {
    stop("Missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  df |>
    dplyr::select(dplyr::all_of(required_cols)) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), \(x) trimws(as.character(x)))) |>
    dplyr::filter(!is.na(card), card != "", !is.na(category), category != "")
}

sort_grid <- function(df) {
  ps <- unique(df$participant)
  cs <- unique(df$card)
  m <- matrix("", length(ps), length(cs), dimnames = list(ps, cs))
  m[cbind(match(df$participant, ps), match(df$card, cs))] <- df$category
  m
}

participant_sorts <- function(df) {
  by_p <- split(df, factor(df$participant, levels = unique(df$participant)))
  lapply(by_p, \(p) split(p$card, factor(p$category, levels = unique(p$category))))
}

cooccurrence_matrix <- function(df) {
  groups <- interaction(df$participant, df$category, drop = TRUE)
  incidence <- table(groups, df$card) > 0
  co <- crossprod(incidence * 1)
  matrix(co, nrow(co), dimnames = dimnames(co))
}

#' Card x card similarity: share of participants who put both cards in the same group.
similarity_matrix <- function(df) {
  cooccurrence_matrix(df) / dplyr::n_distinct(df$participant)
}

distance_matrix <- function(sim) 1 - sim

pair_values <- function(m) m[upper.tri(m)]

#' Hierarchical clustering on 1 - similarity.
cluster_cards <- function(sim, method = "average") {
  stats::hclust(stats::as.dist(distance_matrix(sim)), method = method)
}

similarity_map <- function(sim) {
  xy <- stats::cmdscale(stats::as.dist(distance_matrix(sim)), k = min(2, nrow(sim) - 1))
  if (ncol(xy) < 2) xy <- cbind(xy, 0)
  data.frame(card = rownames(sim), x = xy[, 1], y = xy[, 2], row.names = NULL)
}

cluster_results <- function(df, hc, k) {
  cl <- stats::cutree(hc, k = k)
  df |>
    dplyr::inner_join(data.frame(card = names(cl), cluster = unname(cl)), by = "card") |>
    dplyr::group_by(cluster) |>
    dplyr::summarise(
      suggested_name = names(which.max(table(category))),
      n_cards = dplyr::n_distinct(card),
      cards = paste(sort(unique(card)), collapse = ", "),
      .groups = "drop"
    ) |>
    dplyr::arrange(cluster)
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
