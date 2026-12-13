df <- validate_cardsort(data.frame(
  participant = c("A", "A", "A", "B", "B", "B"),
  card        = c("x", "y", "z", "x", "y", "z"),
  category    = c("1", "1", "2", "1", "2", "2")
))

test_that("similarity is share of participants grouping cards together", {
  sim <- similarity_matrix(df)
  expect_equal(sim["x", "y"], 0.5)
  expect_equal(sim["y", "z"], 0.5)
  expect_equal(sim["x", "z"], 0)
  expect_equal(unname(diag(sim)), c(1, 1, 1))
})

test_that("missing columns are reported", {
  expect_error(validate_cardsort(data.frame(card = "x")), "participant, category")
})

test_that("co-occurrence counts participants and distance mirrors similarity", {
  co <- cooccurrence_matrix(df)
  expect_equal(co["x", "y"], 1)
  expect_equal(co["x", "x"], 2)
  expect_equal(distance_matrix(similarity_matrix(df))["x", "z"], 1)
  expect_length(pair_values(co), 3)
})

test_that("cluster results list every card once", {
  sim <- similarity_matrix(df)
  res <- cluster_results(df, cluster_cards(sim), k = 2)
  expect_equal(sum(res$n_cards), 3)
  expect_equal(nrow(similarity_map(sim)), 3)
})

test_that("wide files are detected and read, with empty cells skipped", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("Opening Hours;Directions;E-Books", "Contact;Contact;Library", "Visit us;;Library"), path)
  res <- import_cardsort(path)
  expect_equal(res$info$layout, "wide")
  expect_equal(res$info$delim, ";")
  expect_equal(res$info$empty, 1)
  expect_equal(unique(res$data$participant), c("P1", "P2"))
  expect_equal(sort_grid(res$data)["P2", "Directions"], "")
  expect_equal(names(participant_sorts(res$data)$P1), c("Contact", "Library"))
})

test_that("long files are detected", {
  res <- import_cardsort("../../data/sample_cardsort.csv")
  expect_equal(res$info$layout, "long")
  expect_equal(res$info$delim, ",")
  expect_equal(res$info$encoding, "UTF-8")
})
