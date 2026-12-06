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
