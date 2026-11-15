test_that(".validate_id_vector() passes NULL through", {
  expect_null(.validate_id_vector(NULL, "ids"))
})

test_that(".validate_id_vector() returns unique integers", {
  expect_identical(.validate_id_vector(c(3, 1, 3), "ids"), c(3L, 1L))
  expect_identical(.validate_id_vector(c("4", " 5"), "ids"), c(4L, 5L))
})

test_that(".validate_id_vector() extracts the id column from a data frame", {
  df <- data.frame(id_n = c(1468, 1469), plot_name = "loundoungou")
  expect_identical(
    suppressMessages(.validate_id_vector(df, "individual_ids", "id_n")),
    c(1468L, 1469L)
  )
})

test_that(".validate_id_vector() rejects data frames without the id column", {
  df <- data.frame(plot_name = "loundoungou")
  expect_error(.validate_id_vector(df, "individual_ids", "id_n"),
               "not a data frame")
})

test_that(".validate_id_vector() rejects non-numeric values", {
  expect_error(.validate_id_vector(c("12", "loundoungou"), "ids"),
               "numeric IDs")
  expect_error(.validate_id_vector(list(1, 2), "ids"), "atomic vector")
  expect_error(.validate_id_vector(factor(1:2), "ids"), "atomic vector")
  expect_error(.validate_id_vector(TRUE, "ids"), "numeric IDs")
})

test_that(".validate_id_vector() rejects non-whole numbers", {
  expect_error(.validate_id_vector(c(1, 2.5), "ids"), "whole-number")
  expect_error(.validate_id_vector(Inf, "ids"), "whole-number")
})

test_that(".validate_id_vector() drops NA with a warning message", {
  expect_message(res <- .validate_id_vector(c(1, NA), "ids"), "missing")
  expect_identical(res, 1L)
  expect_identical(suppressMessages(.validate_id_vector(NA, "ids")), integer(0))
})

test_that("query_individual_features() fails early on bad ids", {
  expect_error(
    query_individual_features(individual_ids = data.frame(x = "a"),
                              con = "not used"),
    "not a data frame"
  )
  expect_message(
    res <- query_individual_features(individual_ids = integer(0),
                                     con = "not used"),
    "empty"
  )
  expect_equal(nrow(res), 0)
})
