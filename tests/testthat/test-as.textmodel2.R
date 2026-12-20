
seed <- as.seedwords(data_dictionary_sentiment)

test_that("as.textmodel_lss works with textmodel_wordvector", {

  skip_if_not(utils::packageVersion("wordvector") >= "0.6.0")

  # spatial
  wov <- readRDS("../data/word2vec.RDS")
  lss <- as.textmodel_lss(wov, seed, spatial = TRUE)

  expect_equal(lss$beta_type, "similarity")
  expect_equal(lss$embedding, t(wov$values))
  expect_identical(lss$frequency, wov$frequency)
  expect_identical(
    names(lss$frequency),
    names(lss$frequency)
  )
  expect_identical(
    names(lss$beta),
    names(lss$frequency)
  )
  expect_error(
    as.textmodel_lss(wov, seed, spatial = FALSE),
    "x must be trained with normalize = FALSE"
  )

  # probabilistic
  wov2 <- readRDS("../data/word2vec-prob.RDS")
  lss2 <- as.textmodel_lss(wov2, seed, spatial = FALSE)

  expect_equal(lss2$beta_type, "probability")
  expect_true(is.null(lss2$embedding))
  expect_identical(lss2$frequency, wov2$frequency)
  expect_identical(
    names(lss2$frequency),
    names(wov2$frequency)
  )
  expect_identical(
    names(lss2$beta),
    names(lss2$frequency)
  )

  # single seed
  lss3 <- as.textmodel_lss(wov2, "good", spatial = FALSE)
  expect_true(is.null(lss3$embedding))
  expect_identical(lss3$frequency, wov2$frequency)
  expect_identical(
    names(lss3$frequency),
    names(wov2$frequency)
  )
  expect_identical(
    names(lss3$beta),
    names(lss3$frequency)
  )

  # prob_mode
  seed <- c("health" = 1, "hope" = 1, "waste" = -1)
  lss4 <- as.textmodel_lss(wov2, seed, prob_mode = "mean")
  expect_equal(
    lss4$seeds_weighted,
    c("health" = 0.5, "hope" = 0.5, "waste" = -1)
  )
  lss5 <- as.textmodel_lss(wov2, seed, prob_mode = "max")
  expect_equal(
    lss5$seeds_weighted,
    c("health" = 1, "hope" = 1, "waste" = -1)
  )
  expect_error(
    as.textmodel_lss(wov2, seed, prob_mode = "xxx"),
    "'arg' should be one of \"mean\", \"max\""
  )
  expect_error(
    as.textmodel_lss(wov2, seed, prob_mode = "max", spatial = TRUE),
    "prob_mode must be \"mean\" when spatial = TRUE"
  )
})
