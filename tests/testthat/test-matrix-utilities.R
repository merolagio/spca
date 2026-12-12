test_that("cor_nocopy() handles a partial second block without changing X", {
  # Row 513 is deliberately distinct so dropping the last block is detectable.
  X = cbind(seq_len(513), seq_len(513) %% 7L, seq_len(513) %% 13L) + 0.25
  X[513, ] = c(-500, 60, 100)
  before = serialize(X, NULL)
  for (center in c(TRUE, FALSE)) {
    for (standardize in c(TRUE, FALSE)) {
      ref = crossprod(scale(X, center = center, scale = standardize)) / (nrow(X) - 1)
      expect_equal(cor_nocopy(X, center, standardize), ref, tolerance = 1e-10)
    }
  }
  expect_identical(serialize(X, NULL), before)
})

test_that("cor_nocopy() handles integer matrices and data frames", {
  X = cbind(1:6, c(3L, 2L, 6L, 1L, 4L, 5L))
  for (input in list(X, as.data.frame(X))) {
    expect_equal(unname(cor_nocopy(input)), unname(stats::cor(X)))
    expect_equal(unname(cor_nocopy(input, scale = FALSE)), unname(stats::cov(X)))
  }
})

test_that("var2cor() agrees with cov2cor() and zero variances are handled", {
  S = stats::cov(make_tall_data())
  expect_equal(unname(var2cor(S)), unname(stats::cov2cor(S)))
  X = cbind(1:10, rep(0.1, 10))
  expect_equal(cor_nocopy(X, scale = FALSE)[, 2], c(0, 0))
  expect_error(cor_nocopy(X), "zero norm")
  expect_error(var2cor(diag(c(1, 0))))
})
