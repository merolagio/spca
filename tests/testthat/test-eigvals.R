test_that("eigvals() agrees with the covariance spectrum and variance fractions", {
  X = make_tall_data()
  S = stats::cov(X)
  ref = eigen(S, symmetric = TRUE, only.values = TRUE)$values
  fit = eigvals(X, screeplot = FALSE)

  expect_s3_class(fit, "eigvals")
  expect_equal(fit$n_obs, nrow(X))
  expect_equal(fit$n_vars, ncol(X))
  expect_equal(fit$eigenvalues, ref)
  expect_equal(fit$tot_var, sum(diag(S)))
  expect_equal(fit$vexp, ref / sum(ref))
  expect_equal(fit$cvexp, cumsum(ref / sum(ref)))
  expect_equal(eigvals(S, screeplot = FALSE)$eigenvalues, ref)
  scaled = eigvals(X, scale_data = TRUE, screeplot = FALSE)
  expect_equal(scaled$eigenvalues,
               eigen(stats::cor(X), symmetric = TRUE, only.values = TRUE)$values)
})

test_that("eigvals() uses the reduced spectrum for fat data", {
  X = spca_test_matrices()$X_fat
  S = tcrossprod(X) / (nrow(X) - 1)
  fit = eigvals(X, screeplot = FALSE)
  expect_length(fit$eigenvalues, nrow(X))
  expect_equal(fit$eigenvalues, eigen(S, symmetric = TRUE, only.values = TRUE)$values)
})

test_that("eigvals methods print, tabulate and plot a spectrum", {
  fit = eigvals(make_tall_data(), screeplot = FALSE)
  expect_output(print(fit), "PC1")
  expect_invisible(plot(fit, screeplot = FALSE, qq_plot = FALSE))
  tab = summary(fit, cols = 2, print_table = FALSE, return_table = TRUE)
  expect_equal(dim(tab), c(3L, 2L))
  expect_equal(unname(tab["Eigval", ]), fit$eigenvalues[1:2])
  expect_s3_class(scree_plot(fit, show_plot = FALSE, return_plot = TRUE), "ggplot")
  expect_s3_class(mp_qqplot(fit, n_plot = 4, show_plot = FALSE,
                            return_plot = TRUE), "ggplot")
})

test_that("eigvals() rejects malformed inputs", {
  expect_error(eigvals(1:4), "matrix")
  expect_error(eigvals(matrix(c(1, NA, 3, 4), 2)), "missing")
  expect_error(eigvals(matrix(1:4, nrow = 1)), "n_obs|two rows")
})
