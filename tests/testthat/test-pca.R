test_that("pca() returns a valid object for tall data", {
  X = make_tall_data()

  fit =   suppressWarnings(
    pca(X, n_comps = 3, fat_matrix = FALSE, qq_plot = FALSE)
  )

  expect_pca_object(fit, n_comps = 3, has_scores = TRUE)
  expect_equal(nrow(fit$weights), ncol(X))
})

test_that("pca() returns a valid object for covariance input", {
  S = make_cov_matrix()

  fit =   suppressWarnings(
    pca(S, n_comps = 3, qq_plot = FALSE)
    )
  
  expect_pca_object(fit, n_comps = 3, has_scores = FALSE)
  expect_equal(nrow(fit$weights), ncol(S))
})

test_that("pca() returns a valid object for fat data", {
  X = make_fat_data()
  
  fit = suppressWarnings(
    pca(X, n_comps = 3, fat_matrix = TRUE, qq_plot = FALSE)
    )
  expect_pca_object(fit, n_comps = 3, has_scores = TRUE)
  expect_equal(nrow(fit$weights), ncol(X))
})

test_that("pca() supports the power-method backend", {
  X = make_tall_data()

  fit = suppressWarnings(
    pca(X, n_comps = 2, fat_matrix = FALSE, pm = TRUE, qq_plot = FALSE)
  )

  expect_pca_object(fit, n_comps = 2, has_scores = TRUE)
})

test_that("pca() rejects invalid inputs", {
  X = make_tall_data()

  expect_warning(pca(X, n_comps = 0, qq_plot = FALSE))
  expect_error(pca(X, n_comps = 2, fat_matrix = NA, qq_plot = FALSE))
  expect_error(pca(X, n_comps = 2, eps_pm = -1, qq_plot = FALSE))
  expect_error(pca(X, n_comps = 2, maxiter_pm = 0, qq_plot = FALSE))
})

test_that("Spectra and dense PCA agree on leading eigenvalues", {
  # The smaller dimension must exceed the Spectra cutoff of 25.
  set.seed(124)
  X = scale(matrix(rnorm(64 * 32), 64), scale = FALSE)
  expect_true(pcaC(X, ncomps = 3L, PM = TRUE)$PM)
  fast = pca(X, n_comps = 3, pm = TRUE, screeplot = FALSE)
  dense = pca(X, n_comps = 3, pm = FALSE, screeplot = FALSE)
  expect_equal(fast$eigenvalues[1:3], dense$eigenvalues[1:3], tolerance = 1e-8)
})

test_that("small PCA problems fall back to dense Eigen and keep one-column matrices", {
  X = make_tall_data()
  expect_false(pcaC(X, ncomps = 1L, PM = TRUE)$PM)
  fit = pca(X, n_comps = 1, pm = TRUE, screeplot = FALSE)
  expect_equal(dim(fit$weights), c(ncol(X), 1L))
  expect_equal(dim(fit$scores), c(nrow(X), 1L))
  expect_equal(dim(fit$spc_cor), c(1L, 1L))
})
