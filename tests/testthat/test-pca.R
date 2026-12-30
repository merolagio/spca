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

test_that("small partial PCA fits use Spectra and keep one-column matrices", {
  X = make_tall_data()
  expect_true(pcaC(X, ncomps = 1L, PM = TRUE)$PM)
  fit = pca(X, n_comps = 1, pm = TRUE, screeplot = FALSE)
  expect_equal(dim(fit$weights), c(ncol(X), 1L))
  expect_equal(dim(fit$scores), c(nrow(X), 1L))
  expect_equal(dim(fit$spc_cor), c(1L, 1L))
})

test_that("partial PCA uses full spectra only when needed", {
  set.seed(23)
  X = scale(matrix(rnorm(360), 60, 6))
  ev = eigvals(X, screeplot = FALSE)
  for (M in list(X, stats::cov(X))) {
    fit = pca(M, n_comps = 5)
    expect_length(fit$eigenvalues, 5L)
    expect_equal(fit$eigenvalues, ev$eigenvalues[1:5], tolerance = 1e-8)
    expect_length(pca(M, n_comps = 2, pm = FALSE)$eigenvalues, 6L)
    expect_length(pca(M)$eigenvalues, 6L)
    expect_equal(pca(M, 2, eigenvalues = ev)$eigenvalues, ev$eigenvalues)
    expect_equal(pca(M, 2, eigenvalues = ev$eigenvalues)$eigenvalues,
                 ev$eigenvalues)
    expect_error(pca(M, 2, eigenvalues = ev$eigenvalues * 2), "do not match")
  }
  expect_length(pca(X, 2, screeplot = TRUE)$eigenvalues, 6L)
  expect_length(pca(X, 2, qq_plot = TRUE)$eigenvalues, 6L)
  Y = scale(matrix(rnorm(240), 12, 20))
  ev = eigvals(Y, screeplot = FALSE)
  expect_length(pca(Y, 3, fat_matrix = TRUE)$eigenvalues, 3L)
  expect_equal(pca(Y, 3, fat_matrix = TRUE, eigenvalues = ev)$eigenvalues,
               ev$eigenvalues[1:11])
})
