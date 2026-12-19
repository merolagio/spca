test_that("fixed_cardinality sets the stopping point for both backends", {
  m = spca_test_matrices()
  for (X in list(m$X_tall, m$X_fat, m$S_tall)) {
    fit = spca(X, n_comps = 2, fixed_cardinality = 2, alpha = 0.1)
    expect_equal(fit$cardinality, c(2, 2))
    expect_equal(unname(lengths(fit$indices)), c(2L, 2L))

    other = spca(X, n_comps = 2, fixed_cardinality = c(2, 2), alpha = 0.99)
    expect_silent(forced <- spca(X, n_comps = 2, fixed_cardinality = 2,
                                 objective = "cvexp", intensive = TRUE))
    reference = spca(X, n_comps = 2, fixed_cardinality = 2,
                     objective = "r2", intensive = FALSE)
    expect_identical(forced$parameters$objective, "r2")
    expect_false(forced$parameters$intensive)
    expect_equal(forced$indices, reference$indices)
    expect_equal(forced$weights, reference$weights)
    expect_equal(other$indices, fit$indices)
    expect_equal(abs(other$weights), abs(fit$weights))
  }
})

test_that("component-specific cardinalities work for each LS-SPCA variant", {
  X = make_tall_data()
  for (method in c("uspca", "cspca", "pspca")) {
    fit = spca(X, n_comps = 3, method = method, objective = "r2",
               fixed_cardinality = c(1, 2, 3))
    expect_equal(fit$cardinality, 1:3)
    expect_equal(unname(lengths(fit$indices)), 1:3)
  }
})

test_that("fixed cardinalities reproduce the forward selection path", {
  X = make_tall_data()
  usual = spca(X, n_comps = 2, alpha = 0.95, objective = "r2")
  replay = spca(X, n_comps = 2, fixed_cardinality = usual$cardinality)
  expect_equal(replay$indices, usual$indices)
  expect_equal(abs(replay$weights), abs(usual$weights))
  expect_equal(replay$cvexp, usual$cvexp)

  short = spca(X, n_comps = 1, fixed_cardinality = 2)
  long = spca(X, n_comps = 1, fixed_cardinality = 4)
  expect_equal(short$indices[[1]], long$indices[[1]][1:2])
})

test_that("fixed_cardinality rejects invalid sizes and incompatible options", {
  m = spca_test_matrices()
  fit = function(k, ...) spca(m$X_tall, n_comps = 2, fixed_cardinality = k, ...)
  for (k in list(0, -1, 1.5, Inf, numeric(0), "2"))
    expect_error(fit(k), "positive integers")
  expect_error(fit(1:3), "one value per component")
  expect_error(fit(5), "number of variables")
  expect_error(fit(1, method = "uspca"), "order")
  expect_error(fit(2, var_selection = "bkw"), "forward selection")
  expect_error(fit(2, fixed_index_list = list(1:2)), "fixed indices")
  expect_error(spca(m$X_fat, n_comps = 2, fixed_cardinality = 4), "n - 1")
})
