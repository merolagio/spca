test_that("spca aligns tall and fat fits like change_sign by default", {
  set.seed(64)
  for (p in c(8, 45)) {
    X = scale(matrix(rnorm(30 * p), 30), scale = FALSE)
    fit = spca(X, n_comps = 3, fixed_cardinality = 3, fat_matrix = p > 30)
    raw = spca(X, n_comps = 3, fixed_cardinality = 3, fat_matrix = p > 30,
               align_signs = FALSE)
    expected = change_sign(raw)
    expect_true(all(fit$cor_with_pc >= 0))
    for (field in c("weights", "weights_list", "scores", "contributions",
                    "spc_cor", "cor_with_pc", "cvexp"))
      expect_equal(fit[[field]], expected[[field]])
  }
})

test_that("new_spca aligns a single component without scores and preserves A", {
  S = diag(c(3, 2, 1))
  A = matrix(c(1, 0, 0), ncol = 1)
  # Force a negative correlation regardless of the eigensolver's convention.
  if (new_spca(A, S = S, align_signs = FALSE)$cor_with_pc > 0) A = -A
  original = A + 0
  raw = new_spca(A, S = S, align_signs = FALSE)
  fit = new_spca(A, S = S)
  expect_equal(A, original)
  expect_equal(as.numeric(raw$cor_with_pc), -1)
  expect_equal(as.numeric(fit$cor_with_pc), 1)
  expect_equal(fit$weights, -raw$weights)
  expect_equal(unname(fit$spc_cor), matrix(1, 1, 1))
  expect_null(fit$scores)
})
