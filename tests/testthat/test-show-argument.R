test_that("argument groups, required arguments and defaults are readable", {
  expect_output(show_argument(spca::spca), "show_groups")
  expect_output(show_argument(spca, group = "show_groups"), "vexp: alpha")
  expect_output(show_argument(spca, "M"), "required")
  expect_error(show_argument(spca, group = "invalid"), "group not available")
  out = capture.output(show_argument(spca, group = c("selection", "sparsity")))
  expect_equal(sum(grepl("^alpha =", out)), 1L)
  expect_false(any(grepl("#selection|#sparsity|\\[0.95\\]", out)))
  expect_output(show_argument(spca, c("alpha","objective")), "objective =")
})

test_that("plot controls are individually accessible", {
  f = utils::getS3method("plot", "spca")
  expect_output(show_argument(f, "color_scale"), "ggplot")
  expect_output(show_argument(f, group = "labels"), "facet_labels")
  expect_output(show_argument(diagnostic_plot, group = "pca_diagnostics"),
                "screeplot")
})

test_that("fitted values are read without evaluating stored expressions", {
  x = scale(iris[,1:4])
  fit = spca(x, n_comps = 2, alpha = .9)
  expect_output(show_argument(fit, "alpha"), "Supplied value: 0.9")
  expect_output(show_argument(fit, "method"), "Value used:")
  fit$call$alpha = quote(stop("do not evaluate"))
  expect_output(show_argument(fit, "alpha"), "alpha = 0.95")
  expect_output(show_argument(pca(x, n_comps = 2, screeplot = FALSE),
                              "n_comps"), "Components fitted: 2")
  ev = eigvals(x, screeplot = FALSE, print_vexp = FALSE)
  expect_output(show_argument(ev, "print_vexp"), "Supplied value: FALSE")
})

test_that("show_default controls signature defaults independently of fit values", {
  expect_output(show_argument(spca, "alpha"), "alpha = 0.95")
  expect_output(show_argument(diagnostic_plot, "qq_plot"), "qq_plot = FALSE")
  out = capture.output(show_argument(spca, group = "vexp", show_default = FALSE))
  expect_false(any(grepl("alpha =|0.95", out, fixed = FALSE)))
  expect_error(show_argument(spca, "alpha", show_default = NULL), "show_default")
  fit = spca(scale(iris[, 1:4]), n_comps = 2, alpha = .9)
  out = capture.output(show_argument(fit, "alpha", show_default = FALSE))
  expect_true(any(grepl("Supplied value: 0.9", out)))
  expect_false(any(grepl("alpha =", out)))
})
