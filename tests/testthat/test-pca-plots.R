test_that("diagnostic_plot combines editable eigenvalue panels", {
  fit = pca(make_tall_data(), n_comps = 3, pm = FALSE, screeplot = FALSE)
  pl = diagnostic_plot(fit, qq_plot = TRUE, combine_plots = TRUE, n_plot = 4, show_plot = FALSE,
            return_plot = TRUE, cor = FALSE, common_var = 1)
  expect_s3_class(pl, "patchwork")
  expect_equal(pl[[1]]$data$eigenvalue, pl[[2]]$data$observed)
  expect_equal(nrow(pl[[1]]$data), 4L)
  pl[[2]] = pl[[2]] + ggplot2::labs(x = "Expected eigenvalues")
  expect_equal(pl[[2]]$labels$x, "Expected eigenvalues")
  expect_no_error(patchwork::patchworkGrob(pl))
})

#screeplot==========
test_that("scree_plot() returns a ggplot object", {
  fit = pca(make_tall_data(), n_comps = 3, pm = FALSE, qq_plot = FALSE)

  pl = scree_plot(fit, n_plot = 4, show_plot = FALSE,
                      return_plot = TRUE)

  expect_s3_class(pl, "ggplot")
})

test_that("scree_plot() accepts pca objects", {
  fit = pca(make_tall_data(), n_comps = 3, pm = FALSE, qq_plot = FALSE)

  expect_no_error(
    scree_plot(fit, show_plot = FALSE)
  )
})

test_that("scree_plot() rejects unsupported objects", {
  expect_error(
    scree_plot(list(values = 1:3), show_plot = FALSE),
    "no applicable method"
  )
})

test_that("scree_plot() rejects spca() fits", {
  fit = spca(make_tall_data(), n_comps = 2, method = "cspca",
             var_selection = "fwd", objective = "cvexp", fat_matrix = FALSE)

  expect_error(
    scree_plot(fit, show_plot = FALSE),
    "no applicable method")
})


#qq-plot==========
test_that("mp_qqplot() returns a ggplot object", {
  fit = pca(make_tall_data(), n_comps = 3, pm = FALSE, qq_plot = FALSE)

  pl = mp_qqplot(fit, n_vars = nrow(fit$weights),
                   n_obs = nrow(make_tall_data()), n_plot = 4,
                   show_plot = FALSE, return_plot = TRUE)

  expect_s3_class(pl, "ggplot")
})

test_that("mp_qqplot() accepts pca objects", {
  X = make_tall_data()
  fit = pca(X, n_comps = 3, pm = FALSE, qq_plot = FALSE)

  expect_no_error(
    mp_qqplot(
      fit,
      n_vars = ncol(X),
      n_obs = nrow(X),
      show_plot = FALSE))
})

test_that("mp_qqplot() rejects unsupported objects", {
  expect_error(
    mp_qqplot(
      list(values = 1:3),
      n_vars = 3,
      n_obs = 10,
      show_plot = FALSE),
    "no applicable method"
  )
})

test_that("mp_qqplot() rejects spca() fits", {
  fit = spca(make_tall_data(), n_comps = 2, method = "cspca",
             var_selection = "fwd", objective = "cvexp", fat_matrix = FALSE)

  expect_error(
    mp_qqplot(fit, n_vars = 3, n_obs = 10, show_plot = FALSE),
    "no applicable method"
  )
})

test_that("eigvals diagnostics return the requested panels", {
  fit = eigvals(make_tall_data(), screeplot = FALSE)
  both = diagnostic_plot(fit, qq_plot = TRUE, show_plot = FALSE,
                         return_plot = TRUE, cor = FALSE, common_var = 1)
  expect_named(both, c("screeplot", "qq_plot"))
  expect_s3_class(both$screeplot, "ggplot")
  expect_s3_class(both$qq_plot, "ggplot")
  expect_s3_class(plot(fit, qq_plot = TRUE, combine_plots = TRUE, show_plot = FALSE,
                       return_plot = TRUE, cor = FALSE, common_var = 1), "patchwork")
})

test_that("combined diagnostics respect individual plot flags", {
  expect_false(formals(pca)$screeplot)
  X = make_tall_data()
  for (fun in list(pca, eigvals)) {
    expect_warning(fit <- fun(X, screeplot = TRUE, combine_plots = TRUE),
                   "cannot combine figures because qq_plot is not produced with qq_plot = FALSE")
    expect_warning(fun(X, screeplot = FALSE, qq_plot = TRUE,
                       combine_plots = TRUE), "screeplot = FALSE")
    expect_no_warning(fun(X, screeplot = TRUE, qq_plot = TRUE,
                          combine_plots = TRUE))
    expect_warning(none <- diagnostic_plot(fit, screeplot = FALSE,
                                           combine_plots = TRUE),
                   "screeplot = FALSE.*qq_plot = FALSE")
    expect_null(none)
  }
})

test_that("pca plot flags require logical values", {
  X = make_tall_data()
  expect_false(formals(pca)$screeplot)
  expect_false(formals(pca)$qq_plot)
  expect_error(pca(X, screeplot = NULL), "screeplot must be TRUE or FALSE")
  expect_error(pca(X, qq_plot = NULL), "qq_plot must be TRUE or FALSE")
})
