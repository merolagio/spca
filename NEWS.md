# spca 2.0.0 (changes from spca 1.1.6)
- MAJOR REDESIGN
- **replaced the power method with Spectra truncated eigendecomposition**
   (via RSpectra headers, `LinkingTo: RSpectra`); made it the default in
   `spca()` (`pm_weights`, `pm_varsel`) and `pca()` (`pm`). Dense
   eigendecomposition still available with `pm* = FALSE`.
- variable selection uses dense eigendecomposition for small subsets
   (< 25 variables), Spectra for larger ones.
- `eps_pm*` and `maxiter_pm*` arguments kept for compatibility but ignored
- `pca()` computes only the `n_comps` leading eigenpairs; for data matrices
   the cross product is not formed.
- **added function `eigvals()`**: it computes all eigenvalues only, 
    returns `vexp` and `cvexp`, and, optionally, scree-plot and qq-plot; 
    new class `eigvals` with `scree_plot()` and `mp_qqplot()` methods
- `scree_plot()` warns and `mp_qqplot()` stops when a `pca` object holds
   only the leading eigenvalues.
-  created new method `diagnostic_plot` for classes `eigvals` and `pca` that
     produces screeplot and qqplot. Optionally merges the plots into one
     using `patchwork`. combined plots are available also from `eigvals()` and `pca()`.
- Added the `show_argument()` S3 generic to display documentation for individual 
   arguments or groups of related arguments, and their values in fitted objects. 
   Methods are available for `function`, `spca`, `pca` and `eigvals` objects.
- Added optional `fixed_cardinality` to `spca()` for forward selection with
    a common or component-specific number of variables. The default is unchanged.
- data matrices: covariance computed as X'X/(n - 1); `eigenvalues` and
   `tot_var` are now on the covariance/correlation scale
- `spca()` returns lists with weights and indices in the order they were
    selected. 
- `spca()` produces weights with signs that give cor(sPC_j, PC_j) > 0.
-  variable selection in the fat C++ backend  behaves as in the tall backend:
    only `r2` is computed, regardless of which objective is chosen. 
- `new_spca()` is more efficient and takes a `pca()` output to increase speed.
    Signs of the weights are aligned to give cor(sPC_j, PC_j) > 0.
- fixed `compare_spca()`  with n_comps = 1
- added automatic detection of indices to `change_sign`
- `compare_spca()` now detects methods names if passed in the object list
- replaced spurious calls to R `stats::cor()` with optimized 
   `corC` with blockwise multiplication. 
- `cor_nocopy()` now passes center and scale to `corC()`.


# spca 1.1.6
- The cpp and R wrapper return indices and weights lists in the selection order
- more efficient new_spca. ita also takes pca() output.

# spca 1.1.5
- Aesthetic touchups

# spca 1.1.4
- spca's parameter `fixed_index_list` now accepts same index in different
   components it also allows to require that only some components have fixed 
   indices.
- **created new class `pca` for pca() output with its own methods**. 
- renamed pca plotting methods to 
    scree_plot and mp_qqplot(). Old functions kept as deprecated
- scree_plot produces x-axis with integer tick-marks
- Heat map has low = red and high = blue
- eliminated help entries in index for deprecated functions
- improved symmetry check for gramian input
- fixed minor bugs in methods, reinforced checks for cor and n_obs in mp_qqplot
    and pca
- reviewed and harmonized vignettes with JSS article    

# spca 1.1.3
**Renamed loadings to weights**
- objects now return `weights`, as documented.
- same changes in C++ code but no need of backcompatibility
- preserved backward compatibility by retaining the old function names as    
   deprecated wrappers for the new S3 methods
- preserved compatibility with older spca objects containing loadings-named 
   elements through internal accessors

**Converted functions to methods and added new ones**
- changed function `aggregate_by_group_spca()` to method `aggregate_by_group()`
- changed function `show_contributions_spca()` to method `show_weights()`
- added  method `show_correlations()`
- changed function `change_weights_sign_spca()` to method `change_sign()`
- changed functions `spca_screeplot()` and `wachter_qqplot()` to methods
    `screeplot_spca()` and `qqplot_spca()`
   -- first argument changed from `eigenvalues` to `pca_obj`
    in `qqplot_spca()`, arguments `n` and `p` changed to `n_vars` and `n_obs`
- added the method show_correlations to visualize the correlations between sPCs
    and their correlation with  the original PCs.
- pca() output takes class c("spca_pca", "spca", "list").

**Other cosmetic changes**
- summary now returns cor_Pcs by default
- removed ggplot warnings aboout missing data


# spca 1.1.2
- fixed cor_with_pcs sign in change_loadings_sign_spca

# spca 1.1.1
- fixes for release
- removed windows only compiler flags
- removed references to deceased website
- various minor changes

# spca 1.1.0

## Major changes

- Added projection SPCA (`method = "pspca"`), including a new C++ implementation.
- Added a dedicated C++ backend for fat matrices, where the number of variables exceeds the number of observations.
- Redesigned the C++ tall-matrix engine for improved speed, memory use, and maintainability.
- Refactored the C++ codebase so large objects are passed by reference where appropriate.
- Added `try`/`catch` wrappers around the main C++ entry points to improve error reporting from compiled code.

## R interface

- Reworked the main `spca()` interface while preserving the core LS-SPCA workflow.
- Rewrote `plot.spca()` with improved bar plots, circular plots, heat maps, grouping support, and plotting controls.
- Rewrote `new_spca()` to make externally computed sparse loading matrices easier to store and inspect as `spca` objects.
- Improved printing and summary methods for `spca` objects.
- Improved comparison tools for multiple sparse PCA fits.
- Added or revised helper functions for grouped summaries, diagnostics, and validation.

## Reliability and testing

- Added a `testthat` test suite.
- Fixed multiple issues in the R interface and C++ backend.
- Improved input validation and error messages.
- Fixed edge cases affecting sparse loadings, component summaries, and variance-explained diagnostics.

## Documentation

- Rewrote and expanded the package documentation.
- Rewrote the vignettes for the revamped package.
- Updated examples to reflect the current interface and available LS-SPCA methods.
- Added documentation for projection SPCA and the tall/fat backend distinction.


# spca 1.0.0

## Major rewrite

- First full release of the revamped `spca` package.
- Replaced the previous computational core with a new C++ backend.
- Added separate computational paths for tall and fat data matrices.
- Added projection SPCA as a new LS-SPCA method.
- Updated the package interface to support the redesigned backend.

## Package structure

- Reorganized internal R and C++ code.
- Improved consistency of returned `spca` objects.
- Updated exported functions and methods to use a common object structure.
- Added tests and revised examples for the new implementation.


# spca 0.9.0

## Development release

- Introduced the new C++ tall-matrix engine.
- Began migration of computational routines from the earlier implementation to the redesigned backend.
- Added preliminary support for projection SPCA.
- Improved memory handling in compiled code.
- Updated internal validation routines.


# spca 0.8.0

## Development release

- Reworked plotting methods for `spca` objects.
- Added improved graphical comparison of loadings and contributions.
- Added support for grouped variables in summaries and plots.
- Revised helper functions used by examples and vignettes.
- Improved documentation of sparse loadings, contributions, VEXP, CVEXP, and component correlations.


# spca 0.7.0

## Development release

- Began the package revamp following version 0.6.0.
- Reorganized the R interface around fitted `spca` objects.
- Improved print and summary output.
- Added early validation and diagnostic improvements.
- Fixed several bugs from the previous CRAN release.


# spca 0.6.0

- Previous CRAN release.