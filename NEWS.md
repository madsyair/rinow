# rinow (development version)

* `ml_model(basis = "legendre", degree = 2)` replaces the monthly lags of each
  indicator by their projections on shifted Legendre polynomials (MIDAS
  weights restricted to a smooth lag polynomial, as in sg-LASSO MIDAS) for
  every machine-learning method; `n_lags` then defaults to 6. This reduces
  the number of features in short quarterly samples.
* The random forest of `ml_model(method = "rf")` is now a quantile
  regression forest: nowcasts come with a 68% interval, so `accuracy()`
  reports its coverage. Its random numbers are fixed and the session's
  random stream is left unchanged.
* `combine_nowcasts(method = "stack")` learns non-negative weights that sum
  to one from past nowcasts whose target was already released (stacked
  regression), shrunk towards equal weights by `shrink`; the weights of every
  nowcast are in `attr(<Evaluation>@results, "weights")`.
* `ml_model(method = "nn")` adds a feed-forward neural network ('nnet', in
  Suggests) on the U-MIDAS features: one hidden layer of `hidden` units,
  weight decay chosen by time-block cross-validation, and the average of ten
  networks with fixed seeds, so nowcasts are reproducible and the session's
  random numbers are untouched. The interface offers it as "Neural network".
* Composite indexes and classifications now come from 'cyclind', the new
  name of 'rcli'. `roles_from_rcli()` is renamed `roles_from_cyclind()`;
  the old name still works but is deprecated. 'cyclind' is listed in
  Suggests (installed from GitHub with
  `remotes::install_github("madsyair/cyclind")`), and new tests build a
  composite and a classification with 'cyclind' when it is installed.
  'cyclind' objects are still recognised by their slots, so 'rinow' works
  without it.
* Indicators now carry a cyclical role (leading, coincident, lagging or
  unknown): `nowcast_data(roles = )`, `set_role()`, `roles()` and
  `indicators(x, role = )`. `roles_from_rcli()` copies the classification
  made by the 'rcli' package (optionally classifying rejected candidates by
  their median lead), and `show()` reports the roles.
* `bridge_model(shift = )` moves leading indicators later by a number of
  months before quarterly aggregation (lag-shifting), using only data
  released by the vintage date.
* The interface records roles in step 2, fills the model indicators by role
  in step 4 and can shift the leading indicators of a bridge equation.

* New `add_indicator()` adds a monthly series to `NowcastData`, and the new
  generic `as_indicator()` turns monthly `ts` objects, data frames and
  composite indexes from the 'rcli' package (`CompositeIndex`, `CliResult`,
  `CciResult`) into indicator tables. 'rcli' objects are recognised by their
  slots, so 'rinow' gains no dependency. Composites get the `"diff"`
  transform, the group `"composite"` and a release lag taken from the
  largest component release lag; a message warns that pseudo real-time
  evaluations with a composite computed on final data are optimistic.

# rinow 0.1.0

* First release: data with release calendars and pseudo real-time vintages;
  AR, bridge, MIDAS (U-MIDAS and Almon), diffusion-index, mixed-frequency DFM
  (with news decomposition), conditional BVAR, Bayesian DFM with Student-t
  errors and stochastic volatility, machine-learning (LASSO, elastic net,
  random forest, XGBoost, sparse-group LASSO MIDAS), bottom-up (GDPNow-type)
  and combination models; pseudo real-time evaluation, accuracy,
  Diebold-Mariano tests and forecast combinations; a bilingual 'shiny'
  interface; Indonesian example data.
