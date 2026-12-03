# Integration with real 'cyclind' objects (skipped when 'cyclind' is not installed)

cyclind_panel <- function(data) {
  start <- as.integer(format(min(data@monthly$date), "%Y"))
  n_years <- length(unique(format(data@monthly$date, "%Y")))
  cs <- cyclind::simulate_cycles(n_years = max(n_years, 8), start = start, seed = 1)
  # name the candidates like the rinow indicators so that classifications match
  k <- min(ncol(cs) - 1L, length(indicators(data)))
  cs <- cs[, c(1L, seq_len(k) + 1L)]
  colnames(cs) <- c("reference", indicators(data)[seq_len(k)])
  cs
}

cyclind_result <- function(data) {
  cs <- cyclind_panel(data)
  meta <- data.frame(name = colnames(cs)[-1], rationale = "early_stage", release_lag = 2)
  suppressWarnings(cyclind::cli_build(cyclind::cli_candidates(cs, "reference", meta = meta)))
}

test_that("a composite leading index from cyclind becomes an indicator", {
  skip_if_not_installed("cyclind")
  res <- cyclind_result(sim)
  expect_s4_class(res, "CliResult")
  skip_if(is.null(res@composite), "cyclind found no composite on the simulated data")
  a <- as_indicator(res)
  expect_true(attr(a, "composite"))
  expect_equal(attr(a, "release_lag"), 2)
  expect_equal(a$value, as.numeric(res@composite@index))
  expect_equal(as_indicator(res@composite, series = "cycle")$value, as.numeric(res@composite@cycle))
  expect_message(sim2 <- add_indicator(sim, res, "cli"), "optimistic")
  m <- sim2@meta[sim2@meta$name == "cli", ]
  expect_equal(m$role, "leading")
  expect_equal(m$group, "composite")
  expect_equal(m$transform, "diff")
  expect_equal(m$release_lag, 60)
})

test_that("a coincident index from cyclind gets the coincident role", {
  skip_if_not_installed("cyclind")
  res <- cyclind_result(sim)
  cci <- tryCatch(suppressWarnings(cyclind::cci_build(res)), error = function(e) NULL)
  skip_if(is.null(cci) || is.null(cci@composite), "cyclind built no coincident index on the simulated data")
  expect_s4_class(cci, "CciResult")
  expect_message(sim2 <- add_indicator(sim, cci, "cci"), "optimistic")
  expect_equal(sim2@meta$role[sim2@meta$name == "cci"], "coincident")
})

test_that("roles are taken from a cyclind classification", {
  skip_if_not_installed("cyclind")
  res <- cyclind_result(sim)
  tab <- cyclind::assessment(res)@table
  r <- roles_from_cyclind(sim, res)
  expected <- ifelse(tab$class %in% c("leading", "coincident", "lagging"), tab$class, "unknown")
  expect_equal(unname(roles(r)[tab$name]), expected)
  expect_equal(roles(roles_from_cyclind(sim, cyclind::assessment(res))), roles(r))
  expect_equal(attr(r, "leads"), stats::setNames(tab$median_lead, tab$name))
})

test_that("roles_from_rcli() still works but is deprecated", {
  tab <- data.frame(name = c("x1", "x2"), class = c("coincident", "leading"))
  expect_warning(r <- roles_from_rcli(sim, tab), "roles_from_cyclind")
  expect_equal(roles(r), roles(roles_from_cyclind(sim, tab)))
})
