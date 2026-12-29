test_that("exact core-fringe Logit covers hard roles and boundary k", {
  p <- c(10, 11, 12, 13, 14); s <- c(.12, .11, .10, .09, .08)
  owner <- c("A", "A", "B", "C", "C")
  for (conduct in c("bertrand", "cournot")) for (core in list(character(), "A", unique(owner))) {
    fit <- core_fringe(p, s, rep(NA_real_, 5), ownerPre = owner, corePre = core,
                       conduct = conduct, alpha = 1.4, insideSize = 100,
                       priceOutside = .2, control.equ = list())
    expect_s4_class(fit, "CoreFringeLogit")
    expect_equal(unname(fit@pricePre), p, tolerance = 1e-7)
    expect_lt(fit@diagnostics$baselineReproductionRelative, 2e-7)
    roles <- core_fringe_residuals(fit)
    expect_lt(roles$max, 2e-7)
    expect_length(roles$core, sum(owner %in% core))
    expect_length(roles$fringe, sum(!owner %in% core))
    expect_lt(roles$maxCoreFOCResidual, 2e-7)
    expect_lt(roles$maxFringeFOCResidual, 2e-7)
    expect_equal(unname(calcMargins(fit)), unname(fit@diagnostics$impliedMargins), tolerance = 1e-8)
  }
})

test_that("exact core-fringe CES covers hard roles and missing margins", {
  p <- c(10, 11, 12, 13, 14); s <- c(.12, .11, .10, .09, .08)
  owner <- c("A", "A", "B", "C", "C")
  for (conduct in c("bertrand", "cournot")) for (core in list(character(), "A", unique(owner))) {
    fit <- core_fringe(p, s, rep(NA_real_, 5), ownerPre = owner, corePre = core,
                       demand = "ces", conduct = conduct, gamma = 2,
                       insideSize = 100, priceOutside = 2,
                       control.equ = list())
    expect_s4_class(fit, "CoreFringeCES")
    expect_equal(unname(fit@pricePre), p, tolerance = 1e-7)
    roles <- core_fringe_residuals(fit)
    expect_lt(roles$max, 2e-7)
    expect_length(roles$core, sum(owner %in% core))
    expect_length(roles$fringe, sum(!owner %in% core))
    expect_lt(roles$maxCoreFOCResidual, 2e-7)
    expect_lt(roles$maxFringeFOCResidual, 2e-7)
  }
})

test_that("core-fringe CES reports the constrained fit for thin fringe margins", {
  shares <- c(.20, .18, .16, .14)
  observed <- rep(.004, 4)
  args <- list(prices = rep(1, 4), shares = shares, margins = observed,
               ownerPre = c("A", "A", "B", "C"), demand = "ces")

  expect_warning(fit <- do.call(core_fringe, args), "upper calibration bound \\(100\\)")
  calibration <- fit@diagnostics$calibration
  expect_true(calibration$boundary)
  expect_identical(calibration$boundarySide, "upper")
  expect_equal(calibration$gamma, 100)
  expect_equal(calibration$lower, 1 + 1e-7)
  expect_equal(calibration$upper, 100)
  expect_equal(fit@diagnostics$impliedMargins, rep(1 / 100, 4))
  expect_equal(fit@diagnostics$residuals, rep(.004 - 1 / 100, 4))
  expect_equal(calibration$objective, 4 * log(.004 / .01)^2)

  args$control.slopes <- list(upper = 500)
  expect_no_warning(fit <- do.call(core_fringe, args))
  expect_equal(fit@diagnostics$gamma, 1 / .004, tolerance = 1e-7)
  expect_false(fit@diagnostics$calibration$boundary)
  expect_true(is.na(fit@diagnostics$calibration$boundarySide))
  expect_equal(fit@diagnostics$impliedMargins, observed, tolerance = 1e-8)

  args$control.slopes <- list(lower = 300, upper = 500)
  expect_warning(fit <- do.call(core_fringe, args), "lower calibration bound \\(300\\)")
  expect_identical(fit@diagnostics$calibration$boundarySide, "lower")
  expect_equal(fit@diagnostics$gamma, 300)

  args$control.slopes <- list(upper = 80)
  expect_warning(fit <- do.call(core_fringe, args), "upper calibration bound \\(80\\)")
  expect_equal(fit@diagnostics$gamma, 80)
})

test_that("mixed core-fringe CES fits both conduct-specific interior margins", {
  shares <- c(.20, .18, .16, .14)
  gamma <- 3
  coreShare <- sum(shares[1:2])
  outsideShare <- 1 - sum(shares)
  coreMargins <- c(
    bertrand = 1 / (1 + (gamma - 1) * (1 - coreShare)),
    cournot = (1 + (gamma - 1) * (outsideShare + coreShare)) /
      (gamma * (1 + (gamma - 1) * outsideShare))
  )
  for (conduct in names(coreMargins)) {
    margins <- c(rep(coreMargins[[conduct]], 2), rep(1 / gamma, 2))
    expect_no_warning(fit <- core_fringe(
      rep(1, 4), shares, margins, ownerPre = c("A", "A", "B", "C"),
      corePre = "A", demand = "ces", conduct = conduct
    ))
    expect_false(fit@diagnostics$calibration$boundary)
    expect_equal(fit@diagnostics$gamma, gamma, tolerance = 1e-7)
    expect_equal(unname(fit@diagnostics$impliedMargins), margins, tolerance = 1e-8)
    expect_equal(unname(fit@pricePre), rep(1, 4), tolerance = 1e-7)
  }
})

test_that("CES reports the boundary with retained profits and respects fixed gamma", {
  args <- list(prices = rep(1, 4), shares = c(.20, .18, .16, .14),
               margins = c(NA, NA, .004, .004), ownerPre = c("A", "A", "B", "C"),
               corePre = "A", demand = "ces", control.slopes = list(upper = 80))
  for (retention in list(rep(1, 4), c(.9, 1, 1, 1))) {
    args$revenueRetentionPre <- retention
    expect_warning(fit <- do.call(core_fringe, args), "upper calibration bound \\(80\\)")
    expect_equal(fit@diagnostics$gamma, 80)
    expect_true(fit@diagnostics$calibration$boundary)
    expect_identical(fit@diagnostics$calibration$boundarySide, "upper")
    expect_equal(unname(fit@diagnostics$impliedMargins[3:4]), rep(1 / 80, 2))
    expect_equal(fit@diagnostics$calibration$objective, 2 * log(.004 * 80)^2)

    expect_no_warning(fit <- do.call(core_fringe, c(args, list(gamma = 250))))
    expect_equal(fit@diagnostics$gamma, 250)
    expect_true(fit@diagnostics$fixedGamma)
    expect_false(fit@diagnostics$calibration$boundary)
    expect_equal(unname(fit@diagnostics$impliedMargins[3:4]), rep(.004, 2))
  }
})

test_that("core-fringe calibrates partial margins and keeps structural costs", {
  p <- c(10, 11, 12, 13); s <- c(.20, .18, .16, .14); owner <- c("A", "A", "B", "C")
  truth <- core_fringe(p, s, rep(NA_real_, 4), ownerPre = owner, corePre = "A",
                       alpha = 2, insideSize = 100, control.equ = list())
  obs <- truth@diagnostics$impliedMargins; obs[2] <- NA_real_
  fit <- core_fringe(p, s, obs, ownerPre = owner, corePre = "A",
                     insideSize = 100, weights = c(1, 4, 2, 1),
                     control.equ = list())
  expect_equal(fit@diagnostics$demandparam, 2, tolerance = 1e-8)
  expect_equal(fit@diagnostics$observedMargins, obs)
  expect_true(all(is.finite(fit@mcPre)))
})

test_that("ownership, cost, combined shocks and exits preserve exact roles", {
  fit <- core_fringe(c(10, 11, 12, 13), c(.20, .18, .16, .14), rep(NA_real_, 4),
                     ownerPre = c("A", "B", "C", "D"), corePre = "A",
                     alpha = 1.7, insideSize = 100, control.equ = list())
  out <- core_fringe_simulate(fit, ownerPost = c("AB", "AB", "C", "D"), corePost = "AB",
                              mcDelta = c(.05, 0, 0, 0), subset = c(TRUE, TRUE, FALSE, TRUE))
  expect_equal(out@corePost, "AB")
  expect_true(is.na(out@pricePost[3]))
  expect_lt(out@diagnostics$counterfactual$max, 2e-7)
  expect_equal(out@mcPost, fit@mcPre * c(1.05, 1, 1, 1))
  expect_identical(out@diagnostics$activeRoles, out@diagnostics$rolesPost)
  expect_error(core_fringe_simulate(fit, ownerPost = c("AB", "AB", "C", "D")), "corePost")
})

test_that("role-specific diagnostics detect perturbed core and fringe prices", {
  fit <- core_fringe(
    c(10, 11, 12, 13), c(.20, .18, .16, .14), rep(NA_real_, 4),
    ownerPre = c("A", "A", "B", "C"), corePre = "A",
    alpha = 1.7, insideSize = 100
  )
  base <- core_fringe_residuals(fit)
  expect_identical(names(base$core), c("Prod1", "Prod2"))
  expect_identical(names(base$fringe), c("Prod3", "Prod4"))
  expect_lt(base$maxCoreFOCResidual, 2e-7)
  expect_lt(base$maxFringeFOCResidual, 2e-7)

  moved_core <- fit@pricePre
  moved_core[1] <- moved_core[1] * 1.02
  expect_gt(core_fringe_residuals(fit, prices = moved_core)$maxCoreFOCResidual,
            1e-6)
  moved_fringe <- fit@pricePre
  moved_fringe[3] <- moved_fringe[3] * 1.02
  expect_gt(core_fringe_residuals(fit, prices = moved_fringe)$maxFringeFOCResidual,
            1e-6)
})

test_that("unsupported local-maximum checks fail explicitly", {
  logit <- core_fringe(
    c(10, 11), c(.2, .15), rep(NA_real_, 2),
    ownerPre = c("A", "B"), corePre = "A", alpha = 1.5
  )
  expect_error(calcPrices(logit, isMax = TRUE), "not implemented")

  ces <- core_fringe(
    c(10, 11), c(.2, .15), rep(NA_real_, 2),
    ownerPre = c("A", "B"), corePre = "A", demand = "ces",
    gamma = 2.2, priceOutside = 1
  )
  expect_error(calcPrices(ces, isMax = TRUE), "not implemented")
})

test_that("input Logit and CES counterfactuals retain hard roles", {
  input <- core_fringe(
    c(10, 11, 12), c(.2, .15, .1), rep(NA_real_, 3),
    ownerPre = c("A", "B", "C"), corePre = "A",
    conduct = "cournot", output = FALSE, alpha = 1.8,
    insideSize = 100
  )
  expect_true(all(input@mcPre > input@pricePre))
  expect_equal(unname(input@pricePre), c(10, 11, 12), tolerance = 1e-7)
  expect_lt(input@diagnostics$maxCoreFOCResidualPre, 2e-7)
  expect_lt(input@diagnostics$maxFringeFOCResidualPre, 2e-7)

  ces <- core_fringe(
    c(10, 11, 12), c(.2, .15, .1), rep(NA_real_, 3),
    ownerPre = c("A", "B", "C"), corePre = "A",
    demand = "ces", conduct = "cournot", gamma = 2.4,
    insideSize = 100, priceOutside = 2
  )
  changed <- core_fringe_simulate(
    ces, ownerPost = c("AB", "AB", "C"), corePost = "AB",
    mcDelta = c(.02, 0, 0)
  )
  expect_true(all(is.finite(changed@pricePost)))
  expect_identical(changed@corePost, "AB")
  expect_equal(changed@mcPost, ces@mcPre * c(1.02, 1, 1))
  expect_lt(changed@diagnostics$maxCoreFOCResidualPost, 2e-7)
  expect_lt(changed@diagnostics$maxFringeFOCResidualPost, 2e-7)
})
