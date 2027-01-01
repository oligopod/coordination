test_that("native chains retain roles, costs, taxes and exits on resumption", {
  for (game in c("stackelberg", "core_fringe")) for (demand in c("logit", "ces")) {
    fit <- .role_path_fixture(game, demand)
    merger <- antitrust::counterfactual(ownership = c(Prod1 = "AB", Prod2 = "AB"),
                                          label = "Merger")
    exit <- antitrust::counterfactual(costs = c(Prod2 = -.1), exit = "Prod3",
                                        label = "Exit")
    path <- antitrust::simulate(fit, antitrust::add_step(merger, exit),
                                revenueRetentionPost = .97)
    later <- antitrust::counterfactual(costs = c(Prod2 = -.2), label = "Later")
    resumed <- antitrust::simulate(path, later)
    same_run <- antitrust::simulate(
      fit, antitrust::add_step(antitrust::add_step(merger, exit), later),
      revenueRetentionPost = .97
    )
    before <- antitrust::result_at(resumed, "Exit")
    after <- antitrust::result_at(resumed, "Later")
    expect_equal(after@firmOwnerPre, c("AB", "AB", "C", "D"))
    role <- if (game == "stackelberg") after@leadersPre else after@corePre
    expect_equal(role, "AB")
    expect_equal(after@mcPre, before@mcPost)
    expect_equal(after@mcPost[2], fit@mcPre[2] * .9 * .8)
    expect_equal(antitrust::getRetention(after), rep(.97, 4))
    expect_equal(antitrust::getRetention(after, FALSE), rep(.97, 4))
    expect_equal(after@slopes, fit@slopes)
    expect_equal(after@pricePre, before@pricePost)
    # A resumed step must retain the exit and the first cost cut in its baseline.
    expect_equal(antitrust::calcMC(after, pre = TRUE), antitrust::calcMC(before, pre = FALSE))
    expect_equal(antitrust::calcMC(after, pre = FALSE)[["Prod2"]], after@mcPost[[2]])
    expect_equal(after@pricePost, antitrust::final_result(same_run)@pricePost)
    expect_true(is.na(after@pricePre[3]))
    expect_true(is.na(after@pricePost[3]))

    residuals <- if (game == "stackelberg") stackelberg_residuals else core_fringe_residuals
    expect_lt(residuals(after)$max, 1e-6)
    expect_lt(residuals(after, FALSE)$max, 1e-6)
    expect_equal(antitrust::summary(resumed)$n_active, c(4L, 3L, 3L))
    expect_equal(names(antitrust::CV(resumed)), c("Merger", "Exit", "Later"))
    expect_true(all(is.na(antitrust::calcPrices(resumed)["Prod3", c("Exit", "Later")])))
  }
})

test_that("named updates preserve untouched owners and reject unavailable products", {
  for (game in c("stackelberg", "core_fringe")) {
    fit <- .role_path_fixture(game)
    solve <- if (game == "stackelberg") stackelberg_simulate else core_fringe_simulate
    role_arg <- if (game == "stackelberg") "leadersPost" else "corePost"
    roles <- stats::setNames(list("A"), role_arg)
    partial <- do.call(solve, c(list(fit, ownerPost = c(Prod2 = "A")), roles))
    full <- do.call(solve, c(list(fit, ownerPost = c("A", "A", "C", "D")), roles))
    expect_equal(partial@pricePost, full@pricePost)
    expect_equal(partial@firmOwnerPost, full@firmOwnerPost)
    expect_error(solve(fit, ownerPost = c(Unknown = "A")), "unknown or inactive")

    path <- antitrust::simulate(fit,
      antitrust::add_step(antitrust::counterfactual(exit = "Prod3")))
    expect_error(antitrust::simulate(path, antitrust::counterfactual(ownership = c(Prod3 = "A"))),
                 "unknown or inactive")
    expect_error(antitrust::simulate(fit,
      antitrust::counterfactual(entry = antitrust::entrant("E1", 0, 1))), "entry")
  }
})

test_that("a signed input-rate path retains its domain and inactive products on resume", {
  fit <- core_fringe(
    prices = c(1, 1.2, .9), shares = c(.20, .15, .10),
    ownerPre = c("A", "A", "B"), corePre = "A",
    conduct = "cournot", output = FALSE, alpha = 1,
    insideSize = 100, price_domain = "real"
  )
  cut <- antitrust::counterfactual(costs = rep(-.999, 3))
  proposal <- antitrust::add_step(cut, exit = "Prod3")
  path <- antitrust::simulate(fit, proposal)
  resumed <- antitrust::simulate(path, antitrust::counterfactual(costs = c(Prod2 = -.1)))
  after <- antitrust::final_result(resumed)
  expect_true(all(after@pricePre[after@subset] < 0))
  expect_true(all(after@pricePost[after@subset] < 0))
  expect_true(is.na(after@pricePre[3]) && is.na(after@pricePost[3]))
  expect_lt(core_fringe_residuals(after)$max, 1e-6)
  expect_lt(core_fringe_residuals(after, FALSE)$max, 1e-6)
})

test_that("fitted role checks and simulation use the same product and firm identities", {
  for (game in c("stackelberg", "core_fringe")) {
    fit <- .role_path_fixture(game)
    caps <- antitrust::model_capabilities(fit)
    role <- if (game == "stackelberg") "leader" else "core"
    expect_equal(caps$status[caps$operation == role], "supported")
    expect_equal(caps$status[caps$operation == "entry"], "unavailable")
    keep <- c(Prod3 = FALSE, Prod1 = TRUE, Prod4 = TRUE, Prod2 = TRUE)
    roles <- c(Prod3 = FALSE, Prod1 = TRUE, Prod4 = FALSE, Prod2 = FALSE)
    proposal <- function(mask) do.call(antitrust::counterfactual,
      c(list(exit = keep), setNames(list(mask), role)))
    named <- proposal(roles)
    expect_identical(antitrust::validate_counterfactual(fit, named), named)
    expect_equal(antitrust::simulate(fit, named)@pricePost,
                 antitrust::simulate(fit, proposal(c(TRUE, FALSE, FALSE, FALSE)))@pricePost)
    expect_error(antitrust::validate_counterfactual(fit, proposal(roles[-1])))
    expect_error(antitrust::validate_counterfactual(fit, proposal(replace(roles, 1, TRUE))),
                 "active")
    expect_error(antitrust::validate_counterfactual(fit,
      antitrust::counterfactual(exit = keep, quality = c(Prod3 = .05))), "inactive")
    step <- antitrust::counterfactual(exit = keep, quality = c(Prod1 = .05))
    path <- antitrust::add_step(step, costs = c(Prod2 = -.1))
    expect_identical(antitrust::validate_counterfactual(fit, path), path)
    bad <- antitrust::add_step(path, ownership = c(Prod3 = "B"))
    expect_error(antitrust::validate_counterfactual(fit, bad), "inactive")
    for (x in list(keep[-1], replace(keep, 1, NA), setNames(keep, rep("Prod1", 4)),
                   setNames(keep, c("missing", names(keep)[-1]))))
      expect_error(antitrust::validate_counterfactual(fit, antitrust::counterfactual(exit = x)))
    solved <- antitrust::simulate(fit, path)
    end <- antitrust::final_result(solved)
    expect_identical(end@subset, c(TRUE, TRUE, FALSE, TRUE))
    expect_equal(end@mcPost[2], fit@mcPre[2] * .9)
    expect_error(antitrust::simulate(solved, antitrust::counterfactual(quality = c(Prod3 = .1))),
                 "inactive")
    next_step <- antitrust::counterfactual(exit = rev(keep), quality = c(Prod2 = .1))
    resumed <- antitrust::final_result(antitrust::simulate(solved, next_step))
    full <- antitrust::final_result(antitrust::simulate(fit, antitrust::add_step(path, next_step)))
    expect_equal(resumed@pricePost, full@pricePost)
    expect_equal(resumed@pricePre, end@pricePost)
  }
})

test_that("CoreFringe Logit Bertrand history restores a clean market state", {
  fit <- core_fringe(
    prices = c(2, 2.2, 2.4), shares = c(.24, .19, .13),
    ownerPre = c("A", "B", "C"), corePre = "A", alpha = 1.3,
    insideSize = 100, priceOutside = .2
  )
  proposal <- antitrust::counterfactual(
    ownership = c(Prod2 = "A"), costs = c(Prod2 = -.08), label = "Merger"
  )

  ordinary <- antitrust::simulate(fit, proposal)
  path <- antitrust::simulate(fit, proposal, return_path = TRUE)
  expect_s4_class(ordinary, "CoreFringeLogit")
  expect_s4_class(path, "CounterfactualPath")
  expect_equal(antitrust::final_result(path)@pricePost, ordinary@pricePost)
  expect_equal(path@initial@pricePre, fit@pricePre)
  expect_equal(path@initial@firmOwnerPre, fit@firmOwnerPre)
  expect_equal(path@initial@subset, fit@subset)
  expect_equal(path@initial@corePre, fit@corePre)
  expect_equal(antitrust::restore_market(fit, fit)@firmOwnerPre, fit@firmOwnerPre)

  next_change <- antitrust::counterfactual(costs = c(Prod3 = -.05))
  resumed <- antitrust::simulate(path, next_change)
  before <- antitrust::final_result(path)
  after <- antitrust::final_result(resumed)
  expect_equal(after@pricePre[after@subset], before@pricePost[before@subset])
  expect_equal(after@mcPre[after@subset], before@mcPost[before@subset])
  expect_equal(after@firmOwnerPre, before@firmOwnerPost)
  expect_equal(after@corePre, before@corePost)
  expect_lt(core_fringe_residuals(after, pre = TRUE)$max, 1e-6)
  expect_lt(core_fringe_residuals(after, pre = FALSE)$max, 1e-6)

  expect_error(
    antitrust::simulate(fit, proposal, revenueRetentionPost = c(.8, 1, 1),
                        return_path = TRUE),
    "revenueRetentionPost change"
  )
  two_steps <- antitrust::add_step(proposal, costs = c(Prod3 = -.05))
  legacy_path <- antitrust::simulate(
    fit, two_steps, revenueRetentionPost = c(.8, 1, 1)
  )
  expect_null(legacy_path@diagnostics$history)
  expect_equal(antitrust::getRetention(antitrust::final_result(legacy_path)),
               c(.8, 1, 1))
})

test_that("history recording rejects unsupported native games", {
  fit <- .role_path_fixture("core_fringe", "ces")
  proposal <- antitrust::counterfactual(costs = c(Prod1 = -.05))
  expect_error(antitrust::simulate(fit, proposal, return_path = TRUE),
               "CoreFringeLogit Bertrand")
  fit <- .role_path_fixture("stackelberg", "logit")
  expect_error(antitrust::simulate(fit, proposal, return_path = TRUE),
               "CoreFringeLogit Bertrand")
})
