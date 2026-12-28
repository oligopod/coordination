test_that("beer demand inverts shares and differentiates the two nests", {
  d <- millerCoors
  g <- beer_invert(d, c(.102, .751, .586, 1.201))$game
  at_price <- g$demand(d$price, g$active)
  expect_equal(at_price$share, d$share / 2, tolerance = 1e-12)
  for (p in list(d$price, d$price + c(.4, .1, .6, -.2, .1))) {
    J <- numDeriv::jacobian(function(x) g$demand(x, g$active)$share, p)
    expect_equal(g$demand(p, g$active)$J, J, tolerance = 1e-8)
  }
  beta <- c(.701, .491, .381, .645, .471)
  expect_equal(beer_demand(beta, .102, 1, 1)(d$price, g$active),
               ple_logit(beta, -.102, TRUE)(d$price, g$active), tolerance = 1e-12)
})

test_that("the rounded Table 1 refit and Table 2 replay predict Table 4", {
  fit <- millerCoorsReplication()
  replay <- millerCoorsReplication("Table 2")
  expect_lt(max(abs(fit$moments$fitted - fit$moments$target)), .005)
  expect_lt(max(abs(fit$parameters - c(.102, .751, .586, 1.201, .212))), .004)
  expect_lt(max(abs(fit$quality - c(.701, .491, .381, .645, .471))), .001)
  expect_lt(max(abs(fit$summary$supermarkup - c(1.20, 1.73, 1.83))), .011)
  expect_lt(max(abs(fit$summary$bertrand - c(8.52, 8.96, 8.65))), .01)
  expect_equal(round(replay$summary$supermarkup, 2), c(1.20, 1.73, 1.83))
  expect_equal(round(replay$summary$bertrand, 2), c(8.52, 8.96, 8.65))
  for (result in list(fit, replay)) {
    expect_identical(result$summary$binding, c("Molson Coors", rep("MillerCoors", 2)))
    expect_equal(result$games$baseline$prices, millerCoors$price, tolerance = 1e-8)
    for (game in result$games) {
      expect_equal(min(game$slackValues), 0, tolerance = 1e-8)
      expect_lt(game$supermarkup, game$unconstrained)
    }
    slack <- unlist(lapply(result$games, function(g) g$slackValues["ABI"]))
    expect_lt(max(abs(slack - c(.0204, .00890, .00591))), .0003)
  }
})

test_that("ordinary Logit gives a different binding firm and sign", {
  fit <- with(millerCoors, ple(price, share / 2, 1 - cost / price,
    ownerPre = brewer, ownerPost = post, coalitionPre = 1:3, coalitionPost = 1:3,
    leader = "ABI"))
  states <- lapply(c(TRUE, FALSE), function(pre) calcPriceLeadershipParams(fit, pre))
  expect_equal(vapply(states, "[[", numeric(1), "supermarkup"),
               c(.9492591, .8630640), tolerance = 1e-6)
  for (state in states) expect_identical(names(which.min(state$slackValues)), "ABI")
})
