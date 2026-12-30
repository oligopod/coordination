test_that("quality changes shift choice weights without rewriting baseline welfare", {
  registry <- coordination::supportedModels()
  expect_equal(sum(registry$quality), 8L)
  for (game in c("stackelberg", "core_fringe")) for (demand in c("logit", "ces"))
    for (conduct in c("bertrand", "cournot")) {
      args <- list(prices = c(10,11,12,13), shares = c(.2,.18,.16,.14),
                   ownerPre = LETTERS[1:4], demand = demand, conduct = conduct,
                   insideSize = 100)
      ces <- demand == "ces"
      if (ces) args$gamma <- 2.5 else args$alpha <- 1.7
      if (game == "stackelberg") args$leadersPre <- "A" else args$corePre <- "A"
      fit <- do.call(game, args)
      cf <- antitrust::counterfactual(quality = c(Prod2 = .1))
      x <- antitrust::simulate(fit, cf)
      p <- x@pricePost
      ratio <- if (ces) (p / fit@prices)^(-1.5) else exp(-1.7 * (p - fit@prices))
      w <- fit@shares * ratio * c(1, 1.1, 1, 1)
      denom <- sum(w) + 1 - sum(fit@shares)
      expect_equal(as.numeric(antitrust::calcShares(x, FALSE, revenue = ces)),
                   as.numeric(w / denom), tolerance = 1e-7)
      expect_equal(antitrust::calcShares(x, TRUE, revenue = ces),
                   antitrust::calcShares(fit, TRUE, revenue = ces))
      expect_equal(antitrust::calcMargins(x, TRUE), antitrust::calcMargins(fit, TRUE))
      expect_equal(x@mcPost, fit@mcPre)
      expect_true(all(antitrust::checkEquilibrium(x)$status == "pass"))
      loss <- if (ces) denom^(-1/1.5) - 1 else -log(denom)/1.7
      expect_equal(as.numeric(antitrust::CV(x)), as.numeric(fit@mktSize * loss), tolerance = 1e-6)

      path <- antitrust::simulate(fit, antitrust::add_step(cf,
        quality = c(Prod2 = -.1), costs = c(Prod1 = -.02)))
      endpoint <- antitrust::simulate(fit, antitrust::counterfactual(
        quality = c(Prod2 = -.01), costs = c(Prod1 = -.02)))
      last <- antitrust::final_result(path)
      expect_equal(last@pricePost, endpoint@pricePost, tolerance = 1e-6)
      expect_equal(antitrust::calcShares(last, TRUE), antitrust::calcShares(x, FALSE))
      resumed <- antitrust::simulate(path, antitrust::counterfactual(quality = c(Prod2 = 0)))
      expect_equal(antitrust::final_result(resumed)@pricePost, last@pricePost, tolerance = 1e-6)
      expect_error(antitrust::simulate(fit, antitrust::counterfactual(
        exit = "Prod2", quality = c(Prod2 = .1))), "inactive")
    }
})
