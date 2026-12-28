# One beer group with two subgroups and a separate outside option.
# h = 1 - sigma1 and k = 1 - sigma2, with 0 < h <= k <= 1.
beer_demand <- function(beta, alpha, h, k) {
  subgroup <- c(1L, 1L, 1L, 2L, 2L)
  same <- outer(subgroup, subgroup, "==")
  logsum <- function(x) max(x) + log(sum(exp(x - max(x))))
  function(p, active) {
    stopifnot(all(active), length(p) == 5L)
    u <- (beta - alpha * p) / h
    inclusive <- c(logsum(u[1:3]), logsum(u[4:5]))
    v <- h / k * inclusive
    inside <- stats::plogis(k * logsum(v))
    within <- exp(u - inclusive[subgroup])
    beer <- within * exp(v[subgroup] - logsum(v))
    s <- inside * beer
    # Rows index quantities, columns index prices.
    J <- -alpha * (diag(s) / h -
      (1 / h - 1 / k) * same * tcrossprod(s, within) -
      (1 / k - 1) * tcrossprod(s, beer) - tcrossprod(s))
    list(share = s, J = J)
  }
}

# Invert shares at observed prices. The outside share and beer share are
# both 1/2, so the log ratio for the top level of the tree is zero.
beer_invert <- function(d, theta) {
  alpha <- theta[1]
  h <- 1 - theta[2]
  k <- 1 - theta[3]
  m <- theta[4]
  p <- d$price
  domestic <- 1:3
  foreign <- 4:5
  subgroup <- c(rep(sum(d$share[domestic]), 3), rep(sum(d$share[foreign]), 2))
  beta <- alpha * p + h * log(d$share / subgroup) + k * log(subgroup)
  demand <- beer_demand(beta, alpha, h, k)
  at_price <- demand(p, rep(TRUE, 5))
  s <- at_price$share
  J <- at_price$J
  # The two independent importers best respond at observed prices.
  # Re-solve their prices in the Bertrand benchmark before inferring
  # domestic costs from the benchmark first-order conditions.
  g <- ple_market(demand, p + s / diag(J), d$brewer, domestic, "ABI",
                  rep(TRUE, 5), 1, p)
  b <- ple_response(g, replace(p, domestic, p[domestic] - m), foreign)
  g$costs <- b - ple_markup(g, b, g$products)
  moments <- c(-sum(J %*% p) / sum(s),
               mean(-colSums(J[foreign, domestic]) / diag(J)[domestic]),
               g$costs)
  list(game = g, moments = moments, beta = beta)
}

#' Reproduce the MillerCoors price leadership counterfactuals
#'
#' Fit the two-level nested Logit in Mansley et al. (2023), Section 3.5,
#' and solve the three scenarios in Table 4. The outside option has share
#' one half. Domestic and imported beers form subgroups within beer.
#'
#' @param source Use \code{"Table 1"} to estimate four parameters from
#'   rounded targets or \code{"Table 2"} to fix the price coefficient,
#'   both nesting parameters and the premerger supermarkup to the published
#'   estimates. Both options recover qualities, costs and timing anew.
#' @details Equation (25) fits the absolute market elasticity (0.500),
#'   domestic-to-import diversion (0.107) and five calibrated costs. We
#'   interpret diversion as the arithmetic mean across domestic brewers
#'   of each brewer's diversion to both importers combined. The first two
#'   squared errors receive 100 times the weight of each cost error.
#'
#'   The common discount factor makes the tightest premerger incentive
#'   constraint bind. ABI leads in all scenarios. In the efficiency scenario
#'   both MillerCoors products take ABI's fitted marginal cost. The Table 1
#'   refit gives supermarkups of 1.205, 1.737 and 1.841 dollars. Using the
#'   four Table 2 estimates reproduces Table 4 to the cent. Published
#'   inputs are rounded. Neither calculation targets postmerger outcomes.
#' @return A list with \code{summary} (Bertrand price weighted by Bertrand
#'   shares, common premium and binding firm), \code{parameters} (positive
#'   price sensitivity, nesting parameters, initial premium and timing),
#'   \code{quality}, \code{moments} (targets and fitted values) and
#'   \code{games} (scenario prices, payoffs and incentive diagnostics).
#' @references \insertRef{mansley2023}{coordination}
#' @seealso \code{\link{millerCoors}}, \code{\link{ple_equilibrium}}
#' @examples
#' result <- millerCoorsReplication()
#' result$summary
#' result$games$merger$slackValues
#' millerCoorsReplication("Table 2")$summary
#' @export
millerCoorsReplication <- function(source = c("Table 1", "Table 2")) {
  source <- match.arg(source)
  d <- coordination::millerCoors
  target <- c(.500, .107, d$cost)
  if (source == "Table 1") {
    # Optimize over h/k and k to impose the nesting inequalities.
    unpack <- function(x) c(x[1], 1 - x[2] * x[3], 1 - x[3], x[4])
    loss <- function(x) {
      error <- beer_invert(d, unpack(x))$moments - target
      sum(c(100, 100, rep(1, 5)) * error^2)
    }
    fit <- stats::nlminb(c(.1, .5, .5, 1), loss,
                         lower = c(.001, .001, .001, 0), upper = c(Inf, 1, 1, Inf),
                         control = list(rel.tol = 1e-12))
    if (fit$convergence != 0) stop("Beer calibration failed: ", fit$message)
    theta <- unpack(fit$par)
  } else {
    theta <- c(.102, .751, .586, 1.201)
  }
  inv <- beer_invert(d, theta)
  g <- inv$game
  delta <- max(ple_solution(g, NA_real_, observed = theta[4])$critical)
  baseline <- ple_solution(g, delta)
  if (abs(baseline$supermarkup - theta[4]) > 1e-7)
    stop("Calibrated timing does not rationalize the premerger supermarkup")
  post <- ple_market(g$demand, g$costs, d$post, g$coalition, g$leader,
                     g$active, g$direction, g$start)
  merger <- ple_solution(post, delta)
  post$costs[d$post == "MillerCoors"] <- g$costs[d$brewer == "ABI"]
  games <- list(baseline = baseline, merger = merger,
                efficiencies = ple_solution(post, delta))
  average <- function(x) {
    s <- g$demand(x$bertrand, g$active)$share
    stats::weighted.mean(x$bertrand, s)
  }
  binding <- function(x) names(which.min(x$slackValues))
  summary <- data.frame(bertrand = vapply(games, average, numeric(1)),
                        supermarkup = vapply(games, "[[", numeric(1), "supermarkup"),
                        binding = vapply(games, binding, character(1)))
  list(summary = summary,
       parameters = setNames(c(theta, delta), c("alpha", "sigma1", "sigma2", "m", "delta")),
       quality = setNames(inv$beta, d$brewer),
       moments = data.frame(target, fitted = inv$moments,
                            row.names = c("elasticity", "diversion", d$brewer)),
       games = games)
}
