#' MillerCoors and US beer price leadership
#'
#' SABMiller and Molson Coors combined their US operations in the
#' MillerCoors joint venture. In the five-brewer model, Anheuser-Busch
#' InBev (ABI) leads the domestic brewers in setting a common markup above
#' Bertrand prices. Modelo and Heineken remain outside the coalition.
#'
#' The example compares two calibrations with the same outside share
#' of one half. Under simple Logit, ABI's constraint binds before and
#' after the merger. Bertrand punishment becomes less costly for ABI
#' and the sustainable premium falls from 0.95 to 0.86 dollars.
#'
#' Under the two-level nested Logit, the constraint switches from Molson
#' Coors to MillerCoors. The premium rises. The nested calibration also
#' uses market elasticity and domestic-to-import diversion. Comparing the
#' two fits cannot isolate the effect of nesting alone. All premiums are
#' model predictions above each scenario's own Bertrand benchmark.
#'
#' Mansley et al. use nested Logit. The
#' \href{https://github.com/oligopod/ioverse/blob/main/experiments/case-replication/miller.md}{independent MillerCoors check}
#' compares both models with and without assigning ABI's marginal costs to
#' the merging products. It shows which brewer limits the premium in each case.
#'
#' On June 5, 2008, the DOJ announced it had closed its investigation of the
#' proposed US joint venture without a challenge.
#' \href{https://www.justice.gov/archive/opa/pr/2008/June/08-ag-503.html}{DOJ closing statement}.
#'
#' @format Five rows with premerger \code{brewer}, postmerger owner
#' \code{post}, 2007 dollar \code{price}, conditional volume \code{share}
#' and calibrated marginal \code{cost} in the same units as price.
#' @source \insertCite{mansley2023;textual}{coordination}, Table 1 supplies prices, conditional volume shares,
#' calibrated costs, coalition membership and the outside share. Table 4
#' supplies the benchmark supermarkups before and after the joint venture.
#' @references \insertAllCited{}
#' @seealso \code{\link{millerCoorsReplication}}, \code{\link{ple}}, \code{\link{calcSupermarkup}}
#' @examples
#' d <- millerCoors
#' fit <- with(d, ple(prices = price, shares = share * 0.5,
#'   margins = 1 - cost / price, ownerPre = brewer, ownerPost = post,
#'   coalitionPre = 1:3, coalitionPost = 1:3, leader = "ABI"))
#' simple <- vapply(c(TRUE, FALSE), function(pre) {
#'   calcSupermarkup(fit, pre = pre, constrained = TRUE)
#' }, numeric(1))
#' nested <- millerCoorsReplication()$summary
#' data.frame(period = c("Before", "After"), simple,
#'            nested = nested$supermarkup[1:2], paper = c(1.20, 1.73))
"millerCoors"
