#' MillerCoors and US beer price leadership
#'
#' SABMiller and Molson Coors combined their US operations in the
#' MillerCoors joint venture. How large a price increase above the Bertrand
#' benchmark could domestic brewers sustain? In the model, Anheuser-Busch
#' (\code{ABI} in the data) proposes the same dollar addition to each
#' domestic brewer's Bertrand price. This addition is the supermarkup.
#' Modelo and Heineken remain outside the coalition.
#'
#' A brewer can undercut the proposed prices today at the cost of a
#' return to Bertrand competition in future periods. The sustainable
#' supermarkup is limited by the first brewer whose gain from undercutting
#' would outweigh its future losses.
#'
#' The two calibrations give opposite predictions even though both
#' assign half the market to the outside option. Under simple Logit,
#' Anheuser-Busch sets the limit in both periods. A return to Bertrand
#' pricing becomes less costly for it, so the supermarkup falls from
#' 0.95 to 0.86 dollars. Under nested Logit the limit shifts from Molson
#' Coors to MillerCoors and the refitted supermarkup rises from 1.20 to
#' 1.74 dollars. The paper reports 1.73 dollars after the merger.
#'
#' A smaller supermarkup can accompany higher prices because the
#' underlying Bertrand prices also change. The nested fit uses additional
#' information on market elasticity and diversion to imports, so the
#' comparison cannot isolate the effect of nesting alone.
#'
#' Mansley et al. use nested Logit. The
#' \href{https://github.com/oligopod/ioverse/blob/main/experiments/case-replication/miller.md}{independent MillerCoors check}
#' compares both models with and without assigning ABI's marginal costs to
#' the merging products. It identifies the limiting brewer in each case.
#'
#' On June 5, 2008, the DOJ announced it had closed its investigation of the
#' proposed US joint venture without a challenge.
#' \href{https://www.justice.gov/archive/opa/pr/2008/June/08-ag-503.html}{DOJ closing statement}.
#'
#' @format Five rows with premerger \code{brewer}, postmerger owner
#' \code{post}, 2007 dollar \code{price}, volume \code{share} among the five brewers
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
#' data.frame(period = c("Before", "After"), simpleUSD = round(simple, 2),
#'            nestedUSD = round(nested$supermarkup[1:2], 2),
#'            paperUSD = c(1.20, 1.73))
"millerCoors"
