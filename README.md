# coordination

When two firms merge, will their rivals raise prices or simply sell
more? Can a group of firms sustain a price increase when each has an
incentive to undercut it? `coordination` extends
[antitrust](https://oligopod.github.io/antitrust/) to study both
questions.

## Installation

Run this in a fresh R session.

```r
install.packages("coordination", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

## How do rivals respond to a merger?

Firm A acquires product B from firm B. The example uses the same letters
for product labels and baseline owners. Fit the same four products twice. In the first market, all
four firms set prices strategically. In the second, A and B form the
strategic core. C and D form a competitive fringe and take the market
price index as given. Each prediction measures the change from that
model’s own baseline.

```r
library(coordination)
market <- list(prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
  margins = c(.40, .38, .35, .25), ownerPre = LETTERS[1:4], labels = LETTERS[1:4],
  insideSize = 1000)
all_firms <- do.call(antitrust::calibrate, c(list("logit", "bertrand"), market))
fringe <- do.call(core_fringe, c(market,
  list(corePre = c("A", "B"), conduct = "bertrand")))
deal <- antitrust::counterfactual(ownership = c(B = "A"))
price_pct <- function(fit) {
  100 * antitrust::calcPriceDelta(antitrust::simulate(fit, deal))
}
data.frame(product = LETTERS[1:4],
  allStrategicPct = round(price_pct(all_firms), 2),
  fringePct = round(price_pct(fringe), 2), row.names = NULL)
```

When all firms act strategically, C and D raise prices by **0.81% and
0.93%**. As fringe firms they sell more at **unchanged prices**. In this
Logit example their costs and markups stay fixed.

[Compare leaders, followers and the competitive fringe](vignettes/role-games.Rmd)

## Could the MillerCoors joint venture sustain higher prices?

Consider the extra amount domestic brewers can charge above competitive
Bertrand prices before one brewer prefers to undercut the others.
The simple Logit model predicts a fall from $0.95 to $0.86. A nested
Logit model predicts a rise from $1.20 to $1.74. This is a change in
the sustainable premium. The underlying Bertrand prices also change.

[Explore the MillerCoors data](https://oligopod.github.io/coordination/reference/millerCoors.html)

## Check the results

The nested model uses additional evidence about demand and switching to
imports. The two predictions cannot tell us the effect of nesting alone.
The independent calculation checks which brewer limits the premium and
how the result changes with production costs.

[Independent MillerCoors check](https://oligopod.github.io/ioverse/experiments/case-replication/miller.html) · [Model equations](https://github.com/oligopod/coordination/blob/main/doc/coordination-model-reference.md)

## Explore further

- [Choose a model for your question](vignettes/coordination.Rmd)
- [Estimate a price leader’s incentives](vignettes/price-leadership.Rmd)
- [Test whether future punishment deters undercutting](vignettes/grim-trigger.Rmd)
- [Model joint pricing in a supply network](https://oligopod.github.io/coordination/reference/coalition_spec.html)

[Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/coordination/issues/new?template=bug_report.yml)
