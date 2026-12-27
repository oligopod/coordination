\name{coalition_spec}
\alias{coalition_spec}
\title{Choose simultaneous joint pricing in a network market}
\usage{
coalition_spec(demand = "logit", coalition)
}
\arguments{
\item{demand}{One of \code{"logit"}, \code{"logit_nests"}, \code{"ces"}
or \code{"ces_nests"}.}
\item{coalition}{Character vector of at least two distinct product IDs in
the same final market. Include the entire portfolio in this market of each
participating firm. Use IDs rather than the positions used by
\code{calcProducerSurplusGrimTrigger()}.}
}
\description{
Select the static cooperation stage of a Bertrand pricing agreement for
one final market in a supply network. Supply this specification under that
market's name in the \code{models} list of \code{vertical::supply_chain()}.
}
\details{
For the covered prices, the coalition internalizes the network profits of
the participating owners, counting each owner once. The agreement covers
entire portfolios within this market. The same product IDs apply after
ownership changes. A new owner with an uncovered product in this market
would make the coverage incomplete and is rejected. If all the covered
products acquire a single common owner and coverage remains complete,
the agreement adds no further incentives.

The network controls physical flows, ownership across markets, and the
joint equilibrium. Other prices remain under their original decision rules.
The agreement does not change bargaining parties or combine reported profits.
All price decisions are simultaneous. Evaluating the cooperation stage
alone does not establish whether firms would sustain the agreement. For
portfolio deviations, punishment payoffs and discount factors in a
standalone market, use \code{\link{calcProducerSurplusGrimTrigger}()}.
}
\value{
A \code{coordination_coalition_spec}. The shared
\code{\link[antitrust]{network_model}()} generic returns a network model
with Bertrand demand evaluation and joint pricing weights.
}
\examples{
spec <- coalition_spec("logit", coalition = c("cola", "water", "tea"))
rule <- antitrust::network_model(spec)
# A and B pool their pricing decisions. C prices independently.
rule$weights(c("A", "A", "B", "C"), c("cola", "water", "tea", "milk"))
}
