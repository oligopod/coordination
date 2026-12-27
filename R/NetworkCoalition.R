# The same within-market joint-pricing rule is used by the cooperation
# stage in Grim Trigger. Pool only covered products, without closing the
# matrix under transitivity or changing the identity of any legal owner.
.coalition_control <- function(control, covered) {
  control[covered, covered] <- 1
  control
}

# Help is maintained in man/coalition_spec.Rd.
coalition_spec <- function(demand = "logit", coalition) {
  if (!is.character(demand) || length(demand) != 1L ||
      !demand %in% c("logit", "logit_nests", "ces", "ces_nests"))
    stop("Choose logit, logit_nests, ces or ces_nests for coalition pricing")
  if (missing(coalition) || !is.character(coalition) || !is.null(dim(coalition)) ||
      length(coalition) < 2L || anyNA(coalition) || any(!nzchar(trimws(coalition))) ||
      anyDuplicated(coalition))
    stop("coalition requires at least two distinct, nonempty product IDs")
  structure(list(demand = unname(demand), coalition = unname(coalition)),
            class = "coordination_coalition_spec")
}

.coalition_weights <- function(base_weights, coalition) {
  force(base_weights)
  force(coalition)
  function(owner, id) {
    control <- base_weights(owner, id)
    covered <- match(coalition, id)
    if (anyNA(covered))
      stop("Unknown coalition product ID in this market: ",
           paste(coalition[is.na(covered)], collapse = ", "))
    if (any(owner[-covered] %in% owner[covered]))
      stop("The coalition must include every product of each participating owner in this market")
    .coalition_control(control, covered)
  }
}

network_model.coordination_coalition_spec <- function(spec, ...) {
  spec <- coalition_spec(spec[["demand"]], spec[["coalition"]])
  model <- antitrust::network_model(antitrust::model_spec(spec$demand, "bertrand"), ...)
  model$weights <- .coalition_weights(model$weights, spec$coalition)
  model
}
