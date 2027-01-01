#' Simulate a counterfactual path in a native coordination game
#'
#' Apply an antitrust counterfactual to a model returned by
#' \code{\link{stackelberg}} or \code{\link{core_fringe}}. The proposal starts
#' at the fitted baseline. Every later step uses the preceding step's solved
#' prices, marginal costs, firm ownership, active products, roles and revenue
#' retention. No demand parameters are recalibrated.
#'
#' @param object A native Stackelberg or core-fringe model.
#' @param ownerPost A \code{\link[antitrust:Counterfactual-class]{Counterfactual}} proposal.
#' @param revenueRetentionPost Optional revenue retention for the first step.
#'   Later steps retain this vector. Recorded paths require the fitted
#'   retention to remain unchanged. Use \code{stackelberg_simulate()} or
#'   \code{core_fringe_simulate()} for the original one-step interface.
#' @param return_path Return a one-step \code{CounterfactualPath} instead of
#'   the solved native model. Supported for CoreFringeLogit Bertrand models.
#' @param ... Reserved.
#' @details Use \code{ownership} for a full positional firm-ID vector or a
#'   named vector of partial updates keyed by active product label. Ownership
#'   matrices are unsupported. \code{costs} accepts proportional changes in
#'   the same full or named form. \code{exit} removes products by label or
#'   index, or supplies a logical active-product mask. An exit persists.
#'   Named logical masks must include every product once. Unnamed masks
#'   use fitted order. Run \code{antitrust::model_capabilities(object)}
#'   to inspect the game and \code{antitrust::validate_counterfactual(object, proposal)}
#'   to check all steps before solving. Validation cannot certify convergence.
#'   \code{leader} applies to Stackelberg models, and \code{core} to
#'   core-fringe models. Each accepts firm IDs, product labels or indices,
#'   or a full logical product mask with FALSE for inactive products. With an omitted role field, each active firm
#'   inherits a role if it contains a surviving product of a firm that held
#'   that role before the step. Supply explicit roles to change that rule.
#'   Use \code{character(0)} for no leaders or no core firms.
#'   Supply \code{quality} as named proportional changes in the attractiveness
#'   of surviving products. A change of 0.1 multiplies the choice weight by
#'   1.1, adding \code{log1p(0.1)} to Logit utility or multiplying the CES
#'   weight by 1.1. Changes compound across steps at fixed marginal costs
#'   unless the step also changes costs.
#'   These games keep fixed product dimensions and do not support entry.
#' @return Validation returns the proposal invisibly. The capability table
#'   lists each operation, status and reason. Simulation returns the solved
#'   native model by default. Set \code{return_path = TRUE} for a one-step
#'   CoreFringeLogit Bertrand history, or supply multiple steps to receive an
#'   antitrust \code{\link[antitrust:CounterfactualPath-class]{CounterfactualPath}}. Resume
#'   the path with \code{antitrust::simulate(path, next_change)} using only
#'   the new steps. Reusing a proposal repeats all its changes. Each step
#'   compares with the previous state. A cost-only step has no new merging
#'   parties, so its merging-party price index is undefined.
#' @seealso See \dQuote{Follow a merger with cost savings} in \code{vignette("role-games", package = "coordination")}.
#' @examples
#' fit <- core_fringe(
#'   prices = c(2, 2.25, 2.5), shares = c(.34, .25, .18),
#'   ownerPre = c("A", "B", "C"), corePre = "A", alpha = 1.4
#' )
#' merger <- antitrust::counterfactual(ownership = c(Prod2 = "A"), label = "Merger")
#' proposal <- antitrust::add_step(merger, costs = c(Prod2 = -.10), label = "Saving")
#' path <- antitrust::simulate(fit, proposal)
#' saving <- antitrust::result_at(path, "Saving")
#' antitrust::calcPrices(saving, pre = FALSE)
#' round(antitrust::calcPrices(path), 3)
#' @name coordination-counterfactuals
#' @aliases validate_counterfactual,CoordinationPathFit-method model_capabilities,CoordinationPathFit-method
#' @importClassesFrom antitrust Counterfactual CounterfactualPath StructuralFit
#' @importMethodsFrom antitrust simulate simulate_steps validate_counterfactual
#' @include Stackelberg.R CoreFringe.R
NULL

methods::setClassUnion("CoordinationRoleModel",
                      c("StackelbergLogit", "StackelbergCES",
                        "CoreFringeLogit", "CoreFringeCES"))
setClass("CoordinationPathFit", contains = "StructuralFit")

.coord_chain_subset <- function(object, pre) {
  if (!pre) return(object@subset)
  active <- attr(object, "antitrust_subset_pre", exact = TRUE)
  if (is.null(active)) rep(TRUE, length(object@shares)) else active
}

.coord_promoted_logit_shares <- function(object, active, revenue) {
  prices <- object@pricePre
  shares <- .coord_logit_shares(.coord_demand_state(object, TRUE), prices, active)
  if (revenue) {
    spending <- prices[active] * shares[active]
    shares[active] <- spending / (sum(spending) + object@priceOutside * (1 - sum(shares)))
  }
  shares
}

.coord_named_update <- function(values, labels, active, baseline, field) {
  keys <- names(values)
  if (is.null(keys)) return(values)
  if (anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) ||
      anyNA(labels) || any(!nzchar(labels)) || anyDuplicated(labels)) {
    stop("named '", field, "' requires unique, non-empty product labels")
  }
  if (any(!keys %in% labels[active])) {
    stop("named '", field, "' references an unknown or inactive product: ",
         paste(setdiff(keys, labels[active]), collapse = ", "))
  }
  baseline[match(keys, labels)] <- values
  baseline
}

.coord_ownership <- function(value, labels, active, baseline) {
  if (is.null(value)) return(baseline)
  ids <- .coord_ids(value, "ownerPost")
  if (any(!nzchar(ids)) || (is.numeric(value) && any(!is.finite(value)))) {
    stop("'ownerPost' must supply non-empty firm IDs")
  }
  names(ids) <- names(value)
  ids <- .coord_named_update(ids, labels, active, baseline, "ownership")
  .coord_ids(ids, "ownerPost", length(labels))
}

.coord_path_roles <- function(value, owner, labels, active, inherited) {
  if (is.null(value)) return(inherited)
  if (is.logical(value)) {
    value <- unname(antitrust::align_market_vector(value, labels, "role"))
    if (length(value) != length(labels) || anyNA(value)) {
      stop("a logical role mask must match the fitted products and contain no missing values")
    }
    value <- which(value)
  }
  if (is.numeric(value)) {
    if (any(!is.finite(value)) || any(value < 1L | value > length(labels) | value != trunc(value))) {
      stop("numeric post roles must be valid product indices")
    }
    if (any(!active[value])) stop("post roles must identify active products")
    return(unique(owner[value]))
  }
  value <- .coord_ids(value, "post role")
  candidates <- unique(owner[active])
  if (all(value %in% candidates)) return(unique(value))
  if (all(value %in% labels[active])) return(unique(owner[match(value, labels)]))
  stop("post roles must identify active firms or active products")
}

.coord_path_active <- function(exit, labels, active) {
  if (is.null(exit)) return(active)
  n <- length(labels)
  if (!is.null(dim(exit))) stop("'exit' must be a product vector")
  if (is.logical(exit)) {
    keep <- unname(antitrust::align_market_vector(exit, labels, "exit"))
    return(.cf_subset(active & .cf_subset(keep, n), n))
  }
  if (is.character(exit)) {
    if (anyDuplicated(labels)) stop("Use indices for duplicate product labels")
    exit <- match(exit, labels)
  }
  if (!is.numeric(exit) || any(!is.finite(exit)) ||
      any(exit < 1L | exit > n | exit != trunc(exit))) {
    stop("'exit' must contain valid product indices or labels")
  }
  active[exit] <- FALSE
  .cf_subset(active, n)
}

# Antitrust's inherited CV and share methods use the same baseline attribute.
# Numerical demand kernels read the slopes directly, so select the appropriate
# copy before each pre-change calculation. Never re-estimate the slope or cost.
.coord_demand_state <- function(object, pre) {
  if (pre) {
    before <- attr(object, "antitrust_meanval_pre", exact = TRUE)
    if (!is.null(before)) object@slopes$meanval <- before
  }
  object
}

.coord_change_quality <- function(object, quality, active) {
  if (is.null(quality)) return(object)
  if (!is.numeric(quality) || !is.null(dim(quality)) || is.null(names(quality)) ||
      any(!is.finite(quality)) || any(quality <= -1))
    stop("'quality' requires named finite changes greater than -1")
  before <- object@slopes$meanval
  change <- .coord_named_update(quality, object@labels, active, numeric(length(before)), "quality")
  ces <- methods::is(object, "CES")
  after <- if (ces) before * (1 + change) else before + log1p(change)
  if (any(!is.finite(after)) || (ces && any(after <= 0)))
    stop("Quality change produced invalid demand weights")
  attr(object, "antitrust_meanval_pre") <- before
  object@slopes$meanval <- after
  object
}

.coord_path_state <- function(object, pre) {
  object <- .coord_demand_state(object, pre)
  attr(object, "antitrust_meanval_pre") <- NULL
  active <- .coord_chain_subset(object, pre)
  prices <- if (pre) object@pricePre else object@pricePost
  prices[!active] <- NA_real_
  costs <- if (pre) object@mcPre else object@mcPost
  owner <- if (pre) object@firmOwnerPre else object@firmOwnerPost
  retention <- antitrust::getRetention(object, pre)
  # The initial state mirrors the fitted premerger outcome. Later states
  # mirror the preceding postmerger outcome, without recalibrating demand.
  d <- object@diagnostics
  d$ownerPre <- d$ownerPost <- owner
  d$mcDelta <- numeric(length(prices))
  d$subset <- active
  residuals <- if (pre) d$residualsPre else d$residualsPost
  d$residualsPre <- d$residualsPost <- residuals
  if (!is.null(d$counterfactual)) d$counterfactual <- residuals
  status <- if (pre) d$solverStatus$pre else d$solverStatus$post
  d$solverStatus <- list(pre = status, post = status)
  if (methods::is(object, "StackelbergLogit") || methods::is(object, "StackelbergCES")) {
    role <- if (pre) object@leadersPre else object@leadersPost
    object@leadersPre <- object@leadersPost <- role
    d$leadersPre <- d$leadersPost <- role
    from <- if (pre) "Pre" else "Post"
    to <- if (pre) "Post" else "Pre"
    d$implicit[[tolower(to)]] <- d$implicit[[tolower(from)]]
    for (key in c("status", "maxDifference")) {
      d$implicit[[paste0(key, to)]] <- d$implicit[[paste0(key, from)]]
    }
  } else {
    role <- if (pre) object@corePre else object@corePost
    object@corePre <- object@corePost <- role
    d$corePre <- d$corePost <- role
    d$baseline <- residuals
    d$rolesPre <- d$rolesPost <- d$activeRoles <- residuals$activeRoles
    for (key in c("maxCoreFOCResidual", "maxFringeFOCResidual")) {
      value <- residuals[[key]]
      d[[key]] <- d[[paste0(key, "Pre")]] <- d[[paste0(key, "Post")]] <- value
      d[[paste0(key, "s")]] <- c(pre = value, post = value)
    }
    if (!is.null(d$impliedMarginsPost)) d$impliedMarginsPost <- calcMargins(object, pre)
  }
  object@diagnostics <- d
  object@pricePre <- object@pricePost <- object@priceStart <- prices
  object@mcPre <- object@mcPost <- costs
  object@firmOwnerPre <- object@firmOwnerPost <- owner
  object@ownerPre <- object@ownerPost <- .coord_owner_matrix(owner)
  object@mcDelta <- numeric(length(prices))
  object@subset <- active
  attr(object, "antitrust_subset_pre") <- active
  antitrust::setRetention(object, retentionPre = retention, retentionPost = retention)
}

.coord_role <- function(object) {
  if (methods::is(object, "StackelbergLogit") || methods::is(object, "StackelbergCES"))
    "leader" else "core"
}

# Validation and simulation use the same transition, up to the solver.
.coord_prepare_step <- function(object, step) {
  changes <- step@changes
  labels <- object@labels
  active <- object@subset
  pre_owner <- object@firmOwnerPre
  owner <- .coord_ownership(changes$ownership, labels, active, pre_owner)
  subset <- .coord_path_active(changes$exit, labels, active)
  object <- .coord_change_quality(object, changes$quality, subset)
  change <- changes$costs
  if (is.null(change)) change <- numeric(length(labels))
  if (!is.numeric(change) || !is.null(dim(change)) || any(!is.finite(change)) || any(change <= -1)) {
    stop("'costs' must be finite proportional changes greater than -1")
  }
  change <- .coord_named_update(change, labels, active, numeric(length(labels)), "costs")
  if (length(change) != length(labels)) stop("'costs' must have one value per product")
  role <- .coord_role(object)
  prior <- if (role == "leader") object@leadersPre else object@corePre
  inherited <- unique(owner[subset & pre_owner %in% prior])
  firms <- .coord_path_roles(changes[[role]], owner, labels, subset, inherited)
  list(object = object, owner = owner, subset = subset, change = change, firms = firms)
}

.coord_path_step <- function(object, step, revenueRetentionPost = NULL) {
  s <- .coord_prepare_step(object, step)
  if (is.null(revenueRetentionPost)) revenueRetentionPost <- antitrust::getRetention(object)
  if (.coord_role(object) == "leader") {
    stackelberg_simulate(s$object, ownerPost = s$owner, leadersPost = s$firms,
                        mcDelta = s$change, subset = s$subset,
                        revenueRetentionPost = revenueRetentionPost)
  } else {
    core_fringe_simulate(s$object, ownerPost = s$owner, corePost = s$firms,
                         mcDelta = s$change, subset = s$subset,
                         revenueRetentionPost = revenueRetentionPost)
  }
}

.coord_path_steps <- function(initial, steps, revenueRetentionPost = NULL) {
  results <- vector("list", length(steps))
  state <- initial
  for (i in seq_along(steps)) {
    results[[i]] <- .coord_path_step(state, steps[[i]],
                                    if (i == 1L) revenueRetentionPost else NULL)
    if (i < length(steps)) state <- .coord_path_state(results[[i]], pre = FALSE)
  }
  results
}

setMethod("validate_counterfactual", "CoordinationPathFit", function(object, counterfactual) {
  if (!methods::is(counterfactual, "Counterfactual")) stop("supply a Counterfactual proposal")
  methods::validObject(counterfactual)
  state <- object@model
  allowed <- c("ownership", "costs", "exit", "quality", object@spec$role)
  for (step in counterfactual@steps) {
    unknown <- setdiff(names(step@changes), allowed)
    if (length(unknown)) {
      stop("this native coordination model does not support counterfactual field(s): ",
           paste(unknown, collapse = ", "))
    }
    s <- .coord_prepare_step(state, step)
    state <- s$object
    state@firmOwnerPre <- s$owner
    state@subset <- s$subset
    if (object@spec$role == "leader") state@leadersPre <- s$firms else state@corePre <- s$firms
  }
  invisible(counterfactual)
})

.coord_fit <- function(object) {
  demand <- if (methods::is(object, "Logit")) "logit" else "ces"
  new("CoordinationPathFit", spec = list(demand = demand, role = .coord_role(object)),
      model = .coord_path_state(object, pre = TRUE))
}

#' @rdname coordination-counterfactuals
#' @param counterfactual A proposed sequence of changes.
#' @exportMethod validate_counterfactual
setMethod("validate_counterfactual", "CoordinationRoleModel", function(object, counterfactual) {
  validate_counterfactual(.coord_fit(object), counterfactual)
})

#' @rdname coordination-counterfactuals
#' @importFrom antitrust model_capabilities
#' @exportMethod model_capabilities
setMethod("model_capabilities", "CoordinationRoleModel", function(object) {
  antitrust::capability_table(
    supported = c("ownership", "costs", "exit", "quality", "path", .coord_role(object)),
    conditional = c(welfare = "Supply market size for aggregate welfare."),
    unavailable = c(entry = "Native games keep a fixed set of products."))
})

setMethod("model_capabilities", "CoordinationPathFit", function(object) {
  model_capabilities(object@model)
})

setMethod("simulate_steps", "CoordinationPathFit", function(object, last_result, steps, ...) {
  initial <- .coord_path_state(last_result, pre = FALSE)
  list(results = .coord_path_steps(initial, steps))
})

#' @importFrom antitrust restore_market
#' @exportMethod restore_market
setMethod("restore_market", "CoordinationPathFit", function(object, result = NULL) {
  if (!.recordable_core(object@model)) stop("Unsupported coordination history")
  antitrust::restore_market(object@model, result)
})

.recordable_core <- function(model) {
  identical(class(model)[[1L]], "CoreFringeLogit") && isTRUE(model@output) &&
    identical(model@conduct, "bertrand")
}

#' @exportMethod restore_market
setMethod("restore_market", "CoreFringeLogit", function(object, result = NULL) {
  if (!.recordable_core(object)) stop("Unsupported core-fringe history")
  if (is.null(result)) return(.coord_path_state(object, pre = TRUE))
  if (!.recordable_core(result)) {
    stop("restore_market supports only CoreFringeLogit Bertrand results")
  }
  .coord_path_state(result, pre = FALSE)
})

#' @rdname coordination-counterfactuals
#' @exportMethod simulate
setMethod("simulate", "CoordinationRoleModel",
          function(object, ownerPost = NULL, revenueRetentionPost = NULL,
                   return_path = FALSE, ...) {
  if (length(list(...))) stop("unsupported arguments for native coordination simulation")
  if (length(return_path) != 1L || is.na(return_path) || !is.logical(return_path))
    stop("'return_path' must be TRUE or FALSE")
  recordable <- .recordable_core(object)
  if (return_path && !recordable)
    stop("return_path is supported only for CoreFringeLogit Bertrand models")
  retention_recordable <- TRUE
  if (recordable && !is.null(revenueRetentionPost)) {
    requested <- tryCatch(as.numeric(revenueRetentionPost), error = function(e) NULL)
    fitted <- as.numeric(antitrust::getRetention(object, TRUE))
    retention_recordable <- !is.null(requested) &&
      length(requested) == length(fitted) && all(is.finite(requested)) &&
      all(requested > 0) && isTRUE(all.equal(requested, fitted))
    if (return_path && !retention_recordable)
      stop("return_path cannot record a revenueRetentionPost change")
  }
  fit <- .coord_fit(object)
  initial <- fit@model
  validate_counterfactual(fit, ownerPost)
  results <- .coord_path_steps(initial, ownerPost@steps, revenueRetentionPost)
  if (length(results) == 1L && !return_path) return(results[[1L]])
  path <- new("CounterfactualPath", initial = initial, steps = ownerPost@steps,
              results = results, diagnostics = list(fit = fit))
  if (recordable && retention_recordable) antitrust::record_history(path) else path
})
