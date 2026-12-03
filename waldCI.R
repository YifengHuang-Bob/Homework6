setClass(
  "waldCI",
  slots = c(
    estimate = "numeric",
    sterr = "numeric",
    level = "numeric",
    lower = "numeric",
    upper = "numeric"
  )
)

#' Validate a Wald confidence interval
#'
#' @param object A waldCI object
#' @return TRUE if valid, otherwise an error message
setValidity("waldCI", function(object) {
  lengths <- c(
    length(object@estimate),
    length(object@sterr),
    length(object@level),
    length(object@lower),
    length(object@upper)
  )

  if (any(lengths != 1)) {
    return("All slots must contain exactly one value.")
  }

  values <- c(
    object@estimate,
    object@sterr,
    object@level,
    object@lower,
    object@upper
  )

  if (any(!is.finite(values))) {
    return("All values must be finite.")
  }

  if (object@sterr < 0) {
    return("Standard error must be nonnegative.")
  }

  if (object@level <= 0 || object@level >= 1) {
    return("Confidence level must be between 0 and 1.")
  }

  if (object@lower > object@upper) {
    return("Lower bound cannot exceed upper bound.")
  }

  z <- qnorm((1 - object@level) / 2, lower.tail = FALSE)

  expected <- object@estimate + c(-1, 1) * z * object@sterr

  if (any(!is.finite(expected))) {
    return("The implied confidence bounds must be finite.")
  }

  actual <- c(object@lower, object@upper)

  if (!isTRUE(all.equal(actual, expected, tolerance = 1e-10))) {
    return("Confidence bounds are inconsistent with the estimate and standard error.")
  }

  TRUE
})

#' Construct a Wald confidence interval
#'
#' @param level Confidence level between 0 and 1
#' @param mean Point estimate, if supplied
#' @param sterr Standard error, if supplied
#' @param lb Lower confidence bound, if supplied
#' @param ub Upper confidence bound, if supplied
#' @return A validated waldCI object
makeWaldCI <- function(level, mean = NULL, sterr = NULL,
                       lb = NULL, ub = NULL) {

  if (!is.numeric(level) || length(level) != 1 ||
      !is.finite(level) || level <= 0 || level >= 1) {
    stop("Confidence level must be a finite number between 0 and 1.")
  }

  from_stats <- !is.null(mean) && !is.null(sterr) &&
    is.null(lb) && is.null(ub)

  from_bounds <- !is.null(lb) && !is.null(ub) &&
    is.null(mean) && is.null(sterr)

  if (!from_stats && !from_bounds) {
    stop("Supply either mean and sterr, or lb and ub.")
  }

  z <- qnorm((1 - level) / 2, lower.tail = FALSE)

  if (from_stats) {
    if (!is.numeric(mean) || length(mean) != 1 ||
        !is.finite(mean)) {
      stop("Mean must be a single finite number.")
    }

    if (!is.numeric(sterr) || length(sterr) != 1 ||
        !is.finite(sterr) || sterr < 0) {
      stop("Standard error must be a single nonnegative finite number.")
    }

    lb <- mean - z * sterr
    ub <- mean + z * sterr
  }

  if (from_bounds) {
    if (!is.numeric(lb) || length(lb) != 1 ||
        !is.finite(lb) ||
        !is.numeric(ub) || length(ub) != 1 ||
        !is.finite(ub)) {
      stop("Confidence bounds must be finite numbers.")
    }

    if (lb > ub) {
      stop("Lower bound cannot exceed upper bound.")
    }

    mean <- (lb + ub) / 2
    sterr <- (ub - lb) / (2 * z)
  }

  object <- new(
    "waldCI",
    estimate = as.numeric(mean),
    sterr = as.numeric(sterr),
    level = as.numeric(level),
    lower = as.numeric(lb),
    upper = as.numeric(ub)
  )

  validObject(object)

  return(object)
}

#' Display a Wald confidence interval
#'
#' @param object A waldCI object
#' @return The object, invisibly
setMethod("show", "waldCI", function(object) {
  cat(sprintf(
    "%.1f%% Wald confidence interval: [%.4f, %.4f]\n",
    100 * object@level,
    object@lower,
    object@upper
  ))

  cat(sprintf(
    "Estimate: %.4f\nStandard error: %.4f\n",
    object@estimate,
    object@sterr
  ))

  invisible(object)
})

#' Get the lower confidence bound
#'
#' @param object A waldCI object
#' @return The lower confidence bound
setGeneric("lb", function(object) {
  standardGeneric("lb")
})

#' Get the upper confidence bound
#'
#' @param object A waldCI object
#' @return The upper confidence bound
setGeneric("ub", function(object) {
  standardGeneric("ub")
})

#' Get the standard error
#'
#' @param object A waldCI object
#' @return The standard error
setGeneric("sterr", function(object) {
  standardGeneric("sterr")
})

#' Get the confidence level
#'
#' @param object A waldCI object
#' @return The confidence level
setGeneric("level", function(object) {
  standardGeneric("level")
})

#' Extract the lower bound of a Wald confidence interval
#'
#' @param object A waldCI object
#' @return The lower confidence bound
setMethod("lb", "waldCI", function(object) {
  return(object@lower)
})

#' Extract the upper bound of a Wald confidence interval
#'
#' @param object A waldCI object
#' @return The upper confidence bound
setMethod("ub", "waldCI", function(object) {
  return(object@upper)
})

#' Extract the standard error of a Wald confidence interval
#'
#' @param object A waldCI object
#' @return The standard error
setMethod("sterr", "waldCI", function(object) {
  return(object@sterr)
})

#' Extract the confidence level of a Wald confidence interval
#'
#' @param object A waldCI object
#' @return The confidence level
setMethod("level", "waldCI", function(object) {
  return(object@level)
})

setGeneric("mean")

#' Extract the estimate of a Wald confidence interval
#'
#' @param x A waldCI object
#' @param ... Additional arguments
#' @return The point estimate
setMethod("mean", "waldCI", function(x, ...) {
  return(x@estimate)
})

#' Set the lower confidence bound
#'
#' @param object A waldCI object
#' @param value New lower confidence bound
#' @return The updated waldCI object
setGeneric("lb<-", function(object, value) {
  standardGeneric("lb<-")
})

#' Set the upper confidence bound
#'
#' @param object A waldCI object
#' @param value New upper confidence bound
#' @return The updated waldCI object
setGeneric("ub<-", function(object, value) {
  standardGeneric("ub<-")
})

#' Set the standard error
#'
#' @param object A waldCI object
#' @param value New standard error
#' @return The updated waldCI object
setGeneric("sterr<-", function(object, value) {
  standardGeneric("sterr<-")
})

#' Set the confidence level
#'
#' @param object A waldCI object
#' @param value New confidence level
#' @return The updated waldCI object
setGeneric("level<-", function(object, value) {
  standardGeneric("level<-")
})

#' Set the point estimate
#'
#' @param x A waldCI object
#' @param value New point estimate
#' @return The updated waldCI object
setGeneric("mean<-", function(x, value) {
  standardGeneric("mean<-")
})

#' Update the lower bound of a Wald confidence interval
#'
#' @param object A waldCI object
#' @param value New lower confidence bound
#' @return A validated waldCI object
setMethod("lb<-", "waldCI", function(object, value) {
  return(makeWaldCI(
    level = object@level,
    lb = value,
    ub = object@upper
  ))
})

#' Update the upper bound of a Wald confidence interval
#'
#' @param object A waldCI object
#' @param value New upper confidence bound
#' @return A validated waldCI object
setMethod("ub<-", "waldCI", function(object, value) {
  return(makeWaldCI(
    level = object@level,
    lb = object@lower,
    ub = value
  ))
})

#' Update the standard error of a Wald confidence interval
#'
#' @param object A waldCI object
#' @param value New standard error
#' @return A validated waldCI object
setMethod("sterr<-", "waldCI", function(object, value) {
  return(makeWaldCI(
    level = object@level,
    mean = object@estimate,
    sterr = value
  ))
})

#' Update the confidence level of a Wald confidence interval
#'
#' @param object A waldCI object
#' @param value New confidence level
#' @return A validated waldCI object
setMethod("level<-", "waldCI", function(object, value) {
  return(makeWaldCI(
    level = value,
    mean = object@estimate,
    sterr = object@sterr
  ))
})

#' Update the estimate of a Wald confidence interval
#'
#' @param x A waldCI object
#' @param value New point estimate
#' @return A validated waldCI object
setMethod("mean<-", "waldCI", function(x, value) {
  return(makeWaldCI(
    level = x@level,
    mean = value,
    sterr = x@sterr
  ))
})

#' Check whether a value is within a Wald confidence interval
#'
#' @param object A waldCI object
#' @param value A numeric value
#' @return A logical indicating whether the value is within the interval
setGeneric("contains", function(object, value) {
  standardGeneric("contains")
})

#' Check whether two Wald confidence intervals overlap
#'
#' @param x A waldCI object
#' @param y Another waldCI object
#' @return A logical indicating whether the intervals overlap
setGeneric("overlap", function(x, y) {
  standardGeneric("overlap")
})

#' Transform a Wald confidence interval
#'
#' @param object A waldCI object
#' @param fun A monotonic transformation function
#' @return A transformed waldCI object
setGeneric("transformCI", function(object, fun) {
  standardGeneric("transformCI")
})

#' Determine whether a value is inside a Wald confidence interval
#'
#' @param object A waldCI object
#' @param value A numeric value
#' @return TRUE if the value is within the interval, otherwise FALSE
setMethod("contains", "waldCI", function(object, value) {
  if (!is.numeric(value) || length(value) != 1 ||
      !is.finite(value)) {
    stop("Value must be a single finite number.")
  }

  return(value >= object@lower && value <= object@upper)
})

#' Determine whether two Wald confidence intervals overlap
#'
#' @param x A waldCI object
#' @param y Another waldCI object
#' @return TRUE if the intervals overlap, otherwise FALSE
setMethod(
  "overlap",
  signature(x = "waldCI", y = "waldCI"),
  function(x, y) {
    return(x@lower <= y@upper && y@lower <= x@upper)
  }
)

#' Convert a Wald confidence interval to a numeric vector
#'
#' @param x A waldCI object
#' @param ... Additional arguments
#' @return A numeric vector containing the lower and upper bounds
setMethod("as.numeric", "waldCI", function(x, ...) {
  return(c(x@lower, x@upper))
})

#' Transform a Wald confidence interval using a monotonic function
#'
#' @param object A waldCI object
#' @param fun A function monotonic over the confidence interval
#' @return A validated transformed waldCI object
setMethod("transformCI", "waldCI", function(object, fun) {
  if (!is.function(fun)) {
    stop("The transformation must be a function.")
  }

  warning(
    "Only monotonic functions make sense for transforming confidence intervals.",
    call. = FALSE
  )

  transformed <- c(
    fun(object@lower),
    fun(object@upper)
  )

  if (!is.numeric(transformed) || length(transformed) != 2 ||
      any(!is.finite(transformed))) {
    stop("The transformed bounds must be finite numeric values.")
  }

  bounds <- sort(transformed)

  return(makeWaldCI(
    level = object@level,
    lb = bounds[1],
    ub = bounds[2]
  ))
})
