setClass(
  "waldCI",
  slots = c(
    lb = "numeric",
    ub = "numeric",
    mean = "numeric",
    sterr = "numeric",
    level = "numeric"
  ),
  validity = function(object) {
    
    values <- c(
      object@lb,
      object@ub,
      object@mean,
      object@sterr,
      object@level
    )
    
    if (length(object@lb) != 1 ||
        length(object@ub) != 1 ||
        length(object@mean) != 1 ||
        length(object@sterr) != 1 ||
        length(object@level) != 1) {
      return("All slots must contain exactly one value")
    }
    
    if (any(!is.finite(values))) {
      return("All values must be finite")
    }
    
    if (object@level <= 0 || object@level >= 1) {
      return("Confidence level must be between 0 and 1")
    }
    
    if (object@sterr < 0) {
      return("Standard error cannot be negative")
    }
    
    if (object@lb > object@ub) {
      return("Lower bound cannot exceed upper bound")
    }
    
    z <- qnorm((1 + object@level) / 2)
    
    expected_lb <- object@mean - z * object@sterr
    expected_ub <- object@mean + z * object@sterr
    
    if (!isTRUE(all.equal(object@lb, expected_lb)) ||
        !isTRUE(all.equal(object@ub, expected_ub))) {
      return("Bounds are inconsistent with mean and standard error")
    }
    
    TRUE
  }
)

createWaldCI <- function(level, mean = NULL, sterr = NULL,
                         lb = NULL, ub = NULL) {
  
  if (!is.numeric(level) || length(level) != 1 ||
      !is.finite(level) || level <= 0 || level >= 1) {
    stop("level must be between 0 and 1")
  }
  
  z <- qnorm((1 + level) / 2)
  
  if (!is.null(mean) && !is.null(sterr) &&
      is.null(lb) && is.null(ub)) {
    
    lb <- mean - z * sterr
    ub <- mean + z * sterr
    
  } else if (!is.null(lb) && !is.null(ub) &&
             is.null(mean) && is.null(sterr)) {
    
    mean <- (lb + ub) / 2
    sterr <- (ub - lb) / (2 * z)
    
  } else {
    stop("Provide either mean and sterr, or lb and ub")
  }
  
  obj <- new(
    "waldCI",
    lb = lb,
    ub = ub,
    mean = mean,
    sterr = sterr,
    level = level
  )
  
  validObject(obj)
  
  obj
}

setMethod("show", "waldCI", function(object) {
  
  cat(
    object@level * 100,
    "% Wald Confidence Interval: [",
    round(object@lb, 4),
    ", ",
    round(object@ub, 4),
    "]\n",
    sep = ""
  )
  
})

# Lower bound
setGeneric("lb", function(object) standardGeneric("lb"))

setMethod("lb", "waldCI", function(object) {
  object@lb
})


# Upper bound
setGeneric("ub", function(object) standardGeneric("ub"))

setMethod("ub", "waldCI", function(object) {
  object@ub
})


# Mean
setMethod("mean", "waldCI", function(x, ...) {
  x@mean
})


# Standard error
setGeneric("sterr", function(object) standardGeneric("sterr"))

setMethod("sterr", "waldCI", function(object) {
  object@sterr
})


# Confidence level
setGeneric("level", function(object) standardGeneric("level"))

setMethod("level", "waldCI", function(object) {
  object@level
})

setGeneric(
  "lb<-",
  function(object, value) standardGeneric("lb<-")
)

setReplaceMethod("lb", "waldCI", function(object, value) {
  
  object@lb <- value
  
  object@mean <- (object@lb + object@ub) / 2
  
  z <- qnorm((1 + object@level) / 2)
  
  object@sterr <- (object@ub - object@lb) / (2 * z)
  
  validObject(object)
  
  object
})

setGeneric(
  "ub<-",
  function(object, value) standardGeneric("ub<-")
)

setReplaceMethod("ub", "waldCI", function(object, value) {
  
  object@ub <- value
  
  object@mean <- (object@lb + object@ub) / 2
  
  z <- qnorm((1 + object@level) / 2)
  
  object@sterr <- (object@ub - object@lb) / (2 * z)
  
  validObject(object)
  
  object
})

setGeneric("mean<-", function(x, value) standardGeneric("mean<-"))

setReplaceMethod("mean", "waldCI", function(x, value) {
  
  x@mean <- value
  
  z <- qnorm((1 + x@level) / 2)
  
  x@lb <- x@mean - z * x@sterr
  x@ub <- x@mean + z * x@sterr
  
  validObject(x)
  
  x
})

setGeneric(
  "sterr<-",
  function(object, value) standardGeneric("sterr<-")
)

setReplaceMethod("sterr", "waldCI", function(object, value) {
  
  object@sterr <- value
  
  z <- qnorm((1 + object@level) / 2)
  
  object@lb <- object@mean - z * object@sterr
  object@ub <- object@mean + z * object@sterr
  
  validObject(object)
  
  object
})

setGeneric(
  "level<-",
  function(object, value) standardGeneric("level<-")
)

setReplaceMethod("level", "waldCI", function(object, value) {
  
  if (!is.numeric(value) || length(value) != 1 ||
      !is.finite(value) || value <= 0 || value >= 1) {
    stop("Confidence level must be between 0 and 1")
  }
  
  object@level <- value
  
  z <- qnorm((1 + object@level) / 2)
  
  object@lb <- object@mean - z * object@sterr
  object@ub <- object@mean + z * object@sterr
  
  validObject(object)
  
  object
})

setGeneric(
  "contains",
  function(object, value) standardGeneric("contains")
)

setMethod("contains", "waldCI", function(object, value) {
  
  value >= object@lb & value <= object@ub
  
})

setGeneric(
  "overlap",
  function(x, y) standardGeneric("overlap")
)

setMethod(
  "overlap",
  signature(x = "waldCI", y = "waldCI"),
  function(x, y) {
    
    x@lb <= y@ub && y@lb <= x@ub
    
  }
)

setMethod("as.numeric", "waldCI", function(x, ...) {
  
  c(x@lb, x@ub)
  
})

setGeneric(
  "transformCI",
  function(object, fun) standardGeneric("transformCI")
)

setMethod("transformCI", "waldCI", function(object, fun) {
  
  warning("Only monotonic functions make sense for CI transformations.")
  
  new_bounds <- fun(c(object@lb, object@ub))
  
  if (!is.numeric(new_bounds) ||
      length(new_bounds) != 2 ||
      any(!is.finite(new_bounds))) {
    stop("Transformation must return two finite numeric values")
  }
  
  createWaldCI(
    level = object@level,
    lb = min(new_bounds),
    ub = max(new_bounds)
  )
  
})