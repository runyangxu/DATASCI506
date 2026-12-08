library(methods)

setClass("waldCI", slots = c(lb = "numeric", ub = "numeric",
                              level = "numeric"))

setValidity("waldCI", function(object) {
  x <- c(object@lb, object@ub, object@level)
  if (length(object@lb) != 1 || length(object@ub) != 1 ||
      length(object@level) != 1 || any(!is.finite(x)))
    return("All values must be finite scalars.")
  if (object@lb > object@ub) return("Invalid bounds.")
  if (object@level <= 0 || object@level >= 1)
    return("Invalid confidence level.")
  TRUE
})

#' Create a Wald confidence interval.
#' @param level Confidence level.
#' @param mean Estimated mean.
#' @param sterr Standard error.
#' @param lb Lower bound.
#' @param ub Upper bound.
#' @return A waldCI object.
makeCI <- function(level, mean = NULL, sterr = NULL,
                   lb = NULL, ub = NULL) {
  if (length(level) != 1 || !is.finite(level) ||
      level <= 0 || level >= 1) stop("Invalid level.")
  if (!is.null(mean) && !is.null(sterr) &&
      is.null(lb) && is.null(ub)) {
    if (length(mean) != 1 || length(sterr) != 1 ||
        !is.finite(mean) || !is.finite(sterr) || sterr < 0)
      stop("Invalid mean or standard error.")
    z <- qnorm((1 + level) / 2)
    lb <- mean - z * sterr
    ub <- mean + z * sterr
  } else if (is.null(lb) || is.null(ub) ||
             !is.null(mean) || !is.null(sterr)) {
    stop("Supply either mean and sterr or lb and ub.")
  }
  new("waldCI", lb = lb, ub = ub, level = level)
}

setMethod("show", "waldCI", function(object) {
  cat(100 * object@level, "% CI: (", object@lb, ", ",
      object@ub, ")\n", sep = "")
})

setGeneric("lb", function(x) standardGeneric("lb"))

setGeneric("ub", function(x) standardGeneric("ub"))

setGeneric("sterr", function(x) standardGeneric("sterr"))

setGeneric("level", function(x) standardGeneric("level"))

setMethod("lb", "waldCI", function(x) x@lb)
setMethod("ub", "waldCI", function(x) x@ub)
setMethod("level", "waldCI", function(x) x@level)
setMethod("mean", "waldCI", function(x, ...) (lb(x) + ub(x)) / 2)
setMethod("sterr", "waldCI", function(x) {
  (ub(x) - lb(x)) / (2 * qnorm((1 + level(x)) / 2))
})

setGeneric("lb<-", function(x, value) standardGeneric("lb<-"))

setGeneric("ub<-", function(x, value) standardGeneric("ub<-"))

setGeneric("mean<-", function(x, value) standardGeneric("mean<-"))

setGeneric("sterr<-", function(x, value) standardGeneric("sterr<-"))

setGeneric("level<-", function(x, value) standardGeneric("level<-"))

setReplaceMethod("lb", "waldCI", function(x, value) {
  makeCI(level(x), lb = value, ub = ub(x))
})
setReplaceMethod("ub", "waldCI", function(x, value) {
  makeCI(level(x), lb = lb(x), ub = value)
})
setReplaceMethod("mean", "waldCI", function(x, value) {
  makeCI(level(x), mean = value, sterr = sterr(x))
})
setReplaceMethod("sterr", "waldCI", function(x, value) {
  makeCI(level(x), mean = mean(x), sterr = value)
})
setReplaceMethod("level", "waldCI", function(x, value) {
  makeCI(value, mean = mean(x), sterr = sterr(x))
})

setGeneric("contains", function(x, value) standardGeneric("contains"))

setMethod("contains", "waldCI", function(x, value) {
  value >= lb(x) & value <= ub(x)
})

setGeneric("overlap", function(x, y) standardGeneric("overlap"))

setMethod("overlap", c("waldCI", "waldCI"), function(x, y) {
  max(lb(x), lb(y)) <= min(ub(x), ub(y))
})

setGeneric("as.numeric")

setMethod("as.numeric", "waldCI", function(x, ...) c(lb(x), ub(x)))

setGeneric("transformCI", function(x, fun) standardGeneric("transformCI"))

setMethod("transformCI", c("waldCI", "function"), function(x, fun) {
  warning("Only monotonic functions should be used.")
  bounds <- sort(vapply(c(lb(x), ub(x)), fun, numeric(1)),
                 na.last = TRUE)
  makeCI(level(x), lb = bounds[1], ub = bounds[2])
})
