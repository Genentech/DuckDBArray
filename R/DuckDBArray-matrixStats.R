#' DuckDBArray row / column summarization methods
#'
#' @description
#' Row / column summarization methods for \linkS4class{DuckDBArray} objects.
#'
#' @section Row / Column Summarization Methods:
#' In the code snippets below, \code{x} is a DuckDBArray object:
#' \describe{
#'   \item{\code{rowCounts(x, value = TRUE)}:}{
#'     Calculates the row counts of \code{x} that are equal to \code{value}.
#'     \describe{
#'       \item{\code{value}}{The value to count.}
#'     }
#'   }
#'   \item{\code{colCounts(x, value = TRUE)}:}{
#'     Calculates the column counts of \code{x} that are equal to \code{value}.
#'     \describe{
#'       \item{\code{value}}{The value to count.}
#'     }
#'   }
#'   \item{\code{rowMaxs(x)}:}{
#'     Calculates the row maxima of \code{x}.
#'   }
#'   \item{\code{colMaxs(x)}:}{
#'     Calculates the column maxima of \code{x}.
#'   }
#'   \item{\code{rowMeans(x, dims = 1)}:}{
#'     Calculates the row means of \code{x}.
#'     \describe{
#'       \item{\code{dims}}{An integer specifying which dimensions to average over,
#'         namely \code{dims + 1}, \ldots.}
#'     }
#'   }
#'   \item{\code{colMeans(x, dims = 1)}:}{
#'     Calculates the column means of \code{x}.
#'     \describe{
#'       \item{\code{dims}}{An integer specifying which dimensions to average over,
#'         namely \code{1:dims}.}
#'     }
#'   }
#'   \item{\code{rowMins(x)}:}{
#'     Calculates the row minima of \code{x}.
#'   }
#'   \item{\code{colMins(x)}:}{
#'     Calculates the column minima of \code{x}.
#'   }
#'   \item{\code{rowSums(x, dims = 1)}:}{
#'     Calculates the row sums of \code{x}.
#'     \describe{
#'       \item{\code{dims}}{An integer specifying which dimensions to sum over,
#'         namely \code{dims + 1}, \ldots.}
#'     }
#'   }
#'   \item{\code{colSums(x, dims = 1)}:}{
#'     Calculates the column sums of \code{x}.
#'     \describe{
#'       \item{\code{dims}}{An integer specifying which dimensions to sum over,
#'         namely \code{1:dims}.}
#'     }
#'   }
#'   \item{\code{rowSds(x)}:}{
#'     Calculates the row standard deviations of \code{x}.
#'   }
#'   \item{\code{colSds(x)}:}{
#'     Calculates the column standard deviations of \code{x}.
#'   }
#'   \item{\code{rowVars(x)}:}{
#'     Calculates the row variances of \code{x}.
#'   }
#'   \item{\code{colVars(x)}:}{
#'     Calculates the column variances of \code{x}.
#'   }
#' }
#'
#' @section Summary Methods:
#' \code{sum(x)}, \code{min(x)}, \code{max(x)}, \code{range(x)}, \code{any(x)}
#' and \code{all(x)} of a DuckDBArray are computed in DuckDB, from the row or
#' column summaries above, so the array is not read into memory and the values
#' that the array does not store (its \code{fill}) are counted as they are by
#' base R. Further arguments are combined with the result, as in base R
#' (\code{max(x, 100)}), and \code{na.rm} is as in base R. \code{any} and
#' \code{all} are for an array of logicals. \code{prod(x)} is not available for a
#' DuckDBArray and is an error, since a product of many values is not computed
#' without loss in the same way: use \code{prod(as.matrix(x))} for an array that
#' fits in memory.
#'
#' @return
#' Method return types are documented in the sections above.
#'
#' @author Patrick Aboyoun
#'
#' @aliases rowCounts,DuckDBArray-method
#' @aliases colCounts,DuckDBArray-method
#' @aliases rowMaxs,DuckDBArray-method
#' @aliases colMaxs,DuckDBArray-method
#' @aliases rowMeans,DuckDBArray-method
#' @aliases colMeans,DuckDBArray-method
#' @aliases rowMins,DuckDBArray-method
#' @aliases colMins,DuckDBArray-method
#' @aliases rowSums,DuckDBArray-method
#' @aliases colSums,DuckDBArray-method
#' @aliases rowSds,DuckDBArray-method
#' @aliases colSds,DuckDBArray-method
#' @aliases rowVars,DuckDBArray-method
#' @aliases colVars,DuckDBArray-method
#' @aliases Summary,DuckDBArray-method
#'
#' @seealso
#' \itemize{
#'   \item \code{\link{DuckDBArray-class}} for the main class
#'   \item \code{\link{DuckDBMatrix-class}} for the matrix class
#'   \item \code{\link{DuckDBArraySeed-class}} for the internal seed class
#'   \item \code{\link{DuckDBArraySeed-matrixStats}} for the internal seed class
#'         matrixStats methods
#'   \item \code{\link[DelayedArray]{DelayedArray}} for the base class
#' }
#'
#' @include DuckDBArray-class.R
#' @include DuckDBArraySeed-matrixStats.R
#'
#' @keywords utilities methods
#'
#' @examples
#' df <- do.call(expand.grid, c(dimnames(Titanic), stringsAsFactors = FALSE))
#' df$fate <- as.integer(Titanic[as.matrix(df)])
#' df <- df[df$fate != 0L, ]
#' tf <- tempfile(fileext = ".parquet")
#' on.exit(unlink(tf))
#' arrow::write_parquet(df, tf)
#' pqarray <- DuckDBArray(tf, datacol = "fate",
#'                        keycols = c("Class", "Sex", "Age", "Survived"))
#' colMeans(pqarray)
#' rowSums(pqarray, dims = 2L)
#'
#' @name DuckDBArray-matrixStats
NULL

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### matrixStats methods
###

#' @export
#' @importFrom MatrixGenerics rowCounts
setMethod("rowCounts", "DuckDBArray",
function(x, value = TRUE, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, value = value, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colCounts
setMethod("colCounts", "DuckDBArray",
function(x, value = TRUE, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, value = value, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics rowMaxs
setMethod("rowMaxs", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colMaxs
setMethod("colMaxs", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics rowMeans
setMethod("rowMeans", "DuckDBArray", function(x, na.rm = FALSE, dims = 1, ...) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colMeans
setMethod("colMeans", "DuckDBArray", function(x, na.rm = FALSE, dims = 1, ...) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics rowMins
setMethod("rowMins", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colMins
setMethod("colMins", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics rowSums
setMethod("rowSums", "DuckDBArray", function(x, na.rm = FALSE, dims = 1, ...) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colSums
setMethod("colSums", "DuckDBArray", function(x, na.rm = FALSE, dims = 1, ...) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics rowSds
setMethod("rowSds", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colSds
setMethod("colSds", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics rowVars
setMethod("rowVars", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

#' @export
#' @importFrom MatrixGenerics colVars
setMethod("colVars", "DuckDBArray",
function(x, na.rm = FALSE, dims = 1, ..., useNames = TRUE) {
    as.array(replaceSlots(x, seed = callGeneric(x@seed, na.rm = na.rm, dims = dims, ...),
                          check = FALSE), drop = TRUE)
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Summary group: sum, min, max, range, any, all
###

.summaryDims <- function(x) length(dim(x)) - 1L

.sumLike <- function(res, x) {
    if (type(x) %in% c("integer", "logical") && !is.na(res) && is.finite(res) &&
        abs(res) <= .Machine$integer.max) {
        as.integer(res)
    } else {
        res
    }
}

.summarizeArray <- function(generic, x, na.rm) {
    d <- .summaryDims(x)
    n <- prod(as.numeric(dim(x)))
    switch(generic,
           sum = .sumLike(sum(colSums(x, na.rm = na.rm, dims = d)), x),
           max = max(colMaxs(x, na.rm = na.rm, dims = d)),
           min = min(colMins(x, na.rm = na.rm, dims = d)),
           range = c(min(colMins(x, na.rm = na.rm, dims = d)),
                     max(colMaxs(x, na.rm = na.rm, dims = d))),
           any = , all = {
               if (type(x) != "logical") {
                   stop("'", generic, "' of a DuckDBArray needs an array of logicals, and this one is ",
                        type(x), call. = FALSE)
               }
               n_true <- sum(colCounts(x, value = TRUE, na.rm = TRUE, dims = d))
               n_false <- sum(colCounts(x, value = FALSE, na.rm = TRUE, dims = d))
               n_na <- n - n_true - n_false
               if (generic == "any") {
                   if (n_true > 0) TRUE else if (n_na > 0 && !na.rm) NA else FALSE
               } else {
                   if (n_false > 0) FALSE else if (n_na > 0 && !na.rm) NA else TRUE
               }
           },
           stop(generic, "() of a DuckDBArray is not available; use ", generic,
                "(as.matrix(x)) for an array that fits in memory", call. = FALSE))
}

#' @export
#' @importFrom MatrixGenerics colCounts colMaxs colMins colSums
#' @importFrom S4Arrays type
setMethod("Summary", "DuckDBArray", function(x, ..., na.rm = FALSE) {
    if (!isTRUE(na.rm) && !isFALSE(na.rm)) {
        stop("'na.rm' must be TRUE or FALSE")
    }
    dots <- list(...)
    if (any(vapply(dots, is, NA, "DelayedArray"))) {
        stop(.Generic, "() of a DuckDBArray and another array is not available; ",
             "compute one in DuckDB and combine the results", call. = FALSE)
    }
    if (length(dim(x)) < 2L || prod(as.numeric(dim(x))) == 0L) {
        return(do.call(.Generic, c(list(as.vector(x)), dots, na.rm = na.rm)))
    }
    res <- .summarizeArray(.Generic, x, na.rm)
    if (length(dots)) {
        res <- do.call(.Generic, c(list(res), dots, na.rm = na.rm))
    }
    res
})
