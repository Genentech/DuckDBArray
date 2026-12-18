#' DuckDBArraySeed row / column summarization methods
#'
#' @description
#' Row / column summarization methods for \linkS4class{DuckDBArraySeed} objects.
#'
#' @section Row / Column Summarization Methods:
#' In the code snippets below, \code{x} is a DuckDBArraySeed object:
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
#' @return
#' Method return types are documented in the sections above.
#'
#' @author Patrick Aboyoun
#'
#' @aliases rowCounts,DuckDBArraySeed-method
#' @aliases colCounts,DuckDBArraySeed-method
#' @aliases rowMaxs,DuckDBArraySeed-method
#' @aliases colMaxs,DuckDBArraySeed-method
#' @aliases rowMeans,DuckDBArraySeed-method
#' @aliases colMeans,DuckDBArraySeed-method
#' @aliases rowMins,DuckDBArraySeed-method
#' @aliases colMins,DuckDBArraySeed-method
#' @aliases rowSums,DuckDBArraySeed-method
#' @aliases colSums,DuckDBArraySeed-method
#' @aliases rowSds,DuckDBArraySeed-method
#' @aliases colSds,DuckDBArraySeed-method
#' @aliases rowVars,DuckDBArraySeed-method
#' @aliases colVars,DuckDBArraySeed-method
#'
#' @seealso
#' \itemize{
#'   \item \code{\link{DuckDBArraySeed-class}} for the internal seed class
#'   \item \code{\link{DuckDBArray-class}} for the main class
#'   \item \code{\link{DuckDBArray-matrixStats}} for the main class matrixStats methods
#'   \item \code{\link[S4Arrays]{Array}} for the base class
#' }
#'
#' @include DuckDBArraySeed-class.R
#' @include DuckDBTable-matrixStats.R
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
#' seed <- DuckDBArraySeed(tf, datacol = "fate",
#'                         keycols = c("Class", "Sex", "Age", "Survived"))
#' colMeans(seed)
#' rowSums(seed, dims = 2L)
#'
#' @name DuckDBArraySeed-matrixStats
NULL

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### matrixStats methods
###

# 'fill' is the value of the elements that are not stored, which is a property
# of the array. A 'fill' given in the call has to agree with it, since a
# different value would describe a different array.
.checkSeedFill <- function(x, fill) {
    same <- is.atomic(fill) && length(fill) == 1L &&
        (isTRUE(fill == x@fill) || (is.na(fill) && is.na(x@fill)))
    if (!same) {
        stop("'fill' is a property of the array (", format(x@fill),
             ") and cannot be set to ", format(fill), " in the call",
             call. = FALSE)
    }
    invisible(fill)
}

# The variance of a margin whose elements are all the fill value: 0 when the
# margin has several elements and undefined when it has one. A margin with no
# stored value has no row in the result, so this is the value it is padded with.
.varFill <- function(x, k) {
    if (k > 1) .coltypeFillVector(coltypes(x@table)) else NA_real_
}

#' @export
#' @importFrom MatrixGenerics rowCounts
setMethod("rowCounts", "DuckDBArraySeed",
function(x, value = TRUE, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    if (x@fill == value) {
        out_fill <- prod(tail(dim(x), - dims))
    } else {
        out_fill <- .coltypeFillVector(coltypes(x@table))
    }
    replaceSlots(x, table = callGeneric(x@table, value = value, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colCounts
setMethod("colCounts", "DuckDBArraySeed",
function(x, value = TRUE, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    if (x@fill == value) {
        out_fill <- prod(head(dim(x), dims))
    } else {
        out_fill <- .coltypeFillVector(coltypes(x@table))
    }
    replaceSlots(x, table = callGeneric(x@table, value = value, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics rowMaxs
setMethod("rowMaxs", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colMaxs
setMethod("colMaxs", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics rowMeans
setMethod("rowMeans", "DuckDBArraySeed", function(x, na.rm = FALSE, dims = 1, fill = x@fill, ...) {
    .checkSeedFill(x, fill)
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colMeans
setMethod("colMeans", "DuckDBArraySeed", function(x, na.rm = FALSE, dims = 1, fill = x@fill, ...) {
    .checkSeedFill(x, fill)
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics rowMins
setMethod("rowMins", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colMins
setMethod("colMins", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics rowSums
setMethod("rowSums", "DuckDBArraySeed", function(x, na.rm = FALSE, dims = 1, fill = x@fill, ...) {
    .checkSeedFill(x, fill)
    .checkMarginFill(x@fill)
    out_fill <- x@fill
    if (out_fill != 0) {
        out_fill <- out_fill * prod(tail(dim(x), - dims))
    }
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colSums
setMethod("colSums", "DuckDBArraySeed", function(x, na.rm = FALSE, dims = 1, fill = x@fill, ...) {
    .checkSeedFill(x, fill)
    .checkMarginFill(x@fill)
    out_fill <- x@fill
    if (out_fill != 0) {
        out_fill <- out_fill * prod(head(dim(x), dims))
    }
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics rowSds
setMethod("rowSds", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    out_fill <- .varFill(x, prod(tail(dim(x), - dims)))
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colSds
setMethod("colSds", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    out_fill <- .varFill(x, prod(head(dim(x), dims)))
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics rowVars
setMethod("rowVars", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    out_fill <- .varFill(x, prod(tail(dim(x), - dims)))
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})

#' @export
#' @importFrom MatrixGenerics colVars
setMethod("colVars", "DuckDBArraySeed",
function(x, na.rm = FALSE, dims = 1, fill = x@fill, ..., useNames = TRUE) {
    .checkSeedFill(x, fill)
    out_fill <- .varFill(x, prod(head(dim(x), dims)))
    replaceSlots(x, table = callGeneric(x@table, na.rm = na.rm, dims = dims, fill = x@fill, ...),
                 fill = out_fill, check = FALSE)
})
