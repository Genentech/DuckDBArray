#' DuckDBArray objects
#'
#' @description
#' The DuckDBArray class is a \link[DelayedArray]{DelayedArray} subclass
#' for representing and operating on a DuckDB table.
#'
#' All the operations available for \link[DelayedArray]{DelayedArray}
#' objects work on DuckDBArray objects.
#'
#' @section Constructor:
#' \describe{
#'   \item{\code{DuckDBArray(conn, datacol, keycols, dimtbls = NULL, type = NULL)}:}{
#'     Creates a DuckDBArray object.
#'     \describe{
#'       \item{\code{conn}}{
#'         Either a character vector containing the paths to parquet, csv, or
#'         gzipped csv data files; a string that defines a duckdb \code{read_*}
#'         data source; a DuckDBDataFrame object; or a tbl_duckdb_connection
#'         object.
#'       }
#'       \item{\code{datacol}}{
#'         Either a string specifying the column from \code{conn} or a named
#'         \code{expression} that will be evaluated in the context of
#'         \code{conn} that defines the values in the array.
#'       }
#'       \item{\code{keycols}}{
#'         Either a character vector of column names from \code{conn} that will
#'         specify the dimension names, or a named list of character vectors
#'         where the names of the list specify the dimension names and the
#'         character vectors set the distinct values for the dimension names.
#'       }
#'       \item{\code{dimtbls}}{
#'         Either NULL, a named \code{DataFrameList} object, or an environment
#'         containing a named \code{DataFrameList} \code{"dimtbls"} element that
#'         specifies the dimension tables associated with the \code{keycols}.
#'         The name of the list elements match the names of the \code{keycols}
#'         list. Additionally, the \code{DataFrame} objects have row names that
#'         match the distinct values of the corresponding \code{keycols} list
#'         element and columns that define partitions in the data table for
#'         efficient querying.
#'       }
#'       \item{\code{type}}{
#'         String specifying the type of the data values; one of
#'         \code{"logical"}, \code{"integer"}, \code{"integer64"},
#'         \code{"double"}, or \code{"character"}. If \code{NULL}, it is
#'         determined by inspecting the data.
#'       }
#'     }
#'   }
#' }
#'
#' @section Keycol uniqueness:
#' \code{keycols} must uniquely identify each row of \code{conn}: for a
#' two-dimensional array, each \code{(i, j)} combination of key column values
#' is expected to appear at most once. This invariant is not currently
#' enforced at construction time. If it is violated, behavior is unspecified
#' and differs by representation: coercion to \code{dgCMatrix} (and hence
#' \code{CsparseMatrix}, via \code{\link[Matrix]{sparseMatrix}}) silently SUMS
#' the duplicate values, while every other materialization path
#' (\code{as.matrix()}, \code{as(x, "COO_SparseArray")},
#' \code{as(x, "SparseArray")}) silently keeps the LAST one.
#'
#' @section Accessors:
#' In the code snippets below, \code{x} is a DuckDBArray object:
#' \describe{
#'   \item{\code{dim(x)}:}{
#'     An integer vector of the array dimensions.
#'   }
#'   \item{\code{dimnames(x)}, \code{dimnames(x) <- value}:}{
#'     Get or set the array dimension names.
#'   }
#'   \item{\code{dimtbls(x, drop = TRUE)}, \code{dimtbls(x) <- value}:}{
#'     Get or set the list of dimension tables used to define partitions for
#'     efficient queries. If \code{drop = TRUE}, then it returns a named
#'     \code{DataFrameList} object, else it returns an environment containing
#'     a \code{dimtbls} named \code{DataFrameList} element.
#'   }
#'   \item{\code{type(x)}, \code{type(x) <- value}:}{
#'     Get or set the data type of the array elements; one of \code{"logical"},
#'     \code{"integer"}, \code{"integer64"}, \code{"double"}, or
#'     \code{"character"}.
#'   }
#' }
#'
#' @section Subsetting:
#' In the code snippets below, \code{x} is a DuckDBArray object:
#' \describe{
#'   \item{\code{x[i, j, ..., drop = TRUE]}:}{
#'     Returns a new DuckDBArray object. Empty dimensions are dropped if
#'     \code{drop = TRUE}.
#'   }
#' }
#'
#' @section Transposition:
#' In the code snippets below, \code{x} is a DuckDBArray object:
#' \describe{
#'   \item{\code{aperm(a, perm)}:}{
#'     Returns a new DuckDBArray object with the dimensions permuted
#'     according to the \code{perm} vector.
#'   }
#'   \item{\code{t(x)}:}{
#'     For two-dimensional arrays, returns a new DuckDBArray object with the
#'     dimensions transposed.
#'   }
#' }
#'
#' @author Patrick Aboyoun
#'
#' @return The \code{DuckDBArray()} constructor returns a DuckDBArray object.
#' The accessors return the component of \code{x} named by the accessor (e.g.
#' \code{dim(x)} returns an integer vector of the array dimensions).
#'
#' @examples
#' # Create a data.frame from the Titanic data
#' df <- do.call(expand.grid, c(dimnames(Titanic), stringsAsFactors = FALSE))
#' df$fate <- Titanic[as.matrix(df)]
#'
#' # Write data to a parquet file
#' tf <- tempfile(fileext = ".parquet")
#' on.exit(unlink(tf))
#' arrow::write_parquet(df, tf)
#'
#' pqarray <- DuckDBArray(tf, datacol = "fate", keycols = c("Class", "Sex", "Age", "Survived"))
#'
#' @aliases DuckDBArray-class
#'
#' @aliases dbconn,DuckDBArray-method
#' @aliases tblconn,DuckDBArray-method
#' @aliases dimtbls,DuckDBArray-method
#' @aliases dimtbls<-,DuckDBArray-method
#' @aliases type,DuckDBArray-method
#' @aliases type<-,DuckDBArray-method
#' @aliases dimnames<-,DuckDBArray,ANY-method
#'
#' @aliases DuckDBArray
#'
#' @aliases [,DuckDBArray,ANY,ANY,ANY-method
#' @aliases coerce,DuckDBArray,COO_SparseArray-method
#' @aliases coerce,DuckDBArray,COO_SparseMatrix-method
#' @aliases coerce,DuckDBArray,dgCMatrix-method
#'
#' @aliases aperm,DuckDBArray-method
#' @aliases t,DuckDBArray-method
#'
#' @seealso
#' \itemize{
#'   \item \code{\link{DuckDBArray-utils}} for the utilities
#'   \item \code{\link{DuckDBMatrix-class}} for the matrix class
#'   \item \code{\link{DuckDBArraySeed-class}} for the internal seed class
#'   \item \code{\link{DuckDBArraySeed-utils}} for the internal seed class
#'         utilities
#'   \item \code{\link[DelayedArray]{DelayedArray}} for the base class
#' }
#'
#' @include DuckDBArraySeed-class.R
#' @include DuckDBArraySeed-utils.R
#'
#' @keywords classes methods
#'
#' @name DuckDBArray-class
NULL

#' @export
#' @importClassesFrom DelayedArray DelayedArray
setClass("DuckDBArray", contains = "DelayedArray", slots = c(seed = "DuckDBArraySeed"))

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Accessors
###

#' @export
setMethod("dbconn", "DuckDBArray", function(x) callGeneric(x@seed))

#' @export
#' @importFrom DuckDBDataFrame tblconn
setMethod("tblconn", "DuckDBArray", function(x, select = TRUE, filter = TRUE) {
    callGeneric(x@seed, select = select, filter = filter)
})

#' @export
#' @importFrom DuckDBDataFrame dimtbls
setMethod("dimtbls", "DuckDBArray", function(x, drop = TRUE) {
    callGeneric(x@seed, drop = drop)
})

#' @export
#' @importFrom DuckDBDataFrame dimtbls<-
setReplaceMethod("dimtbls", "DuckDBArray", function(x, value) {
    replaceSlots(x, seed = callGeneric(x@seed, value), check = FALSE)
})

#' @export
setMethod("type", "DuckDBArray", function(x) callGeneric(x@seed))

#' @export
setReplaceMethod("type", "DuckDBArray", function(x, value) {
    replaceSlots(x, seed = callGeneric(x@seed, value = value), check = FALSE)
})

#' @export
setReplaceMethod("dimnames", "DuckDBArray", function(x, value) {
    replaceSlots(x, seed = callGeneric(x@seed, value = value), check = FALSE)
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Constructor
###

#' @export
#' @importFrom S4Vectors new2
DuckDBArray <- function(conn, datacol, keycols, dimtbls = NULL, type = NULL) {
    if (!is(conn, "DuckDBArraySeed")) {
        conn <- DuckDBArraySeed(conn, datacol = datacol, keycols = keycols,
                                dimtbls = dimtbls, type = type)
    }
    new2("DuckDBArray", seed = conn, check = FALSE)
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Subsetting
###

#' @export
setMethod("[", "DuckDBArray", function(x, i, j, ..., drop = TRUE) {
    Nindex <- .extract_Nindex_from_syscall(sys.call(), parent.frame())
    replaceSlots(x, seed = .subset_DuckDBArraySeed(x@seed, Nindex = Nindex, drop = drop), check = FALSE)
})

# Fast concrete-target coercions. Defined on DuckDBArray so they apply both to a
# DuckDBMatrix and to a 2-D DuckDBArray (via inheritance). Each fetches the
# whole COO in ONE query (.collectCOO) and builds the target directly, skipping
# the COO -> SVT_SparseArray round-trip the default DelayedArray coercions pay
# for (measured ~1.3-1.7x for the dgCMatrix target). They fall back to the
# default path when the seed is dropped, not zero-filled, the wrong rank, or
# (for dgCMatrix) non-numeric -- so correctness is never traded for speed.

#' @export
#' @importClassesFrom SparseArray COO_SparseArray SparseArray
#' @importFrom SparseArray COO_SparseArray
#' @importFrom Matrix sparseMatrix
setAs("DuckDBArray", "COO_SparseArray", function(from) {
    seed <- from@seed
    if (isTRUE(seed@drop) || !.seedZeroFilled(seed)) {
        return(as(as(from, "SparseArray"), "COO_SparseArray"))
    }
    coo <- .collectCOO(seed)
    COO_SparseArray(dim = coo$dim, nzcoo = coo$nzcoo, nzdata = coo$nzdata,
                    dimnames = coo$dimnames, check = FALSE)
})

#' @export
#' @importClassesFrom SparseArray COO_SparseArray COO_SparseMatrix SparseArray
setAs("DuckDBArray", "COO_SparseMatrix", function(from) {
    seed <- from@seed
    if (length(dim(from)) != 2L || isTRUE(seed@drop) || !.seedZeroFilled(seed)) {
        return(as(as(from, "SparseArray"), "COO_SparseArray"))
    }
    coo <- .collectCOO(seed)
    COO_SparseArray(dim = coo$dim, nzcoo = coo$nzcoo, nzdata = coo$nzdata,
                    dimnames = coo$dimnames, check = FALSE)
})

#' @export
#' @importClassesFrom Matrix dgCMatrix
#' @importClassesFrom SparseArray SparseMatrix
#' @importFrom Matrix sparseMatrix
setAs("DuckDBArray", "dgCMatrix", function(from) {
    seed <- from@seed
    if (length(dim(from)) != 2L || isTRUE(seed@drop) ||
        !.seedZeroFilled(seed) || !is.numeric(seed@fill)) {
        # Wrong rank / dropped / non-zero-fill / non-numeric: defer to the
        # default (via SVT), which handles type inference + the dense fallback.
        return(as(as(from, "SparseMatrix"), "dgCMatrix"))
    }
    # Covers as(x, "CsparseMatrix") too: the Array -> CsparseMatrix default
    # delegates to as(x, "dgCMatrix").
    #
    # If the seed's keycols invariant is violated (a duplicate (i, j) key
    # pair; see "Keycol uniqueness" in ?DuckDBArraySeed), sparseMatrix()
    # SUMS the duplicate x values at that position, unlike every other
    # materialization path (as.matrix(), as(x, "COO_SparseArray"),
    # as(x, "SparseArray")), which keep the LAST one. This divergence is
    # intentionally not corrected here: use.last.ij = TRUE makes
    # sparseMatrix() match the other paths but was measured 7-10x slower on
    # the normal, invariant-holding case, and an eager duplicate check was
    # measured to cost 159% of the construction it would protect -- both an
    # unacceptable cost to guard against a case that is supposed to be
    # structurally impossible.
    coo <- .collectCOO(seed)
    sparseMatrix(i = coo$nzcoo[, 1L], j = coo$nzcoo[, 2L], x = coo$nzdata,
                 dims = coo$dim, dimnames = coo$dimnames, repr = "C")
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Transposition
###

#' @export
setMethod("aperm", "DuckDBArray", function(a, perm, ...) {
    replaceSlots(a, seed = aperm(a@seed, perm = perm, ...), check = FALSE)
})

#' @export
setMethod("t", "DuckDBArray", function(x) {
    replaceSlots(x, seed = t(x@seed), check = FALSE)
})
