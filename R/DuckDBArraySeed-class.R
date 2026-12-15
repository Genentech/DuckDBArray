#' DuckDBArraySeed objects
#'
#' @description
#' DuckDBArraySeed is a low-level helper class for representing a
#' pointer to a DuckDB table.
#'
#' Note that a DuckDBArraySeed object is not intended to be used directly.
#' Most end users will typically create and manipulate a higher-level
#' \link{DuckDBArray} object instead. See \code{?\link{DuckDBArray}} for
#' more information.
#'
#' @section Constructor:
#' \describe{
#'   \item{\code{DuckDBArraySeed(conn, datacol, keycols, dimtbls = NULL, type = NULL)}:}{
#'     Creates a DuckDBArraySeed object.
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
#' and differs by representation: coercion of the owning
#' \link{DuckDBArray}/\link{DuckDBMatrix} to \code{dgCMatrix} (and hence
#' \code{CsparseMatrix}, via \code{\link[Matrix]{sparseMatrix}}) silently SUMS
#' the duplicate values, while every other materialization path
#' (\code{as.matrix()}, \code{as(x, "COO_SparseArray")},
#' \code{as(x, "SparseArray")}) silently keeps the LAST one. The sums over a
#' margin (\code{rowSums()} and \code{colSums()}) add the duplicate values, as
#' the coercion to \code{dgCMatrix} does. Arrays that are written by
#' \code{writeCoordArray()} from an array in memory never have duplicates.
#'
#' @section Accessors:
#' In the code snippets below, \code{x} is a DuckDBArraySeed object:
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
#' In the code snippets below, \code{x} is a DuckDBArraySeed object:
#' \describe{
#'   \item{\code{x[i, j, ..., drop = TRUE]}:}{
#'     Returns a new DuckDBArraySeed object. Empty dimensions are dropped if
#'     \code{drop = TRUE}.
#'   }
#' }
#'
#' @section Transposition:
#' In the code snippets below, \code{x} is a DuckDBArraySeed object:
#' \describe{
#'   \item{\code{aperm(a, perm)}:}{
#'     Returns a new DuckDBArraySeed object with the dimensions permuted
#'     according to the \code{perm} vector.
#'   }
#'   \item{\code{t(x)}:}{
#'     For two-dimensional arrays, returns a new DuckDBArraySeed object with the
#'     dimensions transposed.
#'   }
#' }
#'
#' @author Patrick Aboyoun
#'
#' @return The \code{DuckDBArraySeed()} constructor returns a DuckDBArraySeed
#' object; the accessors return the component of \code{x} named by the accessor.
#'
#' @examples
#' # Create a data.frame from the Titanic data
#' df <- do.call(expand.grid, c(dimnames(Titanic), stringsAsFactors = FALSE))
#' df$fate <- as.integer(Titanic[as.matrix(df)])
#'
#' # Write data to a parquet file
#' tf <- tempfile(fileext = ".parquet")
#' on.exit(unlink(tf))
#' arrow::write_parquet(df, tf)
#'
#' pqaseed <- DuckDBArraySeed(tf, datacol = "fate", keycols = c("Class", "Sex", "Age", "Survived"))
#'
#' @aliases DuckDBArraySeed-class
#'
#' @aliases dbconn,DuckDBArraySeed-method
#' @aliases tblconn,DuckDBArraySeed-method
#' @aliases dimtbls,DuckDBArraySeed-method
#' @aliases dimtbls<-,DuckDBArraySeed-method
#' @aliases type,DuckDBArraySeed-method
#' @aliases type<-,DuckDBArraySeed-method
#'
#' @aliases dim,DuckDBArraySeed-method
#' @aliases dimnames,DuckDBArraySeed-method
#' @aliases dimnames<-,DuckDBArraySeed,ANY-method
#' @aliases extract_array,DuckDBArraySeed-method
#' @aliases extract_sparse_array,DuckDBArraySeed-method
#' @aliases DelayedArray,DuckDBArraySeed-method
#'
#' @aliases DuckDBArraySeed
#'
#' @aliases [,DuckDBArraySeed,ANY,ANY,ANY-method
#'
#' @aliases aperm,DuckDBArraySeed-method
#' @aliases t,DuckDBArraySeed-method
#'
#' @aliases show,DuckDBArraySeed-method
#'
#' @seealso
#' \itemize{
#'   \item \code{\link{DuckDBArraySeed-utils}} for the utilities
#'   \item \code{\link{DuckDBArray-class}} for the main class
#'   \item \code{\link{DuckDBArray-utils}} for the main class utilities
#'   \item \code{\link[S4Arrays]{Array}} for the base class
#' }
#'
#' @keywords classes methods
#'
#' @name DuckDBArraySeed-class
NULL

replaceSlots <- BiocGenerics:::replaceSlots

#' @export
#' @import methods BiocGenerics
#' @importClassesFrom DuckDBDataFrame DuckDBTable
#' @importClassesFrom S4Arrays Array
setClass("DuckDBArraySeed", contains = "Array",
         slots = c(table = "DuckDBTable", fill = "ANY", drop = "logical"),
         prototype = prototype(fill = FALSE, drop = FALSE))

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Accessors
###

#' @export
setMethod("dbconn", "DuckDBArraySeed", function(x) callGeneric(x@table))

#' @export
#' @importFrom DuckDBDataFrame tblconn
setMethod("tblconn", "DuckDBArraySeed", function(x, select = TRUE, filter = TRUE) {
    callGeneric(x@table, select = select, filter = filter)
})

#' @export
#' @importFrom DuckDBDataFrame dimtbls
setMethod("dimtbls", "DuckDBArraySeed", function(x, drop = TRUE) {
    callGeneric(x@table, drop = drop)
})

#' @export
#' @importFrom DuckDBDataFrame dimtbls<-
setReplaceMethod("dimtbls", "DuckDBArraySeed", function(x, value) {
    replaceSlots(x, table = callGeneric(x@table, value), check = FALSE)
})

#' @export
#' @importFrom DuckDBDataFrame coltypes
setMethod("type", "DuckDBArraySeed", function(x) unname(coltypes(x@table)))

#' @export
#' @importFrom DuckDBDataFrame coltypes<-
setReplaceMethod("type", "DuckDBArraySeed", function(x, value) {
    table <- x@table
    coltypes(table) <- value
    replaceSlots(x, table = table, check = FALSE)
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Validity
###

#' @importFrom S4Vectors isTRUEorFALSE setValidity2 isSingleString
setValidity2("DuckDBArraySeed", function(x) {
    msg <- NULL
    table <- x@table
    if (length(table@conn) > 0L) {
        if (ncol(table) != 1L) {
            msg <- c(msg, "'table' slot must be a single-column DuckDBTable")
        }
    }
    if (!is.atomic(x@fill) || (length(x@fill) != 1L)) {
        msg <- c(msg, "'fill' slot must be a single atomic value")
    }
    if (!isTRUEorFALSE(x@drop)) {
        msg <- c(msg, "'drop' slot must be TRUE or FALSE")
    }
    msg %||% TRUE
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Seed contract
###

#' @export
#' @importFrom DuckDBDataFrame nkeydim
setMethod("dim", "DuckDBArraySeed", function(x) {
    ans <- nkeydim(x@table)
    if (x@drop) {
        keep <- ans != 1L
        if (!any(keep)) {
            ans <- 1L
        } else {
            ans <- ans[keep]
        }
    }
    ans
})

#' @export
#' @importFrom DuckDBDataFrame keydimnames
setMethod("dimnames", "DuckDBArraySeed", function(x) {
    ans <- keydimnames(x@table)
    if (x@drop) {
        keep <- lengths(ans, use.names = FALSE) != 1L
        if (!any(keep)) {
            ans <- NULL
        } else {
            ans <- ans[keep]
        }
    }
    ans
})

#' @export
#' @importFrom DuckDBDataFrame keydimnames<-
setReplaceMethod("dimnames", "DuckDBArraySeed", function(x, value) {
    keydimnames(x@table) <- value
    x
})

#' @importFrom DuckDBDataFrame maxValues
.checkDenseSize <- function(dims) {
    limit <- maxValues()
    n <- prod(as.numeric(dims))
    if (n > limit) {
        stop(structure(
            class = c("duckdbarray_too_large", "duckdbdataframe_too_large",
                      "duckdbdataframe_error", "error", "condition"),
            list(message = sprintf(
                paste0("a dense array of %s values (%s) would be about %.1f GB in memory, and ",
                       "the limit is %s values. Subset the array, compute in DuckDB (colSums() ",
                       "and the other summaries of the margins), keep it sparse with ",
                       "as(x, \"dgCMatrix\"), or raise the limit with ",
                       "options(DuckDBDataFrame.max_values = ...)."),
                format(n, big.mark = ",", scientific = FALSE),
                paste(format(dims, big.mark = ",", scientific = FALSE, trim = TRUE), collapse = " x "),
                n * 8 / 2^30,
                format(limit, big.mark = ",", scientific = FALSE)),
                call = NULL)))
    }
    invisible(dims)
}

#' @importFrom DuckDBDataFrame maxValues
#' @importFrom SparseArray nzcount
.checkSparseSize <- function(x) {
    limit <- maxValues()
    width <- length(dim(x)) + 1L
    if (prod(as.numeric(dim(x))) * width <= limit) {
        return(invisible(x))
    }
    nnz <- as.numeric(nzcount(x))
    n <- nnz * width
    if (n > limit) {
        stop(structure(
            class = c("duckdbarray_too_large", "duckdbdataframe_too_large",
                      "duckdbdataframe_error", "error", "condition"),
            list(message = sprintf(
                paste0("reading the %s stored entries of the array into memory (%s values, about ",
                       "%.1f GB) is over the limit of %s values. Subset the array, compute in ",
                       "DuckDB (colSums() and the other summaries of the margins), or raise the ",
                       "limit with options(DuckDBDataFrame.max_values = ...)."),
                format(nnz, big.mark = ",", scientific = FALSE),
                format(n, big.mark = ",", scientific = FALSE),
                n * 8 / 2^30,
                format(limit, big.mark = ",", scientific = FALSE)),
                call = NULL)))
    }
    invisible(x)
}

#' @importFrom DuckDBDataFrame nkey keynames
.extract_array_index <- function(x, index) {
    if (!is.list(index)) {
        stop("'index' must be a list")
    }

    table <- x@table
    if (all(vapply(index, is.null, logical(1L)))) {
        index <- table@keycols
    } else {
        # Add names to index list
        if (length(index) == nkey(table)) {
            names(index) <- keynames(table)
        } else if (length(index) == length(dimnames(x))) {
            names(index) <- names(dimnames(x))
        }
        # Replace NULL and integer values with strings
        for (i in names(index)) {
            idx <- index[[i]]
            if (is.null(idx)) {
                index[[i]] <- table@keycols[[i]]
            } else {
                index[[i]] <- table@keycols[[i]][idx]
            }
        }
        # Add dropped dimensions if data are present
        if ((length(index) < nkey(table)) && all(lengths(index, use.names = FALSE) > 0L)) {
            keycols <- table@keycols
            keycols[names(index)] <- index
            index <- keycols
        }
    }

    index
}

.indexDimnames <- function(index) {
    lapply(index, function(y) names(y) %||% as.character(y))
}

.match_int <- function(x, table) {
    if (inherits(x, "integer64")) {
        x <- as.double(x)
    }
    if (inherits(table, "integer64")) {
        table <- as.double(table)
    }
    n <- length(table)
    if (is.integer(table) && table[1L] == 1L && table[n] == n &&
        !is.unsorted(table, strictly = TRUE)) {
        as.integer(x)
    } else {
        match(x, table)
    }
}

# Collect the whole array of a DuckDBArraySeed as raw COO pieces in ONE query.
# Mirrors the collection half of extract_sparse_array (same one-shot
# as.data.frame + .match_int against the in-memory keycol level vectors, so no
# extra DB round-trip), but returns the COO directly instead of building a
# COO_SparseArray -> SVT_SparseArray. The fast coercion methods build their
# concrete target (dgCMatrix / COO_SparseArray / COO_SparseMatrix) straight from
# this, skipping the SVT intermediate the default DelayedArray coercions pay
# for. Assumes an undropped seed (callers defer to the default coercion when
# x@drop is TRUE). Returns list(nzcoo, nzdata, dim, dimnames); nzcoo holds
# 1-based integer positions, one column per key dimension.
#
# Assumes the seed's keycols invariant holds (each (i, j, ...) key
# combination identifies at most one stored row -- see "Keycol uniqueness"
# in ?DuckDBArraySeed). This is not checked here. If it is violated, nzcoo/
# nzdata simply contain one row per duplicate as collected, and what a
# caller ends up with differs by the target representation it builds: the
# dgCMatrix coercion (setAs("DuckDBArray", "dgCMatrix", ...) in
# DuckDBArray-class.R, via Matrix::sparseMatrix(..., repr = "C")) silently
# SUMS duplicate (i, j) entries, while the COO_SparseArray/COO_SparseMatrix
# coercions and the default as.matrix()/SparseArray path silently keep the
# LAST one.
.collectCOO <- function(x) {
    .checkSparseSize(x)
    index <- .extract_array_index(x, vector("list", nkey(x@table)))
    dimnames <- .indexDimnames(index)
    df <- as.data.frame(x@table[dimnames, ], optional = TRUE,
                        limit.rows = FALSE)
    ndim <- length(dimnames)
    nzcoo <- matrix(NA_integer_, nrow = nrow(df), ncol = ndim,
                    dimnames = list(NULL, names(dimnames)))
    for (j in seq_len(ndim)) {
        nzcoo[, j] <- .match_int(df[[j + 1L]], index[[j]])
    }
    list(nzcoo = nzcoo, nzdata = .dropInteger64(df[[1L]]),
         dim = lengths(dimnames, use.names = FALSE), dimnames = dimnames)
}

.coltypeFillVector <- function(type, n = 1L) {
    type <- unname(type)[[1L]]
    if (identical(type, "integer64"))
        return(vector("double", n))
    if (type %in% c("logical", "integer", "double", "character", "raw"))
        return(vector(type, n))
    stop("DuckDBArray value column must be logical, integer, integer64, ",
         "double, character, or raw; got type '", type, "'")
}

.dropInteger64 <- function(x) {
    if (inherits(x, "integer64")) as.double(x) else x
}

# TRUE when the seed's fill is the zero of its column type, i.e. the sparse
# fast paths are valid (same guard extract_sparse_array uses to choose the
# sparse vs dense branch). FALSE => the array is not zero-filled, so a direct
# nonzero-only build would be wrong and callers must defer to the default.
.seedZeroFilled <- function(x) {
    identical(.coltypeFillVector(coltypes(x@table)), x@fill)
}

#' @export
#' @importFrom S4Arrays extract_array
setMethod("extract_array", "DuckDBArraySeed", function(x, index) {
    index <- .extract_array_index(x, index)
    dimnames <- .indexDimnames(index)
    .checkDenseSize(lengths(index, use.names = FALSE))

    # Initialize output array
    output <- array(x@fill, dim = lengths(index, use.names = FALSE))
    if (min(dim(output)) == 0L) {
        return(output)
    }
    dimnames(output) <- dimnames

    # Fill output array
    table <- x@table[dimnames, ]
    df <- as.data.frame(table, optional = TRUE, limit.rows = FALSE)
    if (nrow(df) == 0L) {
        if (x@drop) {
            output <- as.array(drop(output))
        }
        return(output)
    }

    # Columns are ordered: datacol (column 1), then keycols (columns 2, 3, ...)
    midx <- matrix(NA_integer_, nrow = nrow(df), ncol = length(dimnames))
    for (j in seq_along(dimnames)) {
        midx[, j] <- .match_int(df[[j + 1L]], index[[j]])
    }

    output[midx] <- .dropInteger64(df[[1L]]) # datacol is always column 1
    if (x@drop) {
        output <- as.array(drop(output))
    }

    output
})

#' @export
#' @importClassesFrom SparseArray COO_SparseArray
#' @importFrom DuckDBDataFrame coltypes
#' @importFrom SparseArray COO_SparseArray extract_sparse_array
setMethod("extract_sparse_array", "DuckDBArraySeed", function(x, index) {
    if (!identical(.coltypeFillVector(coltypes(x@table)), x@fill)) {
        return(as(extract_array(x, index), "SVT_SparseArray"))
    }

    if (is.list(index) && all(vapply(index, is.null, logical(1L)))) {
        .checkSparseSize(x)
    }
    index <- .extract_array_index(x, index)
    dimnames <- .indexDimnames(index)
    table <- x@table[dimnames, ]
    df <- as.data.frame(table, optional = TRUE, limit.rows = FALSE)
    df[[1L]] <- .dropInteger64(df[[1L]]) # datacol is always column 1
    if (x@drop) {
        dimnames <- dimnames[lengths(dimnames) > 1L]
    }
    if (length(dimnames) == 0L) {
        arr <- array(df[[1L]])
        if ((length(arr) == 0L) && (prod(lengths(index)) == 1L)) {
            arr <- array(x@fill)
        }
        return(as(arr, "SVT_SparseArray"))
    }
    if (nrow(df) == 0L) {
        dim <- lengths(dimnames, use.names = FALSE)
        arr <- array(x@fill, dim = dim, dimnames = dimnames)
        return(as(arr, "SVT_SparseArray"))
    }

    # Columns are ordered: datacol (column 1), then keycols (columns 2, 3, ...)
    dim <- lengths(dimnames, use.names = FALSE)
    nzcoo <- matrix(NA_integer_, nrow = nrow(df), ncol = length(dimnames),
                    dimnames = list(NULL, names(dimnames)))
    for (j in seq_along(names(dimnames))) {
        nzcoo[, j] <- .match_int(df[[j + 1L]], index[[j]])
    }
    nzdata <- df[[1L]]
    coo <- COO_SparseArray(dim = dim, nzcoo = nzcoo, nzdata = nzdata,
                           dimnames = dimnames, check = FALSE)
    as(coo, "SVT_SparseArray")
})

#' @export
#' @importFrom DelayedArray DelayedArray
setMethod("DelayedArray", "DuckDBArraySeed", function(seed) DuckDBArray(seed))

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Constructor
###

#' @export
#' @importFrom DuckDBDataFrame DuckDBTable coltypes
#' @importFrom S4Vectors new2
#' @importFrom stats setNames
DuckDBArraySeed <- function(conn, datacol, keycols, dimtbls = NULL, type = NULL) {
    if (!is.null(type)) {
        type <- setNames(type, names(datacol) %||% datacol)
    }
    table <- DuckDBTable(conn, datacols = datacol, keycols = keycols,
                         dimtbls = dimtbls, type = type)
    fill <- .coltypeFillVector(coltypes(table))
    new2("DuckDBArraySeed", table = table, fill = fill, drop = FALSE, check = FALSE)
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Subsetting
###

# Vendored from S4Arrays:::extract_Nindex_from_syscall() (unexported; an
# R CMD check NOTE otherwise flags the ':::' call), which reconstructs the
# per-dimension Nindex list from the enclosing `[` method's own call and
# frame. Kept identical to the original.
.extract_Nindex_from_syscall <- function(call, eframe) {
    Nindex <- lapply(seq_len(length(call) - 2L), function(i) {
        subscript <- call[[2L + i]]
        if (missing(subscript))
            return(NULL)
        subscript <- eval(subscript, envir = eframe, enclos = eframe)
        if (is.null(subscript))
            return(integer(0))
        subscript
    })
    argnames <- tail(names(call), n = -2L)
    if (!is.null(argnames))
        Nindex <- Nindex[!(argnames %in% c("drop", "exact", "value"))]
    if (length(Nindex) == 1L && is.null(Nindex[[1L]]))
        Nindex <- Nindex[0L]
    Nindex
}

#' @importFrom DuckDBDataFrame nkey keynames keydimnames
.subset_DuckDBArraySeed <- function(x, Nindex, drop) {
    table <- x@table
    ndim <- nkey(table)
    nsubscript <- length(Nindex)
    if (nsubscript == 0L)
        return(x)  # no-op
    if (nsubscript != ndim) {
        stop("incorrect number of subscripts")
    }

    names(Nindex) <- keynames(table)
    for (i in names(Nindex)) {
        if (is.null(Nindex[[i]])) {
            Nindex[[i]] <- keydimnames(table)[[i]]
        }
    }

    replaceSlots(x, table = table[Nindex, ], drop = drop, check = FALSE)
}

#' @export
#' @importFrom S4Vectors isTRUEorFALSE
setMethod("[", "DuckDBArraySeed", function(x, i, j, ..., drop = TRUE) {
    Nindex <- .extract_Nindex_from_syscall(sys.call(), parent.frame())
    .subset_DuckDBArraySeed(x, Nindex = Nindex, drop = drop)
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Transposition
###

#' @export
#' @importFrom DuckDBDataFrame nkey
setMethod("aperm", "DuckDBArraySeed", function(a, perm, ...) {
    k <- nkey(a@table)
    if ((length(perm) != k) || !setequal(perm, seq_len(k))) {
        stop("'perm' must be a permutation of 1:", k)
    }
    a@table@keycols <- a@table@keycols[perm]
    a
})

#' @export
#' @importFrom DuckDBDataFrame nkey
setMethod("t", "DuckDBArraySeed", function(x) {
    if (nkey(x@table) != 2L) {
        stop("'t()' is only defined for 2-dimensional DuckDBArray objects")
    }
    aperm(x, perm = 2:1)
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Display
###

#' @export
#' @importFrom S4Arrays is_sparse
#' @importFrom S4Vectors classNameForDisplay
setMethod("show", "DuckDBArraySeed", function(object) {
    cat(sprintf("<%s>%s %s object of type \"%s\"\n",
                paste(dim(object), collapse = " x "),
                if (is_sparse(object)) " sparse" else "",
                classNameForDisplay(object), type(object)))
    invisible(NULL)
})
