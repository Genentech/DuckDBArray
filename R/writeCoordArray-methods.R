### Nothing in this file is exported except the public writeCoordArray generic and methods.
#
# Public S4 generic and methods for writing array-like objects in coordinate format.
# Includes argument validation helpers used by both methods.

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Validation helpers
###

### Validate arrow type
.validateArrowtype <- function(arrowtype) {
    if (!is.null(arrowtype) && !inherits(arrowtype, "DataType")) {
        stop("'arrowtype' must be NULL or an arrow DataType object ",
             "(see e.g. arrow::int32(), arrow::uint16())")
    }
}

# Validate the append-mode arguments as a group. Returns a named list
# (along, offset, group_offset) with each element coerced to integer when
# append = TRUE, or a "no-op" list with along = NULL / offset = 0L /
# group_offset = 0L when append = FALSE.
#' @importFrom S4Vectors isSingleNumber isTRUEorFALSE
#' @importFrom DuckDBDataFrame validateAppendOffset
.validateAppend <-
function(append, grid, along, offset, group_offset, path, ndim)
{
    if (!isTRUEorFALSE(append)) {
        stop("'append' must be a single logical (TRUE or FALSE)")
    }
    if (!append) {
        return(list(along = NULL, offset = 0L, group_offset = 0L))
    }

    if (length(grid) <= 1L) {
        stop("'append = TRUE' requires hive-partitioned output ",
             "(length(grid) > 1L)")
    }
    if (!isSingleNumber(along) || along != as.integer(along) ||
        along < 1L || along > ndim) {
        stop("'along' must be a single integer in 1:", ndim,
             " when 'append = TRUE'")
    }
    offset <- validateAppendOffset(offset)
    if (!isSingleNumber(group_offset) ||
        group_offset != as.integer(group_offset) ||
        group_offset < 0L) {
        stop("'group_offset' must be a single non-negative integer")
    }
    if (!dir.exists(path)) {
        stop("'append = TRUE' but target directory does not exist: ", path)
    }

    list(along = as.integer(along),
         offset = offset,
         group_offset = as.integer(group_offset))
}

# Validate 'max_dim'. Returns the coerced integer vector, or NULL when
# the caller did not supply one.
.validateMaxDim <-
function(max_dim, x, append, along, offset, ndim)
{
    if (is.null(max_dim)) {
        return(NULL)
    }
    if (!is.numeric(max_dim) || length(max_dim) != ndim ||
        anyNA(max_dim) ||
        !all(max_dim == round(max_dim))) {
        stop("'max_dim' must be NULL or an integer vector of length ", ndim)
    }
    if (all(max_dim <= .Machine$integer.max)) {
        max_dim <- as.integer(max_dim)
    }
    if (any(max_dim < dim(x))) {
        j <- which(max_dim < dim(x))[1L]
        stop("'max_dim[", j, "]' (", max_dim[j],
             ") must be >= dim(x)[", j, "] (", dim(x)[j], ")")
    }
    if (append && max_dim[along] < dim(x)[along] + offset) {
        stop("'max_dim[", along, "]' (", max_dim[along],
             ") must be >= dim(x)[", along, "] + offset (",
             dim(x)[along] + offset, ")")
    }
    max_dim
}

# The names of the index columns and of the value column are the names of
# columns of a file that DuckDB reads without regard to case, and the names of
# the index columns are also the names of directories (<index><suffix>=<n>) when
# a grid is written. They are refused, not renamed, when two are the same up to
# case, when one is not a name that can be a directory, or when the value column
# is named like one of the columns that hold the grid cell of an index.
#' @importFrom DuckDBDataFrame checkParquetColumnNames checkEntryNames
.checkCoordNames <-
function(indexcols, datacol, grid, grid_suffix)
{
    if (!is.character(indexcols) || !is.character(datacol) || length(datacol) != 1L)
        stop("'indexcols' must be a character vector and 'datacol' a single string")
    checkEntryNames("index columns", indexcols)
    if (any(grepl("=", indexcols, fixed = TRUE)))
        stop("the names of the index columns become the names of directories, ",
             "and these cannot: ",
             paste(sprintf("'%s'", indexcols[grepl("=", indexcols, fixed = TRUE)]),
                   collapse = ", "),
             ". A name must not contain '='. Rename them.", call. = FALSE)
    cols <- c(indexcols, datacol)
    if (!is.null(grid))
        cols <- c(cols, paste0(indexcols, grid_suffix))
    checkParquetColumnNames(cols)
    invisible(NULL)
}

#' @importFrom dplyr collect summarize
#' @importFrom DuckDBDataFrame DuckDBTable tblconn
.checkAppendOffset <- function(path, indexcols, along, offset) {
    col <- indexcols[[along]]
    mx <- tryCatch(
        collect(summarize(tblconn(DuckDBTable(path), select = FALSE),
                          mx = max(!!as.name(col), na.rm = TRUE)))[["mx"]],
        error = function(e) NULL)
    if (is.null(mx) || length(mx) != 1L || is.na(mx)) {
        return(invisible(NULL))
    }
    mx <- as.numeric(mx)
    if (offset < mx) {
        stop(structure(
            class = c("duckdbarray_append_error", "error", "condition"),
            list(message = sprintf(
                paste0("'offset' is %s, but the dataset at '%s' already has entries up to ",
                       "coordinate %s of '%s'. The slab would start at %s and write ",
                       "coordinates that are already there a second time. 'offset' is the ",
                       "number of coordinates along '%s' that are already written, so use ",
                       "%s or more."),
                format(offset, scientific = FALSE), path,
                format(mx, scientific = FALSE), col,
                format(offset + 1, scientific = FALSE), col,
                format(mx, scientific = FALSE)),
                call = NULL)))
    }
    invisible(NULL)
}

# Shared preamble for writeCoordArray methods: unique column names,
# append validation, max_dim validation, and CoordSchema preparation.
.setupCoordWrite <-
function(x, path, indexcols, datacol, grid, grid_suffix,
         arrowtype, max_dim, append, along, offset, group_offset,
         infer_value = TRUE, BPPARAM = NULL)
{
    if (is.null(dim(x))) {
        stop("the default method of writeCoordArray requires 'x' to be array-like")
    }
    if (inherits(x, "table")) {
        x <- unclass(x)
    }
    ndim <- length(dim(x))

    .checkCoordNames(indexcols, datacol, grid, grid_suffix)

    .validateArrowtype(arrowtype)

    ap <- .validateAppend(append, grid, along, offset, group_offset,
                          path, ndim)
    along <- ap$along
    offset <- ap$offset
    group_offset <- ap$group_offset

    max_dim <- .validateMaxDim(max_dim, x, append, along, offset, ndim)

    schema <- .prepareCoordSchema(
        x, indexcols, datacol, arrowtype, max_dim,
        append, along, offset, path, grid, BPPARAM,
        infer_value = infer_value
    )

    if (append) {
        checkHiveAppendPartitions(path = path, indexcols = indexcols,
                                  grid_suffix = grid_suffix, grid = grid,
                                  along = along, group_offset = group_offset)
        .checkAppendOffset(path, indexcols, along, offset)
    }

    list(x = x,
         indexcols = indexcols,
         datacol = datacol,
         schema = schema,
         along = along,
         offset = offset,
         group_offset = group_offset)
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Public API
###

#' Write an Array-Like Object in Coordinate Format
#'
#' @description
#' An \code{arrow::write_dataset} wrapper function to write array-like objects
#' in coordinate format. If dimension names are present, they are substituted
#' for the corresponding indices.
#'
#' @details
#' \strong{Sizing \code{grid} for large or sparse arrays:} when \code{grid}
#' is \code{NULL}, \code{defaultAutoGrid(COO_SparseArray(dim(x)))} sizes
#' partitions from \code{dim(x)} alone: a dense element-count budget
#' (\code{DelayedArray::getAutoBlockSize()} bytes, divided by the value
#' type's element size) that \code{DelayedArray::getAutoBlockShape()}
#' distributes across axes (\code{"scale"} proportionally to each axis's
#' extent; \code{"hypercube"}, the default, splits every axis by the same
#' factor). Neither setting looks at how many non-zero entries \code{x}
#' actually has, so for a sparse \code{x} the defaults budget partitions as
#' if \code{x} were fully dense, which can produce far more or far fewer
#' partitions than the on-disk (non-zero-only) data volume warrants.
#'
#' To size partitions off the real, sparse data volume instead, call
#' \code{DelayedArray::setAutoBlockSize(target_bytes / density)} and
#' \code{DelayedArray::setAutoBlockShape("scale")} before \code{grid} is
#' computed (i.e. before this call, since \code{grid = NULL} computes it
#' internally), where \code{density = nnz(x) / prod(dim(x))} and
#' \code{target_bytes} is the desired size, in bytes, of each partition's
#' non-zero payload. Inflating the nominal (dense) budget by \code{1 /
#' density} means that once only the non-zero entries are actually stored,
#' each partition lands near \code{target_bytes}. A literal, fixed
#' \code{setAutoBlockSize()} value tuned for one dataset (as opposed to one
#' derived from that dataset's own \code{density}) does not generalize to a
#' dataset of different size or sparsity.
#'
#' This correction has a hard ceiling: \code{block.length} (the dense
#' element count \code{defaultAutoGrid()} budgets per partition) cannot
#' exceed \code{.Machine$integer.max} (about 2.15 billion) regardless of
#' \code{setAutoBlockSize()}; larger values error with "Automatic block
#' length is too big". When \code{prod(dim(x))} is large enough that
#' \code{prod(dim(x)) / .Machine$integer.max} alone exceeds the number of
#' partitions wanted, no \code{setAutoBlockSize()} /
#' \code{setAutoBlockShape()} combination can reach it -- e.g. for a
#' \code{378345 x 14628532} array, that ratio is already about 2,577, so
#' even at the legal maximum block size the default (hypercube) shape
#' reaches only on the order of 2,600-2,844 partitions, far short of a
#' target in the low hundreds. In that regime \code{grid} must be
#' constructed some other way, e.g. an explicit
#' \code{\link[S4Arrays]{RegularArrayGrid}} sized from \code{nnz(x)}
#' directly rather than from \code{dim(x)}.
#'
#' @section Layout of the output:
#' The index columns are the integers 1 to the extent of each dimension. When
#' the grid has more than one cell the files are in hive directories, one level
#' for each dimension, named \code{paste0(indexcols[j], grid_suffix, "=", k)}.
#' The group numbers \code{k} start at 1 and are only the names of the groups:
#' the dimension tables, not the arithmetic on \code{k}, say which indices a
#' group holds, and a reader should not assume that they start at 0.
#'
#' The entries of each file are sorted by the last index and then the first,
#' that is sample-major for a features-by-samples matrix, when \code{x} is an
#' array in memory. They are \emph{not} sorted when \code{x} is a DuckDBArray
#' and the grid has more than one cell: DuckDB (2.0.1) does not keep the order
#' of the query when it writes partitions. Nothing in the format depends on the
#' order, but a reader that wants one has to sort.
#'
#' The values are written as the array has them, which for a DuckDBArray is its
#' R type (a 32-bit integer, a double, ...). \code{arrowtype} writes them as
#' another type, and a number that the type cannot hold without changing it is
#' an error, as it is for an array in memory.
#'
#' @param x An array-like object.
#' @param path The path to write the array-like object to.
#' @param indexcols A character vector of column names for the dimensions of the
#' array.
#' @param datacol A character string specifying the column name containing the
#' array values in the resulting table. Defaults to "value".
#' @param grid An optional \link[S4Arrays]{ArrayGrid} to use for partitioning
#' the array. If \code{NULL}, uses
#' \code{defaultAutoGrid(COO_SparseArray(dim(x)))}.
#' @param grid_suffix A character string to append to the partitioning
#' directories if the grid contains more than one cell. Defaults to "_group".
#' @param BPPARAM A \link[BiocParallel]{BiocParallelParam} object to use for
#' parallel processing when \code{grid} contains multiple cells (ANY method only).
#' Defaults to \code{getAutoBPPARAM()}. Note: The \code{DuckDBArray} method
#' does not support this parameter because DuckDB connections are not thread-safe
#' for concurrent execution. The \code{DuckDBArray} method uses sequential
#' execution and relies on DuckDB's internal parallelism for performance.
#' @param arrowtype An optional \link[arrow]{DataType} for the value column
#' (e.g. \code{arrow::int32()}, \code{arrow::uint16()},
#' \code{arrow::float64()}). When \code{NULL} and \code{append = FALSE}, the
#' \code{ANY} method infers the type from the data: the narrowest type
#' capable of representing the range of non-zero values if they are all
#' whole numbers, and otherwise \code{double}. A logical array is written as
#' \code{bool}. \code{NaN}, \code{Inf} and \code{-Inf} are not whole numbers,
#' so an array that has one is written as \code{double}, and \code{NA} is
#' missing in any type. A value is never changed to fit the type: values that the
#' type cannot hold as they are (a fraction or \code{NaN} in an integer type, or a
#' number out of its range) stop the write with an error, which for an append
#' says that the type of the existing dataset is too narrow. The \code{DuckDBArray}
#' method does not materialize values to compute this range; it instead
#' takes the value column's existing declared type from \code{x}'s backing
#' table as-is (e.g. a column declared \code{DOUBLE} writes \code{double}
#' even if every non-zero value would fit in a narrower integer type). Pass
#' \code{arrowtype} explicitly to narrow the on-disk type for a
#' \code{DuckDBArray} source. When \code{NULL} and \code{append = TRUE}, the
#' type is read from an existing parquet file under \code{path} so that the
#' appended slab always matches the existing value-column schema. When
#' supplied explicitly in append mode, it is verified to match the existing
#' schema; a mismatch aborts the call before any file is written.
#' @param max_dim Optional integer vector of length \code{length(dim(x))}
#' giving an upper bound on the coordinates in each dimension. Controls the
#' arrow type chosen for each index column: the narrowest unsigned integer
#' type that can represent \code{0..max_dim[j]} is picked for column
#' \code{indexcols[j]}. When \code{NULL} and \code{append = FALSE}, the
#' \code{ANY} method uses \code{dim(x)}; the \code{DuckDBArray} method
#' instead takes each index column's existing declared type from \code{x}'s
#' backing table as-is, without regard to \code{dim(x)}. Pass \code{max_dim}
#' explicitly to narrow the on-disk index types for a \code{DuckDBArray}
#' source. When \code{NULL} and \code{append = TRUE}, the index-column types
#' are read from an existing parquet file under \code{path} so that the
#' appended slab always matches the existing index-column schema. When
#' supplied explicitly in append mode, the resulting types are verified to
#' match the existing schema; a mismatch aborts the call before any file is
#' written. The caller does not need to know the exact final extent, only an
#' upper bound on it; setting \code{max_dim} too high only costs a slightly
#' wider integer type on disk.
#' @param append Logical; when \code{TRUE}, write additional hive-style
#' partitions into an existing directory previously created by
#' \code{writeCoordArray}. Append mode is only supported for hive-partitioned
#' output (i.e. \code{length(grid) > 1L}); each cell of the supplied
#' \code{grid} produces a new partition directory along dimension
#' \code{along}. Before writing, \code{writeCoordArray} performs several
#' corruption-prevention checks against the existing dataset:
#' \itemize{
#'   \item \code{path} must already exist and be laid out as a hive
#'   partitioning (top-level entries must all be
#'   \code{paste0(indexcols[1], grid_suffix, "=", <integer>)} subdirectories).
#'   \item At least one parquet file must exist under \code{path}, and its
#'   schema must contain every \code{indexcols[j]} and \code{datacol}.
#'   \item The value-column and every index-column arrow type must match
#'   the existing schema. If \code{arrowtype}/\code{max_dim} were supplied,
#'   a mismatch errors; if not, the existing types are adopted.
#'   \item No partition directory that this call would write to may already
#'   exist (otherwise \code{group_offset} is too small and the call would
#'   silently overwrite previously-written data).
#' }
#' Because arrow's dataset reader requires a uniform schema across files,
#' these checks make silent schema drift and silent partition collisions
#' impossible. Defaults to \code{FALSE}.
#' @param along Integer index of the dimension along which to append new
#' partitions. Required when \code{append = TRUE}.
#' @param offset Non-negative integer added to the coordinates in dimension
#' \code{along} for every non-zero written in this call. Typically the total
#' extent already written along \code{along} by previous calls. Defaults to
#' \code{0L}.
#' @param group_offset Non-negative integer added to the partition group
#' index along dimension \code{along} (i.e. the value embedded in the
#' \code{paste0(indexcols[along], grid_suffix)} subdirectory) so that new
#' partition directories do not collide with existing ones. Typically the
#' total number of partition groups already written along \code{along} by
#' previous calls. Defaults to \code{0L}.
#' @param cluster_by Optional within-partition row ordering. For the DuckDBArray
#' fast path: a \code{\link[DuckDBDataFrame]{zorder}()} / \code{hilbert()} spec
#' or a character vector of index columns (e.g. one dimension's index to cluster
#' the COO on that axis, tightening its zonemaps so a range/point query on that
#' axis prunes row groups). For any other array: a character vector of
#' \code{indexcols} / \code{datacol} names, by which the stored entries of each
#' cell of the grid are sorted (in that order, ties in the order that they had)
#' before they are written. Columns refer to \code{indexcols} / \code{datacol}.
#' Default \code{NULL} keeps the existing index ordering (output
#' byte-identical). A faithful reorder only; the COO is order-agnostic on read.
#' @param ... Additional arguments to pass to \code{arrow::write_dataset}.
#' Note that \code{existing_data_behavior} defaults to \code{"error"} (rather
#' than arrow's default of \code{"overwrite_or_ignore"}) so that a re-run
#' into a populated \code{path} fails loudly instead of silently clobbering
#' or merging existing data. Pass \code{existing_data_behavior = "delete_matching"}
#' or similar to override.
#'
#' @author Patrick Aboyoun
#'
#' @return Called for its side effect of writing \code{x} to \code{path} as
#' coordinate-format Parquet; returns \code{NULL} invisibly.
#'
#' @examples
#' # Write the state.x77 matrix to multiple Parquet files using grid partitioning
#' tf <- tempfile()
#' state_grid <- RegularArrayGrid(dim(state.x77), c(10, 4))
#' writeCoordArray(state.x77, file.path(tf, "state"), grid = state_grid)
#' list.files(tf, full.names = TRUE, recursive = TRUE)
#'
#' # Append mode: write two column-slabs as distinct hive partitions without
#' # first materializing cbind(slab1, slab2). Omitting 'arrowtype' and
#' # 'max_dim' is safe -- both are read from the existing schema so the
#' # appended slab is guaranteed to match.
#' tf2 <- tempfile()
#' slab1 <- state.x77[, 1:4]
#' slab2 <- state.x77[, 5:8]
#' grid1 <- RegularArrayGrid(dim(slab1), c(10L, 2L))  # 2 col partitions
#' grid2 <- RegularArrayGrid(dim(slab2), c(10L, 2L))  # 2 more col partitions
#' writeCoordArray(slab1, file.path(tf2, "state"), grid = grid1)
#' writeCoordArray(slab2, file.path(tf2, "state"), grid = grid2,
#'                 append = TRUE, along = 2L,
#'                 offset = ncol(slab1), group_offset = dim(grid1)[2L])
#'
#' # Pinning 'arrowtype' / 'max_dim' is still useful when the first slab's
#' # inferred schema is narrower than you want the final dataset to have
#' # (e.g. a small first slab that picks uint8 but you know later slabs
#' # will need uint16). Pin both on every call for a fully-predictable
#' # dataset schema.
#' tf3 <- tempfile()
#' int_slab   <- state.x77[, c("Population", "Income")]
#' float_slab <- state.x77[, c("Illiteracy", "Life Exp")]
#' grid_i <- RegularArrayGrid(dim(int_slab),   c(10L, 2L))
#' grid_f <- RegularArrayGrid(dim(float_slab), c(10L, 2L))
#' max_dim <- c(nrow(state.x77), ncol(state.x77))
#' writeCoordArray(int_slab, file.path(tf3, "state"), grid = grid_i,
#'                 arrowtype = arrow::float64(), max_dim = max_dim)
#' writeCoordArray(float_slab, file.path(tf3, "state"), grid = grid_f,
#'                 arrowtype = arrow::float64(), max_dim = max_dim,
#'                 append = TRUE, along = 2L,
#'                 offset = ncol(int_slab),
#'                 group_offset = dim(grid_i)[2L])
#'
#' @keywords IO
#'
#' @export
#' @rdname writeCoordArray
setGeneric("writeCoordArray",
function(x,
         path,
         indexcols = names(dimnames(x)) %||% sprintf("index%d", seq_along(dim(x))),
         datacol = "value",
         grid = defaultAutoGrid(COO_SparseArray(dim(x))),
         grid_suffix = "_group",
         arrowtype = NULL,
         max_dim = NULL,
         append = FALSE,
         along = NULL,
         offset = 0L,
         group_offset = 0L,
         ...)
    standardGeneric("writeCoordArray")
)

#' @export
#' @importFrom DelayedArray blockApply defaultAutoGrid getAutoBPPARAM
#' @importFrom DuckDBDataFrame checkHiveAppendPartitions
#' @importFrom S4Vectors head tail
#' @importFrom SparseArray COO_SparseArray nzvals
#' @rdname writeCoordArray
setMethod("writeCoordArray", "ANY",
function(x,
         path,
         indexcols = names(dimnames(x)) %||% sprintf("index%d", seq_along(dim(x))),
         datacol = "value",
         grid = defaultAutoGrid(COO_SparseArray(dim(x))),
         grid_suffix = "_group",
         arrowtype = NULL,
         max_dim = NULL,
         append = FALSE,
         along = NULL,
         offset = 0L,
         group_offset = 0L,
         cluster_by = NULL,
         BPPARAM = getAutoBPPARAM(),
         ...)
{
    prep <- .setupCoordWrite(x, path, indexcols, datacol, grid, grid_suffix,
                             arrowtype, max_dim, append, along, offset,
                             group_offset, infer_value = TRUE,
                             BPPARAM = BPPARAM)
    x <- prep$x
    indexcols <- prep$indexcols
    datacol <- prep$datacol
    .checkClusterBy(cluster_by, c(indexcols, datacol))
    schema <- prep$schema
    along <- prep$along
    offset <- prep$offset
    group_offset <- prep$group_offset

    dimnames(x) <- lapply(dim(x), function(d) as.character(seq_len(d)))

    claim <- .claimCoordPath(path, append)
    done <- FALSE
    on.exit(if (!done) .abandonCoordPath(claim), add = TRUE)
    if (length(grid) == 1L) {
        .writeCoordArray(x, path = path, indexcols = indexcols,
                         datacol = datacol, schema = schema,
                         cluster_by = cluster_by, ...)
    } else {
        blockApply(x, FUN = .writeCellFUN,
                   path = path,
                   cluster_by = cluster_by,
                   indexcols = indexcols,
                   datacol = datacol,
                   schema = schema,
                   grid_suffix = grid_suffix,
                   along = along,
                   offset = offset,
                   group_offset = group_offset,
                   ...,
                   grid = grid,
                   as.sparse = TRUE,
                   BPPARAM = BPPARAM,
                   verbose = NA)
    }
    done <- TRUE
    .releaseCoordPath(claim)

    invisible(NULL)
})

#' @export
#' @importFrom DBI dbGetQuery
#' @importFrom dbplyr sql_render
#' @importFrom DuckDBArray dbconn tblconn
#' @importFrom DuckDBDataFrame arrowTypeToName checkHiveAppendPartitions
#' @rdname writeCoordArray
setMethod("writeCoordArray", "DuckDBArray",
function(x,
         path,
         indexcols = names(dimnames(x)) %||% sprintf("index%d", seq_along(dim(x))),
         datacol = "value",
         grid = defaultAutoGrid(COO_SparseArray(dim(x))),
         grid_suffix = "_group",
         arrowtype = NULL,
         max_dim = NULL,
         append = FALSE,
         along = NULL,
         offset = 0L,
         group_offset = 0L,
         cluster_by = NULL,
         ...)
{
    # DuckDBArray fast-path using SQL COPY TO
    # NOTE: This method does NOT support BPPARAM because DuckDB connections
    # are not thread-safe for concurrent query execution. All DuckDBArray
    # objects share a singleton connection via acquireDuckDBConn(). DuckDB's
    # internal parallelism (worker_threads setting) provides sufficient
    # performance for COPY TO operations.
    seed <- x@seed
    conn <- dbconn(seed)
    tbl <- tblconn(seed)

    # Auto-detect indexcols from table keycols if not provided
    if (is.null(indexcols)) {
        indexcols <- names(seed@table@keycols)
    }

    prep <- .setupCoordWrite(x, path, indexcols, datacol, grid, grid_suffix,
                             arrowtype, max_dim, append, along, offset,
                             group_offset, infer_value = FALSE,
                             BPPARAM = NULL)
    indexcols <- prep$indexcols
    datacol <- prep$datacol
    schema <- prep$schema
    along <- prep$along
    offset <- prep$offset
    group_offset <- prep$group_offset

    if (!append) {
        schema_probe <- dbGetQuery(conn, sprintf(
            "SELECT * FROM (%s) LIMIT 0",
            sql_render(tbl)
        ))
        if (is.null(arrowtype)) {
            schema$value <- arrowTypeToName(
                .duckdbTypeToArrow(class(schema_probe[[datacol]])[1L])
            )
        }
        if (is.null(max_dim)) {
            schema$index <- vapply(indexcols, function(col) {
                arrowTypeToName(
                    .duckdbTypeToArrow(class(schema_probe[[col]])[1L])
                )
            }, character(1L))
            names(schema$index) <- indexcols
        }
    }

    schema_arrow <- .coordSchemaArrowTypes(schema)

    valuetype <- if (!is.null(arrowtype)) schema_arrow$value
    if (!is.null(valuetype)) {
        .checkValueCast(conn, tbl, datacol, valuetype)
    }

    if (length(grid) == 1L && append) {
        stop("'append = TRUE' requires hive-partitioned output ",
             "(length(grid) > 1L)")
    }
    claim <- .claimCoordPath(path, append)
    done <- FALSE
    on.exit(if (!done) .abandonCoordPath(claim), add = TRUE)
    if (length(grid) == 1L) {
        .writeDuckDBArraySingle(x,
                                path = path,
                                indexcols = indexcols,
                                datacol = datacol,
                                arrowtype = valuetype,
                                idxtypes = if (!is.null(max_dim)) schema_arrow$index,
                                cluster_by = cluster_by,
                                ...)
    } else {
        .writeDuckDBArrayPartitionedWithPartitionBy(x,
                                                    path = path,
                                                    indexcols = indexcols,
                                                    datacol = datacol,
                                                    grid = grid,
                                                    grid_suffix = grid_suffix,
                                                    idxtypes = schema_arrow$index,
                                                    arrowtype = valuetype,
                                                    along = along,
                                                    offset = offset,
                                                    group_offset = group_offset,
                                                    append = append,
                                                    cluster_by = cluster_by,
                                                    ...)
    }
    done <- TRUE
    .releaseCoordPath(claim)

    invisible(NULL)
})
