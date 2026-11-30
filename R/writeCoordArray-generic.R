### Nothing in this file is exported.
#
# Generic write path utilities for writeCoordArray,ANY method.
# These helpers support blockApply-based writes to Arrow/Parquet for
# array-like objects that don't have a specialized fast-path implementation.

# blockApply FUN used by writeCoordArray for multi-cell grids. Computes
# this cell's partition-group coordinates, builds the hive-style
# partition subdirectory, and hands the block to .writeCoordArray.
#' @importFrom DelayedArray currentViewport effectiveGrid
#' @importFrom S4Arrays mapToGrid
.writeCellFUN <-
function(x, path, indexcols, datacol, grid_suffix, schema, along, offset,
         group_offset, ...)
{
    grid <- effectiveGrid()
    viewport <- currentViewport()
    group <- as.vector(mapToGrid(start(viewport), grid)[["major"]])

    if (!is.null(along) && group_offset > 0L) {
        group[along] <- group[along] + group_offset
    }

    subdir <- paste0(indexcols, grid_suffix, "=", group)
    path <- do.call(file.path, c(list(path), subdir))

    .writeCoordArray(x, path = path, indexcols = indexcols,
                     datacol = datacol, schema = schema,
                     along = along, offset = offset, ...)
}

# Write a single coordinate-format block to 'path'. Every call writes
# with the caller-supplied (or externally-inferred) arrow types
# verbatim: no per-block type inference happens here, so every partition
# of a multi-cell write and every successive append share an identical
# schema.
.writeCoordArray <-
function(x, path, indexcols, datacol, schema, along = NULL, offset = 0L,
         cluster_by = NULL, ...)
{
    coords_df <- .extractSparseCoordinates(x, indexcols, datacol, along, offset)
    coords_df <- .orderCoordinates(coords_df, cluster_by)
    .writeArrowDataset(coords_df, path, indexcols, datacol, schema, ...)
    invisible(NULL)
}

# 'cluster_by' names columns of the write, and has to be a character vector of
# them: the fast path of a DuckDBArray takes a specification of an order as well,
# and a specification here would be sorted by nothing and not said.
.checkClusterBy <- function(cluster_by, columns) {
    if (is.null(cluster_by)) {
        return(invisible(NULL))
    }
    if (!is.character(cluster_by) || anyNA(cluster_by) || !length(cluster_by)) {
        stop("'cluster_by' must be NULL or a character vector of column names of the ",
             "write for an array that is not a DuckDBArray", call. = FALSE)
    }
    bad <- setdiff(cluster_by, columns)
    if (length(bad)) {
        stop("'cluster_by' names columns that the write does not have: ",
             paste(sprintf("'%s'", bad), collapse = ", "), ". The columns are ",
             paste(sprintf("'%s'", columns), collapse = ", "), call. = FALSE)
    }
    invisible(cluster_by)
}

# The stored entries sorted by the columns of 'cluster_by' (first, to last), and
# in the order that they had among those that are equal.
.orderCoordinates <- function(coords_df, cluster_by) {
    if (is.null(cluster_by) || length(coords_df[[1L]]) < 2L) {
        return(coords_df)
    }
    ord <- do.call(order, unname(coords_df[cluster_by]))
    lapply(coords_df, function(col) col[ord])
}

# Extract sparse coordinates from array-like object and build a data frame
# with index columns and value column. Handles coordinate remapping via
# dimnames and offset shifting for append mode.
#' @importFrom SparseArray nzwhich nzvals
.extractSparseCoordinates <-
function(x, indexcols, datacol, along = NULL, offset = 0L)
{
    lst <- asplit(nzwhich(x, arr.ind = TRUE), 2L)
    names(lst) <- indexcols
    lst[[datacol]] <- nzvals(x)

    # Map block-local row indices back to the original coordinates, then
    # shift 'along' coordinates by 'offset' in append mode.
    indices <- lapply(dimnames(x), as.integer)
    for (j in seq_along(indices)) {
        lst[[j]] <- indices[[j]][lst[[j]]]
    }
    if (!is.null(along) && offset > 0L) {
        lst[[along]] <- lst[[along]] + offset
    }

    lst
}

#' @importFrom arrow Array
.castValues <- function(vals, arrowtype, datacol) {
    tryCatch(
        Array$create(vals)$cast(arrowtype),
        error = function(e) {
            stop(sprintf(paste0("the values of '%s' cannot be stored as %s ",
                                "without changing them: %s. Use a wider type, as ",
                                "arrowtype = arrow::float64()."),
                         datacol, arrowtype$ToString(),
                         sub("^Invalid: ", "", conditionMessage(e))),
                 call. = FALSE)
        })
}

# Write coordinate data frame to Arrow/Parquet with type coercion and
# routing to either empty or non-empty write path.
#' @importFrom arrow Array
.writeArrowDataset <-
function(coords_df, path, indexcols, datacol, schema, ...)
{
    idxtypes <- .resolveArrowTypeList(schema$index)
    arrowtype <- .resolveArrowType(schema$value)
    for (j in seq_along(indexcols)) {
        coords_df[[j]] <- Array$create(coords_df[[j]], type = idxtypes[[j]])
    }
    if (!is.null(arrowtype)) {
        coords_df[[datacol]] <- .castValues(coords_df[[datacol]], arrowtype, datacol)
    }

    class(coords_df) <- "data.frame"
    attr(coords_df, "row.names") <- .set_row_names(length(coords_df[[1L]]))

    if (nrow(coords_df) == 0L) {
        .writeEmptyParquet(coords_df, path, ...)
    } else {
        .writeParquetDataset(coords_df, path, ...)
    }
}

# Write an empty coord-format parquet file (preserves the schema) at
# path/part-0.parquet. Refuses to overwrite an existing file.
#' @importFrom arrow write_parquet
#' @importFrom DuckDBDataFrame parquetPartPath resolveParquetCompression
.writeEmptyParquet <- function(lst, path, ...) {
    if (!dir.exists(path)) {
        dir.create(path, recursive = TRUE)
    }
    target <- parquetPartPath(path, 0L)
    if (file.exists(target)) {
        stop("target file already exists: ", target,
             " (refusing to overwrite)")
    }
    cmp <- resolveParquetCompression()
    write_parquet(lst, target,
                  compression = cmp[["compression"]],
                  compression_level = cmp[["compression_level"]], ...)
}

# Write a non-empty coord-format block as a parquet dataset under
# 'path'. Defaults 'existing_data_behavior' to "error" (overriding
# arrow's silent-clobber default) so a re-run into a populated path
# fails loudly unless the caller explicitly opts into overwrite
# semantics via '...'.
#
# Row-group size tuning notes for DuckDB query performance:
#
#   DuckDB processes data in vectors of 2048 rows (STANDARD_VECTOR_SIZE).
#   Row-group sizes that are multiples of 2048 align with DuckDB's
#   execution engine.
#
#   Benchmarks on realistic sparse single-cell data (30K genes x 50K
#   cells, 75M non-zeros):
#
#   | min_rows_per_group | File Size | Single Gene Query |
#   |--------------------|-----------|-------------------|
#   |    122,880 (60x)   |  286.2 MB |       0.014 sec   |
#   |    245,760 (120x)  |  237.4 MB |       0.008 sec   |
#   |    491,520 (240x)  |  208.7 MB |       0.004 sec   | <- chosen
#   |    983,040 (480x)  |  194.2 MB |       0.004 sec   |
#   |  1,966,080 (960x)  |  193.6 MB |       0.004 sec   |
#
#   491,520 (240 vectors) gives ~27% smaller files than DuckDB's default
#   and the fastest selective gene queries. See duckdb's
#   storage_info.hpp / vector_size.hpp.
#' @importFrom arrow write_dataset
#' @importFrom DuckDBDataFrame resolveParquetCompression
.writeParquetDataset <- function(lst, path, ...) {
    cmp <- resolveParquetCompression()
    args <- list(lst, path, format = "parquet",
                 compression = cmp[["compression"]],
                 compression_level = cmp[["compression_level"]],
                 partitioning = NULL,
                 min_rows_per_group = 491520L,
                 write_statistics = TRUE, ...)
    if (!"existing_data_behavior" %in% names(args)) {
        args$existing_data_behavior <- "error"
    }
    # Without this arrow splits the rows into row groups in the order that its
    # threads finish them, so two writes of the same array give different files,
    # the row groups overlap on both keys and nothing is skipped when the file is
    # read. In the order of the rows, the row groups are the sizes that are asked
    # for and they cover separate ranges of the sort key.
    if (!"preserve_order" %in% names(args) &&
        "preserve_order" %in% names(formals(write_dataset))) {
        args$preserve_order <- TRUE
    }
    do.call(write_dataset, args)
}
