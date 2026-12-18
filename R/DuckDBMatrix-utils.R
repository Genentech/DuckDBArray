#' DuckDBMatrix utility methods
#'
#' @description
#' Matrix multiplication methods for \linkS4class{DuckDBMatrix} objects.
#'
#' @section Matrix Multiplication Methods:
#' In the code snippets below, \code{x} is a DuckDBMatrix object and \code{y}
#' is an ordinary matrix or vector:
#' \describe{
#'   \item{\code{x \%*\% y}:}{
#'     Matrix multiplication via SQL aggregation.
#'   }
#'   \item{\code{crossprod(x, y)}:}{
#'     Cross-product, equivalent to \code{t(x) \%*\% y}.
#'   }
#'   \item{\code{tcrossprod(x, y)}:}{
#'     Transposed cross-product, equivalent to \code{x \%*\% t(y)}.
#'   }
#'   \item{\code{crossprod(x)}:}{
#'     Self cross-product via SQL self-join.
#'   }
#'   \item{\code{tcrossprod(x)}:}{
#'     Self transposed cross-product via SQL self-join.
#'   }
#' }
#'
#' @section Missing and non-finite values:
#' A cell that is not stored is a zero, and every operation gives what base R gives on
#' the dense matrix \code{as.matrix(x)}, as \pkg{SparseArray} and \code{DelayedMatrix} do.
#' That includes \code{0 * NA}, which is \code{NA}, and \code{0 * NaN}, \code{0 * Inf}
#' and \code{0 / 0}, which are \code{NaN}: a product with a vector that has such a value,
#' \code{crossprod()} and \code{tcrossprod()} of a matrix that stores one, and
#' \code{sweep()} with a \code{STATS} that has one (or a zero, for \code{"/"},
#' \code{"\%/\%"} and \code{"\%\%"}) give \code{NA} or \code{NaN} for the cells that
#' are not stored. When \code{NA} and \code{NaN} reach the same cell the result is
#' \code{NA}, which base R leaves to the platform. A call whose operand is finite is
#' computed as before. The result of a call that has to write cells that are not stored
#' is limited by \code{DuckDBArray.implicit_zero_limit} (see Options), with the error
#' class \code{duckdbarray_implicit_zero_too_large}. The check runs when the call is
#' made; R wraps an error raised while an argument of an S4 generic is evaluated, so
#' write \code{y <- crossprod(x)} and then \code{as.matrix(y)} to catch the class.
#' Dividing by an infinite number with \code{\%/\%} gives \code{0} where base R gives
#' \code{-1} for a negative divisor.
#'
#' After \code{x * Inf}, \code{x * NA} or \code{x + Inf} the cells that are not stored
#' are \code{Inf}, \code{NA} or \code{NaN}, and the statistics of the rows and columns
#' (\code{rowSums()}, \code{colMeans()}, \code{rowMins()}, \code{rowVars()}, and the
#' others) stop with the error class \code{duckdbarray_nonfinite_fill}; use
#' \code{as.matrix()} on a subset.
#'
#' @section Options:
#' \describe{
#'   \item{\code{DuckDBArray.implicit_zero_limit}:}{
#'     A single number, by default the limit on the values that can be collected into
#'     R (see \code{DuckDBDataFrame.max_values} below). The most cells that
#'     \code{sweep()}, \code{crossprod()} or \code{tcrossprod()} may write for cells that
#'     are not stored when they meet a value that is not finite or a zero divisor. A call
#'     over the limit stops with an error of class
#'     \code{duckdbarray_implicit_zero_too_large} before it runs.
#'   }
#'   \item{\code{DuckDBArray.gram_pair_limit}:}{
#'     A single number, default \code{5e8}. \code{crossprod(x)} and
#'     \code{tcrossprod(x)} of a DuckDBMatrix join the matrix with itself, which
#'     produces one row for each pair of entries that share a row (or column).
#'     A call whose number of pairs is above the limit is refused before it
#'     runs, because DuckDB would have to hold them in memory. Raise it with
#'     \code{options(DuckDBArray.gram_pair_limit = ...)} when the machine has
#'     room for them.
#'   }
#'   \item{\code{DuckDBDataFrame.max_values}:}{
#'     A single number, read from DuckDBDataFrame (see
#'     \code{\link[DuckDBDataFrame]{maxValues}} for its default). Turning a
#'     DuckDBArray into an ordinary array (\code{as.matrix(x)},
#'     \code{as.array(x)}) is refused when the array has more values than this,
#'     whatever it stores, since a dense array is as large as its shape. Subset
#'     the array, compute in DuckDB, or keep it sparse with
#'     \code{as(x, "dgCMatrix")}. Blocks of a block-wise computation are far
#'     below the limit and are not affected.
#'   }
#' }
#'
#' @return
#' Method return types are documented in the sections above.
#'
#' @author Patrick Aboyoun
#'
#' @seealso
#' \itemize{
#'   \item \code{\link{DuckDBMatrix-class}} for the main class
#'   \item \code{\link{DuckDBArray-utils}} for array utilities
#' }
#'
#' @aliases %*%,DuckDBMatrix,numeric-method
#' @aliases %*%,numeric,DuckDBMatrix-method
#' @aliases crossprod,DuckDBMatrix,missing-method
#' @aliases crossprod,DuckDBMatrix,numeric-method
#' @aliases crossprod,numeric,DuckDBMatrix-method
#' @aliases tcrossprod,DuckDBMatrix,missing-method
#' @aliases tcrossprod,DuckDBMatrix,numeric-method
#' @aliases tcrossprod,numeric,DuckDBMatrix-method
#'
#' @include DuckDBMatrix-class.R
#'
#' @keywords utilities methods
#'
#' @examples
#' state_df <- data.frame(
#'   index1 = rep(rownames(state.x77), times = ncol(state.x77)),
#'   index2 = rep(colnames(state.x77), each = nrow(state.x77)),
#'   value = as.vector(state.x77)
#' )
#' state_df <- subset(state_df, value != 0)
#' tf <- tempfile(fileext = ".parquet")
#' on.exit(unlink(tf))
#' arrow::write_parquet(state_df, tf)
#' pqmat <- DuckDBMatrix(tf, datacol = "value",
#'                       keycols = list(index1 = rownames(state.x77),
#'                                      index2 = colnames(state.x77)))
#' y <- rep(1, ncol(pqmat))
#' pqmat %*% y
#' dim(crossprod(pqmat))
#'
#' @name DuckDBMatrix-utils
NULL

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Helper functions for matrix-vector multiplication
###

.duckdb_matmult_tmp_counter <- local({
    i <- 0L
    function() {
        i <<- i + 1L
        sprintf("__duckdb_array_matmult_tmp_%d_%d__", Sys.getpid(), i)
    }
})

.MATMULT_INLINE_LIMIT <- 500L

.doubleAsText <- function(y) {
    out <- sprintf("%.17g", y)
    out[is.nan(y)] <- "NaN"
    out[y == Inf & !is.na(y)] <- "Infinity"
    out[y == -Inf & !is.na(y)] <- "-Infinity"
    out[is.na(y) & !is.nan(y)] <- NA_character_
    out
}

.matmultInlineTypes <- function(df) {
    key <- df[[1L]]
    key_type <- if (inherits(key, "integer64")) {
        NA_character_
    } else if (is.integer(key)) {
        "INTEGER"
    } else if (is.character(key)) {
        "VARCHAR"
    } else {
        NA_character_
    }
    if (is.na(key_type) || anyNA(key) || !is.double(df[["y_value"]])) {
        return(NULL)
    }
    setNames(c(key_type, "DOUBLE"), c(names(df)[1L], "y_value"))
}

#' @importFrom dplyr copy_to
#' @importFrom dbplyr copy_inline remote_con
.duckdb_matmult_copy <- function(conn, df) {
    types <- if (nrow(df) <= .MATMULT_INLINE_LIMIT) .matmultInlineTypes(df)
    if (!is.null(types)) {
        df <- data.frame(df[[1L]], .doubleAsText(df[["y_value"]]),
                         stringsAsFactors = FALSE)
        names(df) <- names(types)
        return(copy_inline(remote_con(conn), df, types = types))
    }
    # This temp table is joined exactly once and then discarded, so ANALYZE
    # (gathering statistics to inform the query planner on future reuse) and
    # wrapping the copy in its own transaction buy nothing here; both are
    # plain pass-through arguments copy_to()/db_copy_to.DBIConnection()
    # already accept, not a new dependency.
    copy_to(remote_con(conn), df, name = .duckdb_matmult_tmp_counter(),
            temporary = TRUE, overwrite = TRUE,
            analyze = FALSE, in_transaction = FALSE)
}

#' @importFrom DuckDBDataFrame maxValues
.implicitZeroLimit <- function() {
    limit <- getOption("DuckDBArray.implicit_zero_limit")
    if (is.null(limit)) {
        return(maxValues())
    }
    if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) || limit < 0) {
        stop("option 'DuckDBArray.implicit_zero_limit' must be a single non-negative number",
             call. = FALSE)
    }
    limit
}

.checkImplicitZeroSize <- function(n_cells, what) {
    limit <- .implicitZeroLimit()
    n_cells <- as.numeric(n_cells)
    if (n_cells > limit) {
        stop(structure(
            class = c("duckdbarray_implicit_zero_too_large", "duckdbarray_too_large",
                      "duckdbdataframe_too_large", "duckdbdataframe_error",
                      "error", "condition"),
            list(message = sprintf(
                paste0("%s meets values that are not finite, or a zero divisor, and the result ",
                       "has to hold up to %s cells that the array does not store, over the ",
                       "limit of %s. Remove or replace those values, subset the array, or ",
                       "raise the limit with options(DuckDBArray.implicit_zero_limit = ...)."),
                what,
                format(n_cells, big.mark = ",", scientific = FALSE),
                format(limit, big.mark = ",", scientific = FALSE)),
                call = NULL)))
    }
    invisible(n_cells)
}

.zeroTimesClass <- function(y) {
    na <- is.na(y) & !is.nan(y)
    bad <- is.nan(y) | is.infinite(y)
    list(na = na, bad = bad, any = any(na | bad))
}

.copyTempFrame <- function(conn, df) {
    copy_to(remote_con(conn), df, name = .duckdb_matmult_tmp_counter(),
            temporary = TRUE, overwrite = TRUE,
            analyze = FALSE, in_transaction = FALSE)
}

.applyImplicitZeroCorrection <- function(agg, group_key, group_keycol,
                                         datacol_name, n_na, n_bad, const_name) {
    rows <- as.data.frame(setNames(list(unname(group_keycol)), group_key),
                          stringsAsFactors = FALSE)
    row_tbl <- .copyTempFrame(agg, rows)
    con <- remote_con(agg)
    qv <- as.character(dbQuoteIdentifier(con, datacol_name))
    qna <- as.character(dbQuoteIdentifier(con, "__hit_na"))
    qbad <- as.character(dbQuoteIdentifier(con, "__hit_bad"))
    case_sql <- paste0(
        "CASE WHEN ", qna, " IS NULL THEN ",
            "CASE WHEN ", n_na, " > 0 THEN NULL ",
                 "WHEN ", n_bad, " > 0 THEN CAST('NaN' AS DOUBLE) ELSE 0 END ",
        "WHEN ", qna, " < ", n_na, " THEN NULL ",
        "WHEN ", qbad, " < ", n_bad, " THEN ",
            "CASE WHEN ", qv, " IS NULL THEN NULL ELSE CAST('NaN' AS DOUBLE) END ",
        "ELSE ", qv, " END")
    keep_sql <- paste0("(", qv, " IS NULL OR isnan(", qv, ") OR ", qv, " <> 0)")
    corrected <- row_tbl |>
        left_join(agg, by = group_key) |>
        mutate(!!!setNames(list(dplyr::sql(case_sql), 1L), c(datacol_name, const_name))) |>
        filter(dplyr::sql(keep_sql))
    select(corrected, all_of(c(group_key, datacol_name, const_name)))
}

.poisonHits <- function(flag) {
    call("sum", call("as.integer", call("==", as.name("__poison"), flag)), na.rm = TRUE)
}

.get_matrix_keycols <- function(table) {
    keycols <- table@keycols
    lens <- lengths(keycols)
    dim_idx <- which(lens > 1L)
    if (length(dim_idx) != 2L) {
        stop("DuckDBMatrix must have exactly 2 dimensions with length > 1")
    }
    list(row_key = names(keycols)[dim_idx[1L]],
         col_key = names(keycols)[dim_idx[2L]],
         row_keycol = keycols[[dim_idx[1L]]],
         col_keycol = keycols[[dim_idx[2L]]])
}

.asDouble <- function(x) call("as.double", x)

.sumProduct <- function(product) {
    .na_rm_guard(call("sum", product, na.rm = TRUE), product, na.rm = FALSE)
}

#' @importFrom dplyr group_by left_join mutate summarize
#' @importFrom stats setNames
#' @importFrom DuckDBDataFrame dimtbls tblconn
.matmult_DuckDBMatrix_vector <- function(x, y) {
    if (x@seed@fill != 0) {
        stop("must be a zero-filled array")
    }
    table <- x@seed@table
    keys <- .get_matrix_keycols(table)
    row_key <- keys$row_key
    col_key <- keys$col_key
    row_keycol <- keys$row_keycol
    col_keycol <- keys$col_keycol
    datacol <- table@datacols[[1L]]
    datacol_name <- names(table@datacols)
    if (length(y) != length(col_keycol)) {
        stop("non-conformable arguments: ncol(x) = ", length(col_keycol),
             ", length(y) = ", length(y))
    }
    y_num <- as.numeric(y)
    cls <- .zeroTimesClass(y_num)
    y_df <- data.frame(col_idx = unname(col_keycol), y_value = y_num,
                       stringsAsFactors = FALSE)
    names(y_df)[1L] <- col_key
    conn <- tblconn(table, select = FALSE)
    product_expr <- call("*", .asDouble(call("(", datacol)), as.name("y_value"))
    sum_expr <- .sumProduct(product_expr)
    if (!cls$any) {
        y_tbl <- .duckdb_matmult_copy(conn, y_df)
        aggr <- setNames(list(sum_expr), datacol_name)
        result_conn <- conn |>
            left_join(y_tbl, by = col_key) |>
            group_by(!!as.name(row_key)) |>
            summarize(!!!aggr, .groups = "drop") |>
            mutate(`__col__` = 1L)
    } else {
        poison <- rep.int(0L, length(y_num))
        poison[cls$na] <- 1L
        poison[cls$bad] <- 2L
        y_df[["__poison"]] <- poison
        y_tbl <- .copyTempFrame(conn, y_df)
        aggr <- setNames(list(sum_expr, .poisonHits(1L), .poisonHits(2L)),
                         c(datacol_name, "__hit_na", "__hit_bad"))
        agg <- conn |>
            left_join(y_tbl, by = col_key) |>
            group_by(!!as.name(row_key)) |>
            summarize(!!!aggr, .groups = "drop")
        result_conn <- .applyImplicitZeroCorrection(
            agg, row_key, row_keycol, datacol_name,
            sum(cls$na), sum(cls$bad), "__col__")
    }
    # Build keycols for result matrix (n x 1)
    rn <- names(row_keycol)
    result_keycols <- setNames(
        list(setNames(row_keycol, rn), setNames(1L, NULL)),
        c(row_key, "__col__")
    )
    # Propagate row dimtbl from input
    input_dimtbls <- dimtbls(table, drop = FALSE)
    result_dimtbls <- input_dimtbls[["dimtbls"]][names(input_dimtbls[["dimtbls"]]) == row_key]
    # Update underlying table and x
    datacols <- as.expression(setNames(list(as.name(datacol_name)), datacol_name))
    table <- replaceSlots(table, conn = result_conn, datacols = datacols,
                          keycols = result_keycols, dimtbls = result_dimtbls,
                          check = FALSE)
    x@seed@table <- table
    x
}

#' @importFrom dplyr group_by left_join mutate summarize
#' @importFrom stats setNames
#' @importFrom DuckDBDataFrame dimtbls tblconn
.matmult_vector_DuckDBMatrix <- function(y, x) {
    if (x@seed@fill != 0) {
        stop("must be a zero-filled array")
    }
    table <- x@seed@table
    keys <- .get_matrix_keycols(table)
    row_key <- keys$row_key
    col_key <- keys$col_key
    row_keycol <- keys$row_keycol
    col_keycol <- keys$col_keycol
    datacol <- table@datacols[[1L]]
    datacol_name <- names(table@datacols)
    if (length(y) != length(row_keycol)) {
        stop("non-conformable arguments: length(y) = ", length(y),
             ", nrow(x) = ", length(row_keycol))
    }
    y_num <- as.numeric(y)
    cls <- .zeroTimesClass(y_num)
    y_df <- data.frame(row_idx = unname(row_keycol), y_value = y_num,
                       stringsAsFactors = FALSE)
    names(y_df)[1L] <- row_key
    conn <- tblconn(table, select = FALSE)
    product_expr <- call("*", as.name("y_value"), .asDouble(call("(", datacol)))
    sum_expr <- .sumProduct(product_expr)
    if (!cls$any) {
        y_tbl <- .duckdb_matmult_copy(conn, y_df)
        aggr <- setNames(list(sum_expr), datacol_name)
        result_conn <- conn |>
            left_join(y_tbl, by = row_key) |>
            group_by(!!as.name(col_key)) |>
            summarize(!!!aggr, .groups = "drop") |>
            mutate(`__row__` = 1L)
    } else {
        poison <- rep.int(0L, length(y_num))
        poison[cls$na] <- 1L
        poison[cls$bad] <- 2L
        y_df[["__poison"]] <- poison
        y_tbl <- .copyTempFrame(conn, y_df)
        aggr <- setNames(list(sum_expr, .poisonHits(1L), .poisonHits(2L)),
                         c(datacol_name, "__hit_na", "__hit_bad"))
        agg <- conn |>
            left_join(y_tbl, by = row_key) |>
            group_by(!!as.name(col_key)) |>
            summarize(!!!aggr, .groups = "drop")
        result_conn <- .applyImplicitZeroCorrection(
            agg, col_key, col_keycol, datacol_name,
            sum(cls$na), sum(cls$bad), "__row__")
    }
    # Build keycols for result matrix (1 x m)
    cn <- names(col_keycol)
    result_keycols <- setNames(
        list(setNames(1L, NULL), setNames(col_keycol, cn)),
        c("__row__", col_key)
    )
    # Propagate col dimtbl from input
    input_dimtbls <- dimtbls(table, drop = FALSE)
    result_dimtbls <- input_dimtbls[["dimtbls"]][names(input_dimtbls[["dimtbls"]]) == col_key]
    # Update underlying table and x
    datacols <- as.expression(setNames(list(as.name(datacol_name)), datacol_name))
    table <- replaceSlots(table, conn = result_conn, datacols = datacols,
                          keycols = result_keycols, dimtbls = result_dimtbls,
                          check = FALSE)
    x@seed@table <- table
    x
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### Helper functions for self-crossproducts via SQL self-join
###

# The Gram matrix G[a, b] = sum over k of x[k, a] * x[k, b] is symmetric, so the
# self-join keeps the pairs a <= b only, which is half of them, and the other
# half is the mirror of the first. The aggregate is a materialized CTE because
# it is read twice and would otherwise be computed twice.
#
#' @importFrom DBI dbQuoteIdentifier
#' @importFrom dbplyr remote_con sql_render
#' @importFrom dplyr filter group_by inner_join select summarize tbl
.gramSelfJoin <- function(conn, join_key, free_key, a_name, b_name, datacol_name) {
    select_a <- setNames(lapply(c(join_key, free_key, datacol_name), as.name),
                         c(join_key, a_name, "value_a"))
    select_b <- setNames(lapply(c(join_key, free_key, datacol_name), as.name),
                         c(join_key, b_name, "value_b"))
    conn_a <- select(conn, !!!select_a)
    conn_b <- select(conn, !!!select_b)
    aggr <- setNames(list(.sumProduct(call("*", .asDouble(as.name("value_a")),
                                           .asDouble(as.name("value_b"))))),
                     datacol_name)
    upper <- conn_a |>
        inner_join(conn_b, by = join_key) |>
        filter(!!call("<=", as.name(a_name), as.name(b_name))) |>
        group_by(!!as.name(a_name), !!as.name(b_name)) |>
        summarize(!!!aggr, .groups = "drop")
    con <- remote_con(conn)
    qa <- dbQuoteIdentifier(con, a_name)
    qb <- dbQuoteIdentifier(con, b_name)
    qv <- dbQuoteIdentifier(con, datacol_name)
    text <- sprintf(paste0("WITH __gram_upper AS MATERIALIZED (%s) ",
                           "SELECT %s, %s, %s FROM __gram_upper UNION ALL ",
                           "SELECT %s AS %s, %s AS %s, %s FROM __gram_upper WHERE %s <> %s"),
                    sql_render(upper), qa, qb, qv, qb, qa, qa, qb, qv, qa, qb)
    tbl(con, dplyr::sql(text))
}

.gramNonfiniteCount <- function(src, datacol_name, is_double) {
    quoted <- as.character(dbQuoteIdentifier(remote_con(src), datacol_name))
    proj <- if (is_double) paste0(quoted, " + 0 * random()") else quoted
    where <- if (is_double) "isnan(v) OR isinf(v) OR v IS NULL" else "v IS NULL"
    sql <- paste0("SELECT count(*) AS n FROM (SELECT ", proj, " AS v FROM (",
                  sql_render(src), ") AS __s) AS __t WHERE ", where)
    as.numeric(dbGetQuery(remote_con(src), sql)$n)
}

.correctGramImplicitZeros <- function(gram, src, group_key, free_key, free_keycol,
                                      a_name, b_name, datacol_name, is_double) {
    con <- remote_con(src)
    q <- function(name) as.character(dbQuoteIdentifier(con, name))
    qg <- q(group_key)
    qf <- q(free_key)
    qv <- q(datacol_name)
    qa <- q(a_name)
    qb <- q(b_name)
    where <- if (is_double) "isnan(__v) OR isinf(__v) OR __v IS NULL" else "__v IS NULL"
    keys <- as.data.frame(setNames(list(unname(free_keycol)), free_key),
                          stringsAsFactors = FALSE)
    key_sql <- sql_render(.copyTempFrame(src, keys))
    proj <- if (is_double) paste0(qv, " + 0 * random()") else qv
    contam_sql <- paste0(
        "WITH __src AS MATERIALIZED (SELECT ", qg, " AS __g, ", qf, " AS __f, ", proj, " AS __v, ",
        "row_number() OVER () AS __n FROM (", sql_render(src), ") AS __raw), ",
        "__poison AS (SELECT __g, __f AS __a, __v FROM __src WHERE ", where, "), ",
        "__stored AS (SELECT __g, __f FROM __src), ",
        "__dir AS (SELECT p.__a AS __a, c.", qf, " AS __b, bool_or(p.__v IS NULL) AS __has_na ",
        "FROM __poison p CROSS JOIN (", key_sql, ") c ",
        "LEFT JOIN __stored s ON s.__g = p.__g AND s.__f = c.", qf, " ",
        "WHERE s.__f IS NULL GROUP BY p.__a, c.", qf, ") ",
        "SELECT __a AS ", qa, ", __b AS ", qb, ", bool_or(__has_na) AS __has_na FROM (",
        "SELECT __a, __b, __has_na FROM __dir ",
        "UNION ALL SELECT __b, __a, __has_na FROM __dir) __u GROUP BY __a, __b")
    paste0(
        "SELECT COALESCE(__g.", qa, ", __c.", qa, ") AS ", qa, ", ",
        "COALESCE(__g.", qb, ", __c.", qb, ") AS ", qb, ", ",
        "CASE WHEN __c.__has_na THEN NULL ",
        "WHEN __c.__has_na IS FALSE AND __g.", qv, " IS NULL AND __g.", qa, " IS NOT NULL THEN NULL ",
        "WHEN __c.__has_na IS FALSE THEN CAST('NaN' AS DOUBLE) ",
        "ELSE __g.", qv, " END AS ", qv, " ",
        "FROM (", sql_render(gram), ") AS __g FULL OUTER JOIN (", contam_sql, ") AS __c ",
        "ON __g.", qa, " = __c.", qa, " AND __g.", qb, " = __c.", qb)
}

.finishGram <- function(gram, src, table, group_key, free_key, free_keycol,
                        a_name, b_name, datacol_name) {
    is_double <- identical(coltypes(table)[[datacol_name]], "double")
    n_bad <- .gramNonfiniteCount(src, datacol_name, is_double)
    if (n_bad == 0) {
        return(gram)
    }
    .checkImplicitZeroSize(2 * n_bad * length(free_keycol), "crossprod() or tcrossprod()")
    text <- .correctGramImplicitZeros(gram, src, group_key, free_key, free_keycol,
                                      a_name, b_name, datacol_name, is_double)
    tbl(remote_con(src), dplyr::sql(text))
}

# Rough ceiling on the intermediate a Gram (cross-product) self-join builds,
# in row-pairs. A crossprod / tcrossprod self-join emits ~nnz^2 / contracted_dim
# co-occurrence pairs before the GROUP BY can reduce them.
.GRAM_PAIR_LIMIT <- 5e8

# Trip a clear error BEFORE a Gram self-join OOMs.
#
# x's shape (prod(dim(x))) is always a valid, zero-query upper bound on its
# true nonzero count, since nzcount(x@seed) <= prod(dim(x)) always holds. If
# that shape bound alone already proves the self-join is within budget, skip
# the real nzcount(x@seed) query entirely. This matters because x can itself
# be the lazy, uncollected result of a prior crossprod()/tcrossprod() call
# (these deliberately return a still-lazy DuckDBMatrix); nzcount() on such an
# x would otherwise re-execute that entire upstream join + GROUP BY, embedded
# as a subquery, just to answer a count, e.g.
# G <- tcrossprod(pqmat); tcrossprod(G) would run pqmat's self-join twice.
# Only pay for the real nzcount() query when the cheap shape bound alone
# cannot already prove the operation is safe.
.check_gram_size <- function(x, contracted_dim, op) {
    limit <- getOption("DuckDBArray.gram_pair_limit", .GRAM_PAIR_LIMIT)
    shape_bound <- prod(as.numeric(dim(x)))
    shape_est_pairs <- (shape_bound * shape_bound) / max(as.numeric(contracted_dim), 1)
    if (shape_est_pairs <= limit) {
        return(invisible(NULL))
    }
    nnz <- as.numeric(nzcount(x@seed))
    est_pairs <- (nnz * nnz) / max(as.numeric(contracted_dim), 1)
    if (est_pairs > limit) {
        stop(sprintf(
            "%s would build ~%.1e self-join pairs (nnz=%s, contracted dim=%s), over the %.0e safeguard -- ",
            op, est_pairs,
            format(nnz, big.mark = ",", scientific = FALSE, trim = TRUE),
            format(contracted_dim, big.mark = ",", scientific = FALSE,
                   trim = TRUE),
            limit),
            "this self-join does not scale yet (blocked crossprod is future work). Subset the matrix (e.g. to ",
            "highly variable genes) first, or materialize with as.matrix() and use base R. The number of pairs ",
            "is an estimate that does not know how few groups they fall into, so if the machine has room for the ",
            "result, raise options(DuckDBArray.gram_pair_limit = ...) to run it.",
            call. = FALSE)
    }
    invisible(NULL)
}

#' @importFrom dplyr group_by inner_join select summarize
#' @importFrom stats setNames
#' @importFrom DuckDBDataFrame dimtbls tblconn
.tcrossprod_self_DuckDBMatrix <- function(x) {
    if (x@seed@fill != 0) {
        stop("must be a zero-filled array")
    }
    .check_gram_size(x, ncol(x), "tcrossprod")
    table <- x@seed@table
    keys <- .get_matrix_keycols(table)
    row_key <- keys$row_key
    col_key <- keys$col_key
    row_keycol <- keys$row_keycol
    datacol_name <- names(table@datacols)
    conn <- tblconn(table)
    a_row <- paste0(row_key, "_a")
    b_row <- paste0(row_key, "_b")
    result_conn <- .finishGram(
        .gramSelfJoin(conn, col_key, row_key, a_row, b_row, datacol_name),
        conn, table, col_key, row_key, row_keycol, a_row, b_row, datacol_name)
    # Build keycols for the result matrix (n x n where n = nrow(x))
    rn <- names(row_keycol)
    result_keycols <- setNames(
        list(setNames(row_keycol, rn), setNames(row_keycol, rn)),
        c(a_row, b_row)
    )
    # Propagate row dimtbl from input for both dimensions
    input_dimtbls <- dimtbls(table, drop = FALSE)
    row_dimtbl <- input_dimtbls[["dimtbls"]][names(input_dimtbls[["dimtbls"]]) == row_key]
    if (length(row_dimtbl) > 0L) {
        result_dimtbls <- setNames(c(row_dimtbl, row_dimtbl), c(a_row, b_row))
    } else {
        result_dimtbls <- NULL
    }
    # Update underlying table and x
    datacols <- as.expression(setNames(list(as.name(datacol_name)), datacol_name))
    table <- replaceSlots(table, conn = result_conn, datacols = datacols,
                          keycols = result_keycols, dimtbls = result_dimtbls,
                          check = FALSE)
    x@seed@table <- table
    x
}

#' @importFrom dplyr group_by inner_join select summarize
#' @importFrom stats setNames
#' @importFrom DuckDBDataFrame dimtbls tblconn
.crossprod_self_DuckDBMatrix <- function(x) {
    if (x@seed@fill != 0) {
        stop("must be a zero-filled array")
    }
    .check_gram_size(x, nrow(x), "crossprod")
    table <- x@seed@table
    keys <- .get_matrix_keycols(table)
    row_key <- keys$row_key
    col_key <- keys$col_key
    col_keycol <- keys$col_keycol
    datacol_name <- names(table@datacols)
    conn <- tblconn(table)
    a_col <- paste0(col_key, "_a")
    b_col <- paste0(col_key, "_b")
    result_conn <- .finishGram(
        .gramSelfJoin(conn, row_key, col_key, a_col, b_col, datacol_name),
        conn, table, row_key, col_key, col_keycol, a_col, b_col, datacol_name)
    # Build keycols for the result matrix (n x n where n = ncol(x))
    cn <- names(col_keycol)
    result_keycols <- setNames(
        list(setNames(col_keycol, cn), setNames(col_keycol, cn)),
        c(a_col, b_col)
    )
    # Propagate col dimtbl from input for both dimensions
    input_dimtbls <- dimtbls(table, drop = FALSE)
    col_dimtbl <- input_dimtbls[["dimtbls"]][names(input_dimtbls[["dimtbls"]]) == col_key]
    if (length(col_dimtbl) > 0L) {
        result_dimtbls <- setNames(c(col_dimtbl, col_dimtbl), c(a_col, b_col))
    } else {
        result_dimtbls <- NULL
    }
    # Update underlying table and x
    datacols <- as.expression(setNames(list(as.name(datacol_name)), datacol_name))
    table <- replaceSlots(table, conn = result_conn, datacols = datacols,
                          keycols = result_keycols, dimtbls = result_dimtbls,
                          check = FALSE)
    x@seed@table <- table
    x
}

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### %*% methods
###

#' @export
setMethod("%*%", c("DuckDBMatrix", "numeric"), function(x, y) {
    if (is.matrix(y)) {
        if (ncol(y) == 1L) {
            .matmult_DuckDBMatrix_vector(x, as.vector(y))
        } else {
            callNextMethod()
        }
    } else {
        .matmult_DuckDBMatrix_vector(x, y)
    }
})

#' @export
setMethod("%*%", c("numeric", "DuckDBMatrix"), function(x, y) {
    if (is.matrix(x)) {
        if (nrow(x) == 1L) {
            .matmult_vector_DuckDBMatrix(as.vector(x), y)
        } else {
            callNextMethod()
        }
    } else {
        .matmult_vector_DuckDBMatrix(x, y)
    }
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### crossprod methods
###

#' @export
#' @importFrom Matrix crossprod
setMethod("crossprod", c("DuckDBMatrix", "missing"), function(x, y = NULL) {
    .crossprod_self_DuckDBMatrix(x)
})

#' @export
#' @importFrom Matrix crossprod
setMethod("crossprod", c("DuckDBMatrix", "numeric"), function(x, y = NULL) {
    if (is.null(y)) {
        .crossprod_self_DuckDBMatrix(x)
    } else if (is.matrix(y)) {
        if (ncol(y) == 1L) {
            t(.matmult_vector_DuckDBMatrix(as.vector(y), x))
        } else {
            callNextMethod()
        }
    } else {
        t(.matmult_vector_DuckDBMatrix(y, x))
    }
})

#' @export
#' @importFrom Matrix crossprod
setMethod("crossprod", c("numeric", "DuckDBMatrix"), function(x, y = NULL) {
    if (is.null(y)) {
        callNextMethod()
    } else if (is.matrix(x)) {
        if (nrow(x) == 1L) {
            .matmult_DuckDBMatrix_vector(y, as.vector(x))
        } else {
            callNextMethod()
        }
    } else {
        .matmult_vector_DuckDBMatrix(x, y)
    }
})

### - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
### tcrossprod methods
###

#' @export
#' @importFrom Matrix tcrossprod
setMethod("tcrossprod", c("DuckDBMatrix", "missing"), function(x, y = NULL) {
    .tcrossprod_self_DuckDBMatrix(x)
})

#' @export
#' @importFrom Matrix tcrossprod
setMethod("tcrossprod", c("DuckDBMatrix", "numeric"), function(x, y = NULL) {
    if (is.null(y)) {
        .tcrossprod_self_DuckDBMatrix(x)
    } else if (is.matrix(y)) {
        if (nrow(y) == 1L) {
            .matmult_DuckDBMatrix_vector(x, as.vector(y))
        } else {
            callNextMethod()
        }
    } else {
        .matmult_DuckDBMatrix_vector(x, y)
    }
})

#' @export
#' @importFrom Matrix tcrossprod
setMethod("tcrossprod", c("numeric", "DuckDBMatrix"), function(x, y = NULL) {
    if (is.null(y)) {
        callNextMethod()
    } else if (is.matrix(x)) {
        callNextMethod()
    } else {
        if (nrow(y) == 1L) {
            outer(x, as.vector(y))
        } else {
            callNextMethod()
        }
    }
})
