# A cell that is not stored is a zero, and the dense contract holds: every
# operation gives what base R gives on the dense matrix, including 0 * NA,
# 0 * NaN, 0 * Inf and 0 / 0. Random small matrices with stored NA, NaN, Inf,
# -Inf and explicit zeros are compared with base R, for double and integer
# data, written by arrow and by DuckDB (their column statistics differ).

.oz_values <- function(n, kind) {
    if (kind == "int") return(sample(-3:5, n, TRUE))
    v <- round(rnorm(n), 2)
    if (kind == "bad") {
        b <- runif(n)
        v[b < .10] <- NA
        v[b >= .10 & b < .18] <- NaN
        v[b >= .18 & b < .26] <- Inf
        v[b >= .26 & b < .32] <- -Inf
        v[b >= .32 & b < .38] <- 0
    }
    v
}

.oz_operand <- function(n, mode) {
    y <- round(rnorm(n), 2)
    b <- runif(n)
    switch(mode,
           finite = y,
           zero = replace(y, sample(n, 1L), 0),
           bad = { y[b < .15] <- NA; y[b >= .15 & b < .25] <- NaN
                   y[b >= .25 & b < .35] <- Inf; y[b >= .35 & b < .42] <- -Inf; y },
           one = replace(y, sample(n, 1L), sample(c(NA, NaN, Inf, -Inf), 1L)))
}

# write the stored cells (zeros that are stored stay) with arrow or with DuckDB
.oz_store <- function(dense, writer) {
    idx <- which(dense != 0 | is.na(dense))
    df <- data.frame(i = rownames(dense)[row(dense)[idx]],
                     j = colnames(dense)[col(dense)[idx]],
                     value = dense[idx], stringsAsFactors = FALSE)
    path <- tempfile(fileext = ".parquet")
    if (writer == "arrow") {
        arrow::write_parquet(df, path)
    } else {
        con <- acquireDuckDBConn()
        nm <- paste0("oz_", as.hexmode(sample.int(1e9, 1L)))
        duckdb::duckdb_register(con, nm, df)
        on.exit(duckdb::duckdb_unregister(con, nm), add = TRUE)
        DBI::dbExecute(con, sprintf("COPY %s TO '%s' (FORMAT parquet)", nm, path))
    }
    path
}

# 0 same; 1 same up to the NA/NaN label; 2 different (value, Inf sign, missingness)
.oz_class <- function(got, want, tol = 1e-9) {
    got <- as.numeric(got); want <- as.numeric(want)
    if (length(got) != length(want) || !identical(is.na(got), is.na(want))) return(2L)
    f <- !is.na(got); g <- got[f]; w <- want[f]
    inf <- is.infinite(g) | is.infinite(w)
    if (any(inf & !(is.infinite(g) & is.infinite(w) & sign(g) == sign(w)))) return(2L)
    if (!all(inf | abs(g - w) <= tol * pmax(1, abs(w)))) return(2L)
    if (!identical(is.nan(got), is.nan(want))) 1L else 0L
}

.oz_ops <- function(x, d, yc, yr, s) {
    r <- function(f) function(...) as.numeric(f(...))
    list(
        "x %*% y"          = list(function() x %*% yc, function() d %*% yc),
        "y %*% x"          = list(function() yr %*% x, function() yr %*% d),
        "crossprod(x)"     = list(function() crossprod(x), function() crossprod(d)),
        "tcrossprod(x)"    = list(function() tcrossprod(x), function() tcrossprod(d)),
        "crossprod(x, y)"  = list(function() crossprod(x, yr), function() crossprod(d, yr)),
        "tcrossprod(x, y)" = list(function() tcrossprod(x, yc), function() d %*% yc),
        "sweep 1 *"        = list(function() sweep(x, 1L, yr, "*"), function() sweep(d, 1L, yr, "*")),
        "sweep 2 *"        = list(function() sweep(x, 2L, yc, "*"), function() sweep(d, 2L, yc, "*")),
        "sweep 1 /"        = list(function() sweep(x, 1L, yr, "/"), function() sweep(d, 1L, yr, "/")),
        "sweep 2 /"        = list(function() sweep(x, 2L, yc, "/"), function() sweep(d, 2L, yc, "/")),
        "x * s"            = list(function() x * s, function() d * s),
        "x / s"            = list(function() x / s, function() d / s),
        "x + s"            = list(function() x + s, function() d + s),
        "x ^ s"            = list(function() x ^ s, function() d ^ s),
        "log(x, 3)"        = list(function() log(x, 3), function() suppressWarnings(log(d, 3))),
        "x * yr"           = list(function() x * yr, function() d * yr),
        "rowSums"          = list(function() rowSums(x), function() rowSums(d)),
        "colSums"          = list(function() colSums(x), function() colSums(d)),
        "rowMeans"         = list(function() rowMeans(x), function() rowMeans(d)),
        "colMeans"         = list(function() colMeans(x), function() colMeans(d)),
        "rowVars"          = list(function() MatrixGenerics::rowVars(x), function() matrixStats::rowVars(d)),
        "colVars"          = list(function() MatrixGenerics::colVars(x), function() matrixStats::colVars(d)),
        "rowSds"           = list(function() MatrixGenerics::rowSds(x), function() matrixStats::rowSds(d)),
        "colSds"           = list(function() MatrixGenerics::colSds(x), function() matrixStats::colSds(d)),
        "rowMaxs"          = list(function() MatrixGenerics::rowMaxs(x), function() matrixStats::rowMaxs(d)),
        "colMins"          = list(function() MatrixGenerics::colMins(x), function() matrixStats::colMins(d)),
        "sum"              = list(function() sum(x), function() sum(d)))
}

test_that("every operation of the seam matches base R on the dense matrix", {
    set.seed(20261217)
    bad <- list()
    ncase <- as.integer(Sys.getenv("DDA_ORACLE_CASES", "12"))
    for (k in seq_len(ncase)) {
        nr <- sample(2:7, 1L); nc <- sample(2:7, 1L)
        kind <- c("fin", "bad", "int", "bad")[(k - 1L) %% 4L + 1L]
        writer <- c("arrow", "duckdb")[(k - 1L) %/% 4L %% 2L + 1L]
        dense <- matrix(0, nr, nc, dimnames = list(paste0("r", seq_len(nr)), paste0("c", seq_len(nc))))
        pos <- which(runif(nr * nc) < sample(c(.2, .4, .7), 1L))
        if (!length(pos)) pos <- sample(nr * nc, 1L)
        dense[pos] <- .oz_values(length(pos), kind)
        if (kind == "int") storage.mode(dense) <- "integer"
        path <- .oz_store(dense, writer)
        x <- DuckDBMatrix(path, datacol = "value",
                          keycols = list(i = rownames(dense), j = colnames(dense)))
        mode <- sample(c("finite", "zero", "bad", "one"), 1L)
        yc <- .oz_operand(nc, mode); yr <- .oz_operand(nr, mode)
        s <- sample(list(Inf, -Inf, NA_real_, NaN, 0, 2), 1L)[[1L]]
        # labels are compared only when NA and NaN/Inf do not meet in the case
        miss <- c(dense[dense != 0 | is.na(dense)], yc, yr, s)
        mixed <- any(is.na(miss) & !is.nan(miss)) && any(is.nan(miss) | is.infinite(miss))
        for (nm in names(ops <- .oz_ops(x, dense, yc, yr, s))) {
            want <- ops[[nm]][[2L]]()
            got <- tryCatch(ops[[nm]][[1L]](), error = function(e) e)
            cl <- if (inherits(got, "error")) 3L else .oz_class(as.matrix(got), want)
            if (cl >= 2L || (cl == 1L && !mixed))
                bad[[length(bad) + 1L]] <- sprintf("case %d (%s, %s, y %s): %s%s", k, kind, writer, mode, nm,
                                                   if (cl == 3L) paste(": ", conditionMessage(got)) else "")
        }
        unlink(path)
    }
    expect_identical(unique(bad), list(), info = paste(unlist(bad), collapse = "\n"))
})

# The specific cases behind the oracle, written out.

.oz_matrix <- function(df, i = c("r1", "r2"), j = c("c1", "c2", "c3")) {
    path <- tempfile(fileext = ".parquet")
    arrow::write_parquet(df, path)
    list(path = path,
         x = DuckDBMatrix(path, datacol = "value", keycols = list(i = i, j = j)))
}

test_that("sweep writes the cells that a zero size factor or a non-finite statistic turn non-zero", {
    m <- .oz_matrix(data.frame(i = c("r1", "r2", "r2"), j = c("c1", "c1", "c3"),
                               value = c(4, 6, 9)))
    on.exit(unlink(m$path), add = TRUE)
    d <- as.matrix(m$x)
    # base R defines %/% and %% by an infinite divisor in its own way (9 %/% -Inf is -1),
    # which is a different question from the one about the zeros that are not stored
    for (op in c("/", "*", "%/%", "%%")) {
        for (stats in Filter(Negate(is.null), list(
                 c(2, 0, 3), c(1, Inf, NA), c(NaN, 2, 3), c(2, 1, 3),
                 if (op %in% c("/", "*")) c(NaN, 2, -Inf)))) {
            expect_equal(unname(as.matrix(sweep(m$x, 2L, stats, op))),
                         unname(sweep(d, 2L, stats, op)), info = paste(op, paste(stats, collapse = " ")))
        }
    }
    expect_equal(unname(as.matrix(sweep(m$x, 1L, c(0, 5), "/"))), unname(sweep(d, 1L, c(0, 5), "/")))
    # finite statistics that leave every zero at zero take the sparse path
    expect_true(is_sparse(sweep(m$x, 2L, c(2, 1, 3), "/")))
})

test_that("sweep and crossprod stop with a classed error above the limit for the cells they would write", {
    m <- .oz_matrix(data.frame(i = c("r1", "r2"), j = c("c1", "c3"), value = c(NaN, 2)))
    on.exit(unlink(m$path), add = TRUE)
    old <- options(DuckDBArray.implicit_zero_limit = 1)
    on.exit(options(old), add = TRUE)
    expect_error(sweep(m$x, 2L, c(1, Inf, 2), "*"), class = "duckdbarray_implicit_zero_too_large")
    expect_error(sweep(m$x, 2L, c(1, Inf, 2), "*"), class = "duckdbarray_too_large")
    expect_error(crossprod(m$x), class = "duckdbarray_implicit_zero_too_large")
    expect_error(tcrossprod(m$x), class = "duckdbarray_implicit_zero_too_large")
    # a finite operand is not held to it
    expect_no_error(as.matrix(sweep(m$x, 2L, c(1, 3, 2), "*")))
    options(DuckDBArray.implicit_zero_limit = 1e6)
    expect_equal(unname(as.matrix(crossprod(m$x))), unname(crossprod(as.matrix(m$x))))
    options(DuckDBArray.implicit_zero_limit = -1)
    expect_error(sweep(m$x, 2L, c(1, Inf, 2), "*"), "implicit_zero_limit")
})

test_that("variances of a margin with a lone infinite value are NaN, as in base R", {
    m <- .oz_matrix(data.frame(i = c("r1", "r2", "r2", "r2"), j = c("c2", "c1", "c2", "c3"),
                               value = c(Inf, 1, -Inf, 2)))
    on.exit(unlink(m$path), add = TRUE)
    d <- as.matrix(m$x)
    expect_equal(as.numeric(MatrixGenerics::rowVars(m$x)), as.numeric(matrixStats::rowVars(d)))
    expect_equal(as.numeric(MatrixGenerics::colVars(m$x)), as.numeric(matrixStats::colVars(d)))
    expect_equal(as.numeric(MatrixGenerics::rowSds(m$x)), as.numeric(matrixStats::rowSds(d)))
    expect_equal(as.numeric(MatrixGenerics::colSds(m$x)), as.numeric(matrixStats::colSds(d)))
    expect_true(is.nan(MatrixGenerics::rowVars(m$x)[1L]))
})

test_that("statistics of the margins refuse a fill that is not finite", {
    m <- .oz_matrix(data.frame(i = c("r1", "r2"), j = c("c1", "c3"), value = c(1, 2)))
    on.exit(unlink(m$path), add = TRUE)
    for (y in list(m$x * Inf, m$x * NA, m$x + Inf)) {
        for (f in list(rowSums, colSums, rowMeans, colMeans, MatrixGenerics::rowMins,
                       MatrixGenerics::colMaxs, MatrixGenerics::rowVars, MatrixGenerics::colSds)) {
            expect_error(f(y), class = "duckdbarray_nonfinite_fill")
        }
        # the values themselves are still available
        expect_no_error(as.matrix(y))
    }
})

test_that("log with a base uses the base", {
    m <- .oz_matrix(data.frame(i = c("r1", "r2"), j = c("c1", "c3"), value = c(8, 100)))
    on.exit(unlink(m$path), add = TRUE)
    d <- as.matrix(m$x)
    for (b in list(2, 10, 3, exp(1), 0.5)) {
        expect_equal(unname(as.matrix(log(m$x, b))), unname(log(d, b)), info = format(b))
    }
    expect_equal(unname(as.matrix(log(m$x))), unname(log(d)))
    expect_equal(unname(as.matrix(log(m$x, base = 3))), unname(log(d, base = 3)))
    expect_error(log(m$x, c(2, 3)), "single number")
})
