# Tests the basic functions of a DuckDBMatrix.
# library(testthat); library(DuckDBArray); source("setup.R"); source("test-DuckDBMatrix.R")

test_that("basic methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")

    pqmat <- DuckDBMatrix(state_path, datacol = "value", row = "index1", col = "index2")
    expect_s4_class(pqmat, "DuckDBMatrix")
    expect_identical(type(pqmat), "double")
    expect_identical(type(pqmat), typeof(state.x77))
    expect_identical(length(pqmat), length(state.x77))
    expect_identical(dim(pqmat), dim(state.x77))
    expect_equivalent(as.matrix(pqmat), state.x77)

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          row = list(index1 = setNames(seq_len(nrow(state.x77)), rownames(state.x77))),
                          col = "index2")
    expect_s4_class(pqmat, "DuckDBMatrix")
    expect_identical(type(pqmat), "double")
    expect_identical(type(pqmat), typeof(state.x77))
    expect_identical(length(pqmat), length(state.x77))
    expect_identical(dim(pqmat), dim(state.x77))
    expect_setequal(rownames(pqmat), rownames(state.x77))
    expect_equivalent(as.matrix(pqmat), state.x77)

    pqmat <- DuckDBMatrix(state_path, datacol = "value", row = "index1",
                          col = list(index2 = setNames(seq_len(ncol(state.x77)), colnames(state.x77))))
    expect_s4_class(pqmat, "DuckDBMatrix")
    expect_identical(type(pqmat), "double")
    expect_identical(type(pqmat), typeof(state.x77))
    expect_identical(length(pqmat), length(state.x77))
    expect_identical(dim(pqmat), dim(state.x77))
    expect_setequal(colnames(pqmat), colnames(state.x77))
    expect_equivalent(as.matrix(pqmat), state.x77)

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          row = list(index1 = setNames(seq_len(nrow(state.x77)), rownames(state.x77))),
                          col = list(index2 = setNames(seq_len(ncol(state.x77)), colnames(state.x77))))
    checkDuckDBMatrix(pqmat, state.x77)

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    checkDuckDBMatrix(pqmat, state.x77)

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)
    checkDuckDBMatrix(pqmat, state.x77)
})

test_that("renaming dimensions works for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    expected <- state.x77

    replacements <- sprintf("ROW%d", seq_len(nrow(pqmat)))
    rownames(pqmat) <- replacements
    rownames(expected) <- replacements
    checkDuckDBMatrix(pqmat, expected)

    replacements <- sprintf("COL%d", seq_len(ncol(pqmat)))
    colnames(pqmat) <- replacements
    colnames(expected) <- replacements
    checkDuckDBMatrix(pqmat, expected)
})

test_that("extraction methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)

    expected <- as.array(state.x77[1, ])
    names(dimnames(expected)) <- "index2"
    checkDuckDBArray(pqmat[1, ], expected)
    checkDuckDBMatrix(pqmat[1, , drop = FALSE], state.x77[1, , drop = FALSE])

    expected <- as.array(state.x77["New Jersey", ])
    names(dimnames(expected)) <- "index2"
    checkDuckDBArray(pqmat["New Jersey", ], expected)
    checkDuckDBMatrix(pqmat["New Jersey", , drop = FALSE], state.x77["New Jersey", , drop = FALSE])

    checkDuckDBMatrix(pqmat[c("New Jersey", "Washington"), ], state.x77[c("New Jersey", "Washington"), ])

    expected <- as.array(state.x77[, 4])
    names(dimnames(expected)) <- "index1"
    checkDuckDBArray(pqmat[, 4], expected)
    checkDuckDBMatrix(pqmat[, 4, drop = FALSE], state.x77[, 4, drop = FALSE])

    expected <- as.array(state.x77[, "Murder"])
    names(dimnames(expected)) <- "index1"
    checkDuckDBArray(pqmat[, "Murder"], expected)
    checkDuckDBMatrix(pqmat[, "Murder", drop = FALSE], state.x77[, "Murder", drop = FALSE])

    checkDuckDBMatrix(pqmat[, c("Income", "Life Exp", "Murder")], state.x77[, c("Income", "Life Exp", "Murder")])

    checkDuckDBMatrix(pqmat[c(13, 7), c(1, 3, 5, 7)], state.x77[c(13, 7), c(1, 3, 5, 7)])
    checkDuckDBMatrix(pqmat[c("New Jersey", "Washington"), c("Income", "Life Exp", "Murder")],
                       state.x77[c("New Jersey", "Washington"), c("Income", "Life Exp", "Murder")])
})

test_that("aperm and t methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)
    checkDuckDBMatrix(aperm(pqmat, c(2, 1)), aperm(state.x77, c(2, 1)))
    checkDuckDBMatrix(t(pqmat), t(state.x77))
})

test_that("Arith methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)

    checkDuckDBMatrix(pqmat + sqrt(pqmat), as.array(pqmat) + sqrt(as.array(pqmat)))
    checkDuckDBMatrix(pqmat - 1L, as.array(pqmat) - 1L)
    checkDuckDBMatrix(pqmat * 3.14, as.array(pqmat) * 3.14)
    checkDuckDBMatrix(1L / pqmat, 1L / as.array(pqmat))
    checkDuckDBMatrix(3.14 ^ pqmat, 3.14 ^ as.array(pqmat))
    checkDuckDBMatrix(pqmat %% sqrt(pqmat), as.array(pqmat) %% sqrt(as.array(pqmat)))
})

test_that("Compare methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)

    checkDuckDBMatrix(pqmat == sqrt(pqmat), as.array(pqmat) == sqrt(as.array(pqmat)))
    checkDuckDBMatrix(pqmat > 1L, as.array(pqmat) > 1L)
    checkDuckDBMatrix(pqmat < 3.14, as.array(pqmat) < 3.14)
    checkDuckDBMatrix(1L != pqmat, 1L != as.array(pqmat))
    checkDuckDBMatrix(3.14 <= pqmat, 3.14 <= as.array(pqmat))
    checkDuckDBMatrix(pqmat >= sqrt(pqmat), as.array(pqmat) >= sqrt(as.array(pqmat)))
})

test_that("Logic methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)

    ## "&"
    x <- pqmat > 70
    y <- pqmat < 4000
    checkDuckDBMatrix(x & y, as.array(x) & as.array(y))

    ## "|"
    x <- pqmat > 70
    y <- sqrt(pqmat) > 0
    checkDuckDBMatrix(x | y, as.array(x) | as.array(y))
})

test_that("Math methods work as expected for a DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)

    income <- pqmat[, "Income", drop = FALSE]
    ikeep <-
      c("Colorado", "Delaware", "Idaho", "Illinois", "Indiana", "Iowa", "Kansas",
        "Maine", "Maryland", "Michigan", "Minnesota", "Missouri", "Montana",
        "Nebraska", "Nevada", "New Hampshire", "North Dakota", "Ohio", "Oregon",
        "Pennsylvania", "South Dakota", "Utah", "Vermont", "Washington", "Wisconsin",
        "Wyoming")
    illiteracy <- pqmat[ikeep, "Illiteracy", drop = FALSE]

    checkDuckDBMatrix(abs(income), abs(as.array(income)))
    checkDuckDBMatrix(sqrt(income), sqrt(as.array(income)))
    checkDuckDBMatrix(ceiling(income), ceiling(as.array(income)))
    checkDuckDBMatrix(floor(income), floor(as.array(income)))
    checkDuckDBMatrix(trunc(income), trunc(as.array(income)))

    expect_error(cummax(income))
    expect_error(cummin(income))
    expect_error(cumprod(income))
    expect_error(cumsum(income))

    checkDuckDBMatrix(log(income), log(as.array(income)))
    checkDuckDBMatrix(log10(income), log10(as.array(income)))
    checkDuckDBMatrix(log2(income), log2(as.array(income)))
    checkDuckDBMatrix(log1p(income), log1p(as.array(income)))

    checkDuckDBMatrix(acos(illiteracy), acos(as.array(illiteracy)))
    checkDuckDBMatrix(acosh(income), acosh(as.array(income)))
    checkDuckDBMatrix(asin(illiteracy), asin(as.array(illiteracy)))
    checkDuckDBMatrix(asinh(income), asinh(as.array(income)))
    checkDuckDBMatrix(atan(income), atan(as.array(income)))
    checkDuckDBMatrix(atanh(illiteracy), atanh(as.array(illiteracy)))

    checkDuckDBMatrix(exp(income), exp(as.array(income)))
    checkDuckDBMatrix(expm1(income), expm1(as.array(income)))

    checkDuckDBMatrix(cos(illiteracy), cos(as.array(illiteracy)))
    checkDuckDBMatrix(cosh(illiteracy), cosh(as.array(illiteracy)))

    expect_error(cospi(illiteracy))

    checkDuckDBMatrix(sin(illiteracy), sin(as.array(illiteracy)))
    checkDuckDBMatrix(sinh(illiteracy), sinh(as.array(illiteracy)))

    expect_error(sinpi(illiteracy))

    checkDuckDBMatrix(tan(illiteracy), tan(as.array(illiteracy)))
    checkDuckDBMatrix(tanh(illiteracy), tanh(as.array(illiteracy)))

    expect_error(tanpi(illiteracy))

    checkDuckDBMatrix(gamma(illiteracy), gamma(as.array(illiteracy)))
    checkDuckDBMatrix(lgamma(illiteracy), lgamma(as.array(illiteracy)))

    expect_error(digamma(illiteracy))
    expect_error(trigamma(illiteracy))
})

test_that("matrix multiplication works for DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")

    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))

    # matrix %*% vector (returns DuckDBMatrix n x 1)
    y <- seq_len(ncol(pqmat))
    object <- pqmat %*% y
    expected <- state.x77 %*% y
    dimnames(expected) <- list(rownames(expected), "1")
    names(dimnames(expected)) <- c("index1", "__col__")
    checkDuckDBMatrix(object, expected)

    # vector %*% matrix (returns DuckDBMatrix 1 x m)
    x <- seq_len(nrow(pqmat))
    object <- x %*% pqmat
    expected <- x %*% state.x77
    dimnames(expected) <- list("1", colnames(expected))
    names(dimnames(expected)) <- c("__row__", "index2")
    checkDuckDBMatrix(object, expected)

    # crossprod(matrix, vector) = t(matrix) %*% vector (returns DuckDBMatrix m x 1)
    object <- crossprod(pqmat, x)
    expected <- crossprod(state.x77, x)
    dimnames(expected) <- list(rownames(expected), "1")
    names(dimnames(expected)) <- c("index2", "__row__")
    checkDuckDBMatrix(object, expected)

    # tcrossprod(matrix, vector) = matrix %*% t(vector) (returns DuckDBMatrix n x 1)
    object <- tcrossprod(pqmat, y)
    expected <- state.x77 %*% y
    dimnames(expected) <- list(rownames(expected), "1")
    names(dimnames(expected)) <- c("index1", "__col__")
    checkDuckDBMatrix(object, expected)

    # crossprod(matrix) = t(matrix) %*% matrix via SQL self-join
    object <- crossprod(pqmat)
    expected <- crossprod(state.x77)
    names(dimnames(expected)) <- c("index2_a", "index2_b")
    checkDuckDBMatrix(object, expected)

    # tcrossprod(matrix) = matrix %*% t(matrix) via SQL self-join
    object <- tcrossprod(pqmat)
    expected <- tcrossprod(state.x77)
    names(dimnames(expected)) <- c("index1_a", "index1_b")
    checkDuckDBMatrix(object, expected)
})

test_that("matrix products keep a stored NA and a stored NaN", {
    keys <- list(idx1 = c("r1", "r2"), idx2 = c("c1", "c2"))
    make <- function(value) {
        tf <- tempfile(fileext = ".parquet")
        arrow::write_parquet(data.frame(idx1 = c("r1", "r1", "r2", "r2"),
                                        idx2 = c("c1", "c2", "c1", "c2"),
                                        value = value), tf)
        list(x = DuckDBMatrix(tf, datacol = "value", keycols = keys),
             m = matrix(value, 2, 2, byrow = TRUE, dimnames = keys),
             path = tf)
    }

    na <- make(c(1, NA, 2, 4))
    on.exit(unlink(na$path), add = TRUE)
    expect_equal(as.vector(na$x %*% c(1, 1)), as.vector(na$m %*% c(1, 1)))
    expect_equal(as.vector(c(1, 1) %*% na$x), as.vector(c(1, 1) %*% na$m))
    expect_equal(as.matrix(crossprod(na$x)), crossprod(na$m), check.attributes = FALSE)
    expect_equal(as.matrix(tcrossprod(na$x)), tcrossprod(na$m), check.attributes = FALSE)

    # a missing value in the vector reaches the row that uses it
    expect_equal(as.vector(na$x %*% c(NA, 1)), as.vector(na$m %*% c(NA, 1)))

    # a row whose stored values are all NA
    allna <- make(c(NA, NA, 2, 4))
    on.exit(unlink(allna$path), add = TRUE)
    expect_equal(as.vector(allna$x %*% c(1, 1)), as.vector(allna$m %*% c(1, 1)))

    # a stored NaN is NaN, not NA and not a number
    nan <- make(c(1, NaN, 2, 4))
    on.exit(unlink(nan$path), add = TRUE)
    got <- as.vector(nan$x %*% c(1, 1))
    expect_true(is.nan(got[[1L]]))
    expect_identical(got[[2L]], 6)

    # a cell that is not stored is still a zero when every factor is finite
    tf <- tempfile(fileext = ".parquet")
    on.exit(unlink(tf), add = TRUE)
    arrow::write_parquet(data.frame(idx1 = c("r1", "r2"), idx2 = c("c1", "c2"),
                                    value = c(1, 2)), tf)
    sparse <- DuckDBMatrix(tf, datacol = "value", keycols = keys)
    expect_equal(as.vector(sparse %*% c(3, 4)), c(3, 8))
    expect_equal(as.vector(c(3, 4) %*% sparse), c(3, 8))
})

test_that("a matrix whose keys are integers without labels can be realized", {
    tf <- tempfile(fileext = ".parquet")
    on.exit(unlink(tf))
    arrow::write_parquet(data.frame(i = c(3L, 3L, 7L, 7L), j = c(10L, 20L, 10L, 20L),
                                    value = c(1, 2, 3, 4)), tf)
    object <- DuckDBMatrix(tf, datacol = "value", row = "i", col = "j")
    expected <- matrix(c(1, 3, 2, 4), 2, 2, dimnames = list(i = c("3", "7"), j = c("10", "20")))
    checkDuckDBMatrix(object, expected)
    expect_equal(as.matrix(object[2L, , drop = FALSE]), expected[2L, , drop = FALSE])
    expect_equal(as.matrix(object[, 2L, drop = FALSE]), expected[, 2L, drop = FALSE])
    expect_equal(unname(as.vector(object[1L, ])), unname(expected[1L, ]))
    expect_equal(as.vector(rowSums(object)), c(3, 7), ignore_attr = TRUE)
})

test_that("a key that is a large number is found by its text", {
    tf <- tempfile(fileext = ".parquet")
    on.exit(unlink(tf))
    arrow::write_parquet(data.frame(i = c(100000, 200000, 200000), j = c(1L, 1L, 2L),
                                    value = c(1, 2, 3)), tf)
    object <- DuckDBMatrix(tf, datacol = "value", row = "i", col = "j")
    got <- as.matrix(object)
    expect_equal(unname(got), matrix(c(1, 2, 0, 3), 2, 2))
})

test_that("crossprod/tcrossprod self-join has an OOM size tripwire (LKT-59; R<->Python parity with scibis)", {
    pqmat <- DuckDBMatrix(state_path, datacol = "value", row = "index1", col = "index2")
    # Under the default safeguard a small matrix is well below the limit: no trip, a real result is returned.
    expect_s4_class(crossprod(pqmat), "DuckDBMatrix")
    expect_s4_class(tcrossprod(pqmat), "DuckDBMatrix")
    # Lowering the limit trips the guard BEFORE the self-join runs, which
    # monkeypatches _GRAM_PAIR_LIMIT to 1 so any matrix trips.
    old <- options(DuckDBArray.gram_pair_limit = 1)
    on.exit(options(old), add = TRUE)
    expect_error(crossprod(pqmat), "does not scale")
    expect_error(tcrossprod(pqmat), "does not scale")
})

test_that("gram-size check avoids double-executing a chained lazy self-join (Fix 2)", {
    pqmat <- DuckDBMatrix(state_path, datacol = "value", row = "index1", col = "index2")

    # trace()'s tracer expression runs outside test_that()'s local frame, so
    # the call counter has to live in a scope both sides can reach.
    count_nzcount <- function() get("nzcount_calls", envir = .GlobalEnv)
    reset_nzcount <- function() assign("nzcount_calls", 0L, envir = .GlobalEnv)
    reset_nzcount()
    trace("nzcount", signature = "DuckDBArraySeed",
         tracer = quote(assign("nzcount_calls",
                               get("nzcount_calls", envir = .GlobalEnv) + 1L,
                               envir = .GlobalEnv)),
         print = FALSE)
    on.exit(suppressMessages(untrace("nzcount", signature = "DuckDBArraySeed")), add = TRUE)

    # (a) fresh base-table matrix: the shape bound alone proves it's within
    # budget, so nzcount() is never queried.
    reset_nzcount()
    DuckDBArray:::.check_gram_size(pqmat, ncol(pqmat), "tcrossprod")
    expect_identical(count_nzcount(), 0L)

    # (b) chained lazy Gram matrix: must not re-execute the upstream self-join
    # just to answer the size check (the reported double-execution bug).
    G <- tcrossprod(pqmat)
    reset_nzcount()
    DuckDBArray:::.check_gram_size(G, ncol(G), "tcrossprod")
    expect_identical(count_nzcount(), 0L)
    expect_s4_class(tcrossprod(G), "DuckDBMatrix")
    expect_identical(count_nzcount(), 0L)

    # (c) limit genuinely exceeded: still a real, byte-identical error.
    old <- options(DuckDBArray.gram_pair_limit = 1)
    expect_error(DuckDBArray:::.check_gram_size(pqmat, ncol(pqmat), "tcrossprod"),
                "does not scale")
    options(old)

    # (d) shape bound too loose to prove safety on its own (large logical
    # shape), genuinely sparse: correct fallback to the real nzcount() query,
    # same verdict as before the fix.
    nr <- 4000L; nc <- 4000L; nnzn <- 1000L
    rows <- paste0("r", seq_len(nr)); cols <- paste0("c", seq_len(nc))
    set.seed(99)
    big_df <- data.frame(index1 = sample(rows, nnzn, replace = TRUE),
                         index2 = sample(cols, nnzn, replace = TRUE),
                         value = round(runif(nnzn, 1, 5), 2))
    big_df <- big_df[!duplicated(big_df[, 1:2]), ]
    tf <- tempfile(fileext = ".parquet")
    arrow::write_parquet(big_df, tf)
    big_sparse <- as(DuckDBArray(tf, datacol = "value",
                                 keycols = list(index1 = rows, index2 = cols)),
                     "DuckDBMatrix")
    shape_est_pairs <- prod(as.numeric(dim(big_sparse)))^2 / ncol(big_sparse)
    expect_gt(shape_est_pairs, getOption("DuckDBArray.gram_pair_limit", 5e8))

    reset_nzcount()
    expect_silent(DuckDBArray:::.check_gram_size(big_sparse, ncol(big_sparse), "tcrossprod"))
    expect_identical(count_nzcount(), 1L)
})

test_that("matmult temp-table copy skips ANALYZE and its wrapping transaction (Fix 3)", {
    # Static check that the fix is actually in place: the vector pushed into
    # DuckDB for a %*%/crossprod(x, v)-style product is joined exactly once
    # and immediately discarded, so copy_to()'s defaults (analyze = TRUE,
    # in_transaction = TRUE) add an unconditional BEGIN/CREATE TEMP TABLE/
    # ANALYZE/COMMIT sequence that buys nothing.
    body_text <- deparse(body(DuckDBArray:::.duckdb_matmult_copy))
    expect_true(any(grepl("analyze = FALSE", body_text, fixed = TRUE)))
    expect_true(any(grepl("in_transaction = FALSE", body_text, fixed = TRUE)))

    # Numeric check: the product is unaffected by this transport/DDL-only
    # change. Compare against a base R %*% oracle on a densified fixture,
    # covering both x %*% v and v %*% x (the two pushdown helpers that call
    # .duckdb_matmult_copy()).
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    v_col <- seq(-1, 1, length.out = ncol(pqmat))
    expect_equal(as.vector(pqmat %*% v_col), as.vector(state.x77 %*% v_col))

    v_row <- seq(-1, 1, length.out = nrow(pqmat))
    expect_equal(as.vector(v_row %*% pqmat), as.vector(v_row %*% state.x77))
})

test_that("matrix-matrix multiplication works for DuckDBMatrix", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))

    B <- matrix(seq_len(ncol(pqmat) * 2L), nrow = ncol(pqmat), ncol = 2L)
    expect_equal(as.matrix(pqmat %*% B), state.x77 %*% B, check.attributes = FALSE)

    A <- matrix(seq_len(nrow(pqmat) * 3L), nrow = 3L, ncol = nrow(pqmat))
    expect_equal(as.matrix(A %*% pqmat), A %*% state.x77, check.attributes = FALSE)

    Y2 <- matrix(seq_len(nrow(pqmat) * 2L), nrow = nrow(pqmat), ncol = 2L)
    expect_equal(as.matrix(crossprod(pqmat, Y2)), crossprod(state.x77, Y2),
                 check.attributes = FALSE)

    A2 <- matrix(seq_len(nrow(pqmat) * 3L), nrow = nrow(pqmat), ncol = 3L)
    expect_equal(as.matrix(crossprod(A2, pqmat)), crossprod(A2, state.x77),
                 check.attributes = FALSE)

    Y <- matrix(seq_len(ncol(pqmat) * 2L), nrow = 2L, ncol = ncol(pqmat))
    expect_equal(as.matrix(tcrossprod(pqmat, Y)), tcrossprod(state.x77, Y),
                 check.attributes = FALSE)

    rowmat <- pqmat[1L, , drop = FALSE]
    x <- seq_len(nrow(pqmat))
    expect_equal(as.matrix(tcrossprod(x, rowmat)), outer(x, as.vector(state.x77[1L, ])),
                 check.attributes = FALSE)
})

test_that("matrix multiplication errors on non-conformable operands", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    expect_error(pqmat %*% rep(1, ncol(pqmat) + 1L), "non-conformable")
    expect_error(rep(1, nrow(pqmat) + 1L) %*% pqmat, "non-conformable")
})

test_that("rowDeviances works on airway counts DuckDBMatrix", {
    skip_if_not_installed("airway")

    names(dimnames(airway_counts)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(airway_counts_path, datacol = "value",
                          keycols = lapply(dimnames(airway_counts),
                                           function(x) setNames(seq_along(x), x)))

    # Test Poisson deviance
    dev_pois_ddb <- rowDeviances(pqmat, family = "poisson")
    dev_pois_mem <- rowDeviances(as.matrix(airway_counts), family = "poisson")
    expect_equal(dev_pois_ddb, dev_pois_mem, tolerance = 1e-8)

    # Test Binomial deviance
    dev_binom_ddb <- rowDeviances(pqmat, family = "binomial")
    dev_binom_mem <- rowDeviances(as.matrix(airway_counts), family = "binomial")
    expect_equal(dev_binom_ddb, dev_binom_mem, tolerance = 1e-8)

    # Verify results are sensible
    expect_length(dev_pois_ddb, nrow(airway_counts))
    expect_true(all(dev_pois_ddb >= 0 | is.na(dev_pois_ddb)))
    expect_equal(names(dev_pois_ddb), rownames(airway_counts))

    # Poisson and binomial should be highly correlated
    valid <- dev_pois_ddb > 0 & dev_binom_ddb > 0
    expect_gt(cor(dev_pois_ddb[valid], dev_binom_ddb[valid]), 0.95)
})

test_that("margin stats honor na.rm (NA propagates when na.rm = FALSE)", {
    # A stored NULL/NA in the value column: base MatrixGenerics propagates NA for
    # the default na.rm = FALSE, and removes it for na.rm = TRUE. SQL aggregates
    # always drop NULLs, so the na.rm = FALSE path is emulated with a per-group
    # NA guard. fill = 0 (sparse); row 1 has an NA, row 2 does not.
    df <- data.frame(r = c(1L, 1L, 2L, 2L, 2L),
                     c = c(1L, 3L, 1L, 2L, 3L),
                     v = c(1.0, NA, 4.0, 5.0, 6.0))
    tf <- tempfile(fileext = ".parquet")
    on.exit(unlink(tf))
    arrow::write_parquet(df, tf)
    m <- DuckDBMatrix(tf, datacol = "v", keycols = list(r = 1:2, c = 1:3))

    D <- matrix(0, 2, 3)
    D[1, 1] <- 1; D[1, 3] <- NA; D[2, 1] <- 4; D[2, 2] <- 5; D[2, 3] <- 6

    # Compare values as plain numerics (the DuckDBMatrix result is a named 1-D
    # array; the dense oracle is an unnamed numeric vector).
    eq <- function(a, b) expect_equal(as.numeric(a), as.numeric(b))
    eq(rowSums(m, na.rm = TRUE),  MatrixGenerics::rowSums(D, na.rm = TRUE))
    eq(rowSums(m, na.rm = FALSE), MatrixGenerics::rowSums(D, na.rm = FALSE))
    eq(rowMeans(m, na.rm = FALSE), MatrixGenerics::rowMeans(D, na.rm = FALSE))
    eq(rowMaxs(m, na.rm = FALSE), MatrixGenerics::rowMaxs(D, na.rm = FALSE))
    eq(rowMins(m, na.rm = FALSE), MatrixGenerics::rowMins(D, na.rm = FALSE))
})

.stored_array <- function(m, arrowtype = NULL) {
    path <- tempfile()
    writeCoordArray(m, path, indexcols = c("g", "c"), grid = RegularArrayGrid(dim(m), dim(m)),
                    arrowtype = arrowtype)
    list(path = path,
         x = DuckDBMatrix(path, datacol = "value",
                          keycols = list(g = seq_len(nrow(m)), c = seq_len(ncol(m)))))
}

.sparse_values <- function(values, n = 40L, k = 25L) {
    set.seed(5)
    m <- matrix(0, n, k)
    m[sample(length(m), 250L)] <- sample(values, 250L, TRUE)
    m
}

test_that("matrix products are computed in double, whatever type the values are stored as", {
    cases <- list(
        # 8 bits, and 16 bits whose products are far past 32 bits
        list(.sparse_values(10:40), NULL),
        list(.sparse_values(30000:60000), NULL),
        # a boolean has no product in DuckDB
        list(.sparse_values(1) > 0, NULL),
        # the product of two 32-bit floats is rounded to 32 bits
        list(.sparse_values(c(0.1, 0.3, 1 / 3, 2.7)), arrow::float32()))
    for (i in seq_along(cases)) {
        d <- .stored_array(cases[[i]][[1L]], cases[[i]][[2L]])
        on.exit(unlink(d$path, recursive = TRUE), add = TRUE)
        stored <- unname(as.matrix(d$x))
        y <- seq(0.5, by = 0.25, length.out = ncol(stored))
        z <- seq(1.5, by = 0.5, length.out = nrow(stored))
        expect_equal(unname(as.matrix(crossprod(d$x))), crossprod(stored), tolerance = 1e-12, info = i)
        expect_equal(unname(as.matrix(tcrossprod(d$x))), tcrossprod(stored), tolerance = 1e-12, info = i)
        expect_equal(as.vector(as.matrix(d$x %*% y)), as.vector(stored %*% y), tolerance = 1e-12, info = i)
        expect_equal(as.vector(as.matrix(z %*% d$x)), as.vector(z %*% stored), tolerance = 1e-12, info = i)
    }
})

test_that("the error of a Gram product that is over the limit says how to raise it", {
    pqmat <- DuckDBMatrix(state_path, datacol = "value", row = "index1", col = "index2")
    old <- options(DuckDBArray.gram_pair_limit = 1)
    on.exit(options(old), add = TRUE)
    expect_error(crossprod(pqmat), "options\\(DuckDBArray.gram_pair_limit")
    expect_error(tcrossprod(pqmat), "does not scale")
})

test_that("a short vector is written into the query, exactly, and leaves no table behind", {
    # P selects the entries of y, so the product returns y as it was given: any
    # digit lost on the way to DuckDB, or a NaN turned into NA, shows
    n <- 6L
    perm <- c(3L, 1L, 6L, 2L, 5L, 4L)
    path <- tempfile(fileext = ".parquet")
    on.exit(unlink(path))
    arrow::write_parquet(data.frame(i = perm, j = seq_len(n), value = rep(1, n)), path)
    P <- DuckDBMatrix(path, datacol = "value", keycols = list(i = seq_len(n), j = seq_len(n)))
    ntemp <- function() {
        DBI::dbGetQuery(acquireDuckDBConn(), paste(
            "SELECT count(*) AS n FROM duckdb_tables() WHERE temporary AND",
            "table_name LIKE '__duckdb_array_matmult_tmp%'"))$n
    }
    before <- ntemp()
    # Every other entry of a row is an implicit zero. 0 times a finite number is
    # 0, so a finite y comes back as itself, which is how a lost digit would show.
    # NA, NaN and the infinities are not finite: 0 times them is not 0, so they
    # are compared with the dense product below rather than with this permutation.
    for (y in list(c(pi, 1/3, 0.1 + 0.2, 1e-300, 2^53 + 2, -0.7),
                   c(1, 2, 3, 4, 5, 6))) {
        got <- as.vector(as.matrix(P %*% y))
        # row perm[j] of P has its 1 in column j
        want <- numeric(n); want[perm] <- y
        expect_identical(got, want)
        got <- as.vector(as.matrix(y %*% P))
        expect_identical(got, y[perm])
    }
    expect_identical(ntemp(), before)
    # a vector over the limit is uploaded and gives the same answer
    big <- 600L
    path2 <- tempfile(fileext = ".parquet")
    on.exit(unlink(path2), add = TRUE)
    arrow::write_parquet(data.frame(i = seq_len(big), j = seq_len(big), value = rep(1, big)), path2)
    I <- DuckDBMatrix(path2, datacol = "value", keycols = list(i = seq_len(big), j = seq_len(big)))
    y <- c(pi, rnorm(big - 1L))
    expect_identical(as.vector(as.matrix(I %*% y)), y)
})

test_that("a structural zero times NA, NaN or Inf is not dropped from a product", {
    # The identity, stored without its zeros. Row r1 holds 1 in column c1 only.
    m <- matrix(c(1, 0, 0, 1), 2, 2, dimnames = list(c("r1", "r2"), c("c1", "c2")))
    df <- data.frame(i = c("r1", "r2"), j = c("c1", "c2"), value = c(1, 1))
    path <- tempfile(fileext = ".parquet")
    on.exit(unlink(path), add = TRUE)
    arrow::write_parquet(df, path)
    x <- DuckDBMatrix(path, datacol = "value",
                      keycols = list(i = rownames(m), j = colnames(m)))
    same <- function(got, want) expect_identical(unname(as.matrix(got)), unname(want))
    # r1: 1 * 1 + 0 * Inf = NaN; r2: 0 * 1 + 1 * Inf = Inf
    same(x %*% c(1, Inf), m %*% c(1, Inf))
    same(x %*% c(NA, 1), m %*% c(NA, 1))
    same(x %*% c(1, NaN), m %*% c(1, NaN))
    same(x %*% c(-Inf, 4), m %*% c(-Inf, 4))
    same(c(1, Inf) %*% x, c(1, Inf) %*% m)
    same(c(NA, 1) %*% x, c(NA, 1) %*% m)
    # a row with nothing stored is 0 * NA, which is NA, not the fill 0
    m0 <- matrix(c(1, 0, 0, 0), 2, 2, dimnames = dimnames(m))
    df0 <- data.frame(i = "r1", j = "c1", value = 1)
    path0 <- tempfile(fileext = ".parquet")
    on.exit(unlink(path0), add = TRUE)
    arrow::write_parquet(df0, path0)
    x0 <- DuckDBMatrix(path0, datacol = "value",
                       keycols = list(i = rownames(m0), j = colnames(m0)))
    same(x0 %*% c(NA, 4), m0 %*% c(NA, 4))
    same(x0 %*% c(Inf, 4), m0 %*% c(Inf, 4))

    # crossprod / tcrossprod miss the same 0 * v term when v is stored and the
    # other entry of that row is not
    store <- function(mat) {
        dn <- dimnames(mat)
        grid <- do.call(expand.grid, c(dn, stringsAsFactors = FALSE))
        grid$value <- as.vector(mat)
        grid <- grid[is.na(grid$value) | grid$value != 0, , drop = FALSE]
        names(grid)[1:2] <- c("i", "j")
        p <- tempfile(fileext = ".parquet")
        arrow::write_parquet(grid, p)
        list(path = p,
             x = DuckDBMatrix(p, datacol = "value",
                              keycols = list(i = dn[[1L]], j = dn[[2L]])))
    }
    m_inf <- matrix(c(Inf, 1, 0, 1), 2, 2, dimnames = dimnames(m))
    s <- store(m_inf)
    on.exit(unlink(s$path), add = TRUE)
    same(crossprod(s$x), crossprod(m_inf))
    m_na <- matrix(c(NA, 1, 0, 1), 2, 2, dimnames = dimnames(m))
    s <- store(m_na)
    on.exit(unlink(s$path), add = TRUE)
    same(crossprod(s$x), crossprod(m_na))
    m_nan <- matrix(c(NaN, 1, 0, 0), 2, 2, byrow = TRUE,
                    dimnames = dimnames(m))
    s <- store(m_nan)
    on.exit(unlink(s$path), add = TRUE)
    same(tcrossprod(s$x), tcrossprod(m_nan))
    same(crossprod(s$x), crossprod(m_nan))
    # every finite value in the file is 2, which is when DuckDB folds a NaN
    # test away using the column statistics. The implicit zero still counts.
    m_fold <- matrix(c(2, 2, NaN, 0), 2, 2, byrow = TRUE, dimnames = dimnames(m))
    s <- store(m_fold)
    on.exit(unlink(s$path), add = TRUE)
    same(crossprod(s$x), crossprod(m_fold))
    m_ina <- matrix(c(NA_integer_, 1L, 0L, 1L), 2, 2, dimnames = dimnames(m))
    s <- store(m_ina)
    on.exit(unlink(s$path), add = TRUE)
    same(crossprod(s$x), crossprod(m_ina))
    # an integer matrix has no Inf, but 0 * NA is still NA
    m_int <- matrix(c(1L, 0L, 0L, 1L), 2, 2, dimnames = dimnames(m))
    s <- store(m_int)
    on.exit(unlink(s$path), add = TRUE)
    same(s$x %*% c(NA, 1), m_int %*% c(NA, 1))
    same(crossprod(s$x, c(1, NA)), crossprod(m_int, c(1, NA)))
})

test_that("the Gram matrices are exactly symmetric and match the dense ones", {
    set.seed(11)
    m <- matrix(0, 30L, 9L, dimnames = list(sprintf("g%02d", 1:30), c(letters[1:8], "Z")))
    m[sample(length(m), 90L)] <- round(rnorm(90L) * 10, 3)
    path <- tempfile(fileext = ".parquet")
    on.exit(unlink(path))
    df <- do.call(expand.grid, c(dimnames(m), stringsAsFactors = FALSE))
    df$value <- as.vector(m)
    names(df)[1:2] <- c("i", "j")
    arrow::write_parquet(df[df$value != 0, ], path)
    x <- DuckDBMatrix(path, datacol = "value", keycols = list(i = rownames(m), j = colnames(m)))
    for (nm in c("crossprod", "tcrossprod")) {
        g <- as.matrix(get(nm)(x))
        want <- get(nm)(m)
        expect_equal(unname(g), unname(want), tolerance = 1e-12)
        expect_identical(unname(g), t(unname(g)))
        expect_identical(dimnames(g)[[1L]], dimnames(want)[[1L]])
        expect_identical(dimnames(g)[[2L]], dimnames(want)[[2L]])
    }
    # a Gram of a Gram, and a matrix that has one column
    g2 <- as.matrix(crossprod(crossprod(x)))
    expect_equal(unname(g2), unname(crossprod(crossprod(m))), tolerance = 1e-10)
    one <- x[, 1:2]
    expect_equal(unname(as.matrix(crossprod(one))), unname(crossprod(m[, 1:2])), tolerance = 1e-12)
})

test_that("a stored NaN that the file statistics hide still meets the zeros that are not stored", {
    # A Gram product has to add 0 * NaN wherever one column stores the NaN and
    # another stores nothing in that row. DuckDB folds isnan() of a plain column
    # away from the Parquet statistics, which leave NaN out, so the NaN has to be
    # found through a computed expression.
    df <- data.frame(i = c("r1", "r1", "r1", "r2", "r2", "r2"),
                     j = c("c2", "c3", "c4", "c4", "c5", "c7"),
                     value = c(1.14, -1.06, -0.55, -0.62, NaN, -0.41))
    path <- tempfile(fileext = ".parquet"); on.exit(unlink(path), add = TRUE)
    arrow::write_parquet(df, path)
    x <- DuckDBMatrix(path, datacol = "value",
                      keycols = list(i = c("r1", "r2"), j = paste0("c", 1:7)))
    d <- as.matrix(x)
    expect_equal(unname(as.matrix(crossprod(x))), unname(crossprod(d)))
    expect_equal(unname(as.matrix(tcrossprod(x))), unname(tcrossprod(d)))
    # rows that store nothing at all are reached too
    df2 <- data.frame(i = c("r3", "r4", "r4", "r6", "r6"), j = c("c1", "c1", "c2", "c1", "c2"),
                      value = c(NaN, -0.82, 0.42, 2.4, -0.65))
    path2 <- tempfile(fileext = ".parquet"); on.exit(unlink(path2), add = TRUE)
    arrow::write_parquet(df2, path2)
    y <- DuckDBMatrix(path2, datacol = "value",
                      keycols = list(i = paste0("r", 1:6), j = c("c1", "c2")))
    dy <- as.matrix(y)
    expect_equal(unname(as.matrix(tcrossprod(y))), unname(tcrossprod(dy)))
    expect_equal(unname(as.matrix(crossprod(y))), unname(crossprod(dy)))
})
