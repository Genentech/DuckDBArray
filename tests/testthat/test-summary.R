# sum, min, max, range, any and all of a DuckDBArray are the values of base R.
# DelayedArray reduced them block by block, and for a DuckDBArray that gave the
# value for an array with nothing in it (sum 0, max -Inf, min Inf) and no message.

.sm_matrix <- function(m) {
    f <- tempfile()
    suppressMessages(writeCoordArray(m, f, indexcols = c("r", "c"), datacol = "value"))
    # the keys are given: without them the dimensions are those of the keys
    # that the file holds, and a matrix with an empty column would be smaller
    DuckDBMatrix(f, datacol = "value",
                 keycols = list(r = seq_len(nrow(m)), c = seq_len(ncol(m))))
}

.sm_cases <- list(
    dense_with_zero   = matrix(c(1, 2, 3, 0, 5, 6, 7, 8, 9, 10, 11, 12), 4, 3),
    all_negative      = -matrix(c(1, 2, 3, 0, 5, 6, 7, 8, 9, 10, 11, 12), 4, 3),
    negative_nonzero  = matrix(-(1:12), 4, 3),
    all_zero          = matrix(0, 3, 3),
    sparse_empty_cols = matrix(c(0, 0, 0, 0, 0, 0, 0, 5, 0), 3, 3),
    sparse_negative   = matrix(c(0, -3, 0, 0, 0, 0, 0, -5, 0), 3, 3),
    fractions         = matrix(c(0.5, 0, 2.25, 0, 0, 1), 2, 3),
    large_values      = matrix(c(1e15, 0, 3e15, 0), 2, 2),
    one_column        = matrix(c(4, 0, 9), 3, 1))

test_that("sum, min, max and range of a DuckDBMatrix are those of the matrix", {
    for (nm in names(.sm_cases)) {
        m <- .sm_cases[[nm]]
        X <- suppressWarnings(.sm_matrix(m))
        for (fn in c("sum", "min", "max", "range")) {
            expect_equal(as.vector(do.call(fn, list(X))), as.vector(do.call(fn, list(m))),
                         info = paste(nm, fn))
        }
    }
})

test_that("na.rm is as in base R, for a missing value and for NaN", {
    m <- matrix(c(0, 2, 0, 0, NA, 0, 0, 5, 0), 3, 3)
    X <- suppressWarnings(.sm_matrix(m))
    for (fn in c("sum", "min", "max", "range")) {
        expect_identical(as.vector(do.call(fn, list(X))), as.vector(do.call(fn, list(m))),
                         info = fn)
        expect_equal(as.vector(do.call(fn, list(X, na.rm = TRUE))),
                     as.vector(do.call(fn, list(m, na.rm = TRUE))), info = fn)
    }
    mn <- matrix(c(1, NaN, 3, 0), 2, 2)
    Xn <- suppressWarnings(.sm_matrix(mn))
    expect_true(is.nan(sum(Xn)))
    expect_equal(sum(Xn, na.rm = TRUE), 4)
    expect_equal(max(Xn, na.rm = TRUE), 3)
})

test_that("a sum of integers is an integer, and a sum that does not fit is a double", {
    X <- suppressWarnings(.sm_matrix(matrix(1:12 + 0L, 4, 3)))
    expect_type(sum(X), "integer")
    expect_identical(sum(X), 78L)
    big <- suppressWarnings(.sm_matrix(matrix(c(2e9, 2e9, 0, 1), 2, 2)))
    expect_equal(sum(big), 4000000001)
})

test_that("more arguments are combined with the result, as in base R", {
    m <- .sm_cases$dense_with_zero
    X <- suppressWarnings(.sm_matrix(m))
    expect_equal(sum(X, 100), sum(m, 100))
    expect_equal(max(X, 100), max(m, 100))
    expect_equal(min(X, -5, 3), min(m, -5, 3))
    expect_equal(range(X, 50), range(m, 50))
})

test_that("an array of three dimensions is summarized in DuckDB too", {
    a <- array(c(0, 2, 0, 4, 0, 0, 7, 0, 9, 0, 11, 0), c(2, 3, 2))
    f <- tempfile()
    suppressMessages(writeCoordArray(a, f, indexcols = c("i", "j", "k"), datacol = "value"))
    X <- DuckDBArray(f, datacol = "value",
                     keycols = list(i = 1:2, j = 1:3, k = 1:2))
    for (fn in c("sum", "min", "max", "range")) {
        expect_equal(as.vector(do.call(fn, list(X))), as.vector(do.call(fn, list(a))), info = fn)
    }
})

test_that("a Summary function that is not available says so, and never returns a wrong value", {
    X <- suppressWarnings(.sm_matrix(.sm_cases$dense_with_zero))
    expect_error(prod(X), "prod\\(\\) of a DuckDBArray is not available")
    expect_error(sum(X, X), "another array is not available")
    expect_error(sum(X, na.rm = NA), "'na.rm' must be TRUE or FALSE")
    expect_error(any(X), "needs an array of logicals")
})

test_that("any and all of a logical DuckDBArray are those of the matrix", {
    for (m in list(matrix(c(TRUE, FALSE, TRUE, TRUE), 2, 2),
                   matrix(FALSE, 2, 2),
                   matrix(TRUE, 2, 2),
                   matrix(c(TRUE, NA, FALSE, FALSE), 2, 2),
                   matrix(c(FALSE, NA, FALSE, FALSE), 2, 2),
                   matrix(c(TRUE, NA, TRUE, TRUE), 2, 2))) {
        X <- suppressWarnings(.sm_matrix(m))
        expect_true(is.logical(S4Arrays::type(X) == "logical") && S4Arrays::type(X) == "logical")
        for (fn in c("any", "all")) {
            expect_identical(do.call(fn, list(X)), do.call(fn, list(m)),
                             info = paste(fn, paste(m, collapse = ",")))
            expect_identical(do.call(fn, list(X, na.rm = TRUE)), do.call(fn, list(m, na.rm = TRUE)),
                             info = paste(fn, "na.rm", paste(m, collapse = ",")))
        }
    }
})

test_that("a margin whose only stored value is NA is counted as base R counts it", {
    # countif() of a group of NULLs is NULL in DuckDB, which made the count of a
    # column with only a stored NA an NA even with na.rm = TRUE
    for (m in list(matrix(c(FALSE, NA, FALSE, FALSE), 2, 2),
                   matrix(c(0, NA, 0, 0), 2, 2),
                   matrix(c(NA, NA, 3, 0), 2, 2))) {
        X <- suppressWarnings(.sm_matrix(m))
        for (value in unique(c(TRUE, FALSE, 0, 3))) {
            for (fn in c("colCounts", "rowCounts")) {
                expect_equal(as.vector(do.call(fn, list(X, value = value, na.rm = TRUE))),
                             as.vector(do.call(fn, list(m, value = value, na.rm = TRUE))),
                             info = paste(fn, value, paste(m, collapse = ",")))
            }
        }
    }
})
