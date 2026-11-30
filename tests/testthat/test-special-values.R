# A value is written as it is or the write fails. NaN, the infinities, numbers
# that no integer holds, fractions and missing values are in the table below,
# and each is written whole, in one file, in several cells of a grid, from a
# dense matrix and from a sparse one, and appended to a dataset.

.sv_matrix <- function(v, nr = 2L, nc = 3L) {
    m <- matrix(0, nr, nc)
    m[seq_along(v)] <- v
    dimnames(m) <- list(seq_len(nr), seq_len(nc))
    m
}

# the Parquet values and the type of the value column of everything under 'out'
.sv_read <- function(out) {
    files <- list.files(out, "[.]parquet$", recursive = TRUE, full.names = TRUE)
    tb <- lapply(files, arrow::read_parquet, as_data_frame = FALSE)
    df <- do.call(rbind, lapply(tb, as.data.frame))
    list(df = df[order(df$col, df$row), ],
         type = tb[[1L]]$schema$GetFieldByName("value")$type$ToString())
}

.sv_write <- function(m, ...) {
    out <- tempfile()
    writeCoordArray(m, out, indexcols = c("row", "col"), ...)
    out
}

# name, input values (cells 1, 2, ...), stored type, stored values
.sv_cases <- list(
    list("NaN",           c(1, NaN, 3),    "double", c(1, NaN, 3)),
    list("+Inf",          c(1, Inf, 3),    "double", c(1, Inf, 3)),
    list("-Inf",          c(1, -Inf),      "double", c(1, -Inf)),
    list("1e19",          c(1, 1e19),      "double", c(1, 1e19)),
    list("-1e300",        c(-1e300),       "double", c(-1e300)),
    list("fraction",      c(1.5, 2),       "double", c(1.5, 2)),
    list("NA with ints",  c(1, NA, 3),     "uint8",  c(1, NA, 3)),
    list("NA and NaN",    c(1, NA, NaN),   "double", c(1, NA, NaN)),
    list("whole numbers", c(1, 2, 3),      "uint8",  c(1, 2, 3)),
    list("negative",      c(-5, 2, 3),     "int8",   c(-5, 2, 3)),
    list("wide",          c(70000, 2),     "int32",  c(70000, 2)),
    list("2^40",          c(2^40, 1),      "int64",  c(2^40, 1)))

test_that("every special value is written as it is, from a dense matrix in one file", {
    for (case in .sv_cases) {
        out <- .sv_write(.sv_matrix(case[[2L]]))
        got <- .sv_read(out)
        expect_identical(got$type, case[[3L]], info = case[[1L]])
        expect_identical(as.numeric(got$df$value), case[[4L]], info = case[[1L]])
        unlink(out, recursive = TRUE)
    }
})

test_that("every special value is written as it is across the cells of a grid", {
    grid <- S4Arrays::RegularArrayGrid(c(2L, 3L), c(2L, 1L))
    for (case in .sv_cases) {
        out <- .sv_write(.sv_matrix(case[[2L]]), grid = grid)
        got <- .sv_read(out)
        expect_identical(got$type, case[[3L]], info = case[[1L]])
        expect_identical(as.numeric(got$df$value), case[[4L]], info = case[[1L]])
        unlink(out, recursive = TRUE)
    }
})

test_that("a sparse matrix with NaN keeps it", {
    m <- Matrix::sparseMatrix(i = c(1L, 2L, 1L), j = c(1L, 1L, 3L),
                              x = c(NaN, 2, Inf), dims = c(2L, 3L),
                              dimnames = list(1:2, 1:3))
    got <- .sv_read(.sv_write(m))
    expect_identical(got$type, "double")
    expect_identical(as.numeric(got$df$value), c(NaN, 2, Inf))
})

test_that("NaN is not written as zero, and the zero in the matrix is not written at all", {
    got <- .sv_read(.sv_write(.sv_matrix(c(NaN, 0, 2))))
    expect_identical(nrow(got$df), 2L)
    expect_true(is.nan(got$df$value[1L]))
})

test_that("a logical matrix is written as booleans, with its missing values", {
    m <- .sv_matrix(c(1, 0, 1, 1)) > 0
    m[3L] <- NA
    got <- .sv_read(.sv_write(m))
    expect_identical(got$type, "bool")
    expect_identical(got$df$value, c(TRUE, NA, TRUE))
    got <- .sv_read(.sv_write(m, grid = S4Arrays::RegularArrayGrid(c(2L, 3L), c(2L, 1L))))
    expect_identical(got$type, "bool")
    expect_identical(sum(got$df$value, na.rm = TRUE), 2L)
    expect_identical(sum(is.na(got$df$value)), 1L)
})

test_that("an integer matrix keeps the narrowest type and its missing values", {
    m <- .sv_matrix(c(1, 2, 3))
    storage.mode(m) <- "integer"
    m[2L] <- NA_integer_
    got <- .sv_read(.sv_write(m))
    expect_identical(got$type, "uint8")
    expect_identical(as.integer(got$df$value), c(1L, NA, 3L))
})

test_that("a type that cannot hold the values is refused and says how to widen it", {
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    err <- tryCatch(writeCoordArray(.sv_matrix(c(1.5, 2)), out, arrowtype = arrow::uint8()),
                    error = function(e) e)
    expect_s3_class(err, "error")
    expect_match(conditionMessage(err), "cannot be stored as uint8 without changing them")
    expect_match(conditionMessage(err), "float64", fixed = TRUE)
    out2 <- tempfile()
    on.exit(unlink(out2, recursive = TRUE), add = TRUE)
    expect_error(writeCoordArray(.sv_matrix(c(1, NaN)), out2, arrowtype = arrow::int32()),
                 "without changing them")
    expect_error(writeCoordArray(.sv_matrix(c(1, 300)), tempfile(), arrowtype = arrow::uint8()),
                 "without changing them")
    # the wider type is the way out
    got <- .sv_read(.sv_write(.sv_matrix(c(1.5, NaN)), arrowtype = arrow::float64()))
    expect_identical(as.numeric(got$df$value), c(1.5, NaN))
})

test_that("a slab that the type of the dataset cannot hold is refused when it is appended", {
    grid <- S4Arrays::RegularArrayGrid(c(2L, 2L), c(2L, 1L))
    first <- matrix(c(1, 2, 3, 4), 2L, 2L, dimnames = list(1:2, 1:2))
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    writeCoordArray(first, out, indexcols = c("row", "col"), grid = grid)
    before <- .sv_read(out)

    for (bad in list(c(1.5, 2, 3, 4), c(NaN, 2, 3, 4), c(Inf, 2, 3, 4), c(1e19, 2, 3, 4))) {
        slab <- matrix(bad, 2L, 2L, dimnames = list(1:2, 1:2))
        expect_error(
            writeCoordArray(slab, out, indexcols = c("row", "col"), grid = grid,
                            append = TRUE, along = 2L, offset = 2L, group_offset = 2L),
            "without changing them")
    }
    # whole numbers append, and what was there is as it was
    ok <- matrix(c(5, 6, 7, 8), 2L, 2L, dimnames = list(1:2, 1:2))
    writeCoordArray(ok, out, indexcols = c("row", "col"), grid = grid,
                    append = TRUE, along = 2L, offset = 2L, group_offset = 2L)
    after <- .sv_read(out)
    expect_identical(after$type, before$type)
    expect_identical(as.numeric(after$df$value), as.numeric(1:8))
})

test_that(".isIntegerValued is true only for whole numbers that an integer holds", {
    f <- DuckDBArray:::.isIntegerValued
    expect_true(f(1:3))
    expect_true(f(c(1, 2, NA)))
    expect_true(f(numeric()))
    expect_false(f(c(1, NaN)))
    expect_false(f(c(1, Inf)))
    expect_false(f(c(-Inf, 1)))
    expect_false(f(1.5))
    expect_false(f(1e19))
    expect_false(f(c(TRUE, FALSE)))
    expect_false(f("1"))
    expect_true(f(2^62))
})
