# A Parquet file whose index columns are BIGINT (int64), as any external
# coord_array writer that uses 64-bit integers makes them, must read as the same
# array as one whose index columns are int32.

.i64_truth <- function() {
    m <- matrix(0L, 5, 4, dimnames = list(letters[1:5], LETTERS[1:4]))
    m[cbind(c(1, 3, 5, 2), c(1, 2, 4, 4))] <- c(7L, 8L, 9L, 6L)
    m
}

.i64_matrix <- function(m, int64 = TRUE) {
    df <- data.frame(i = rep(seq_len(nrow(m)), ncol(m)),
                     j = rep(seq_len(ncol(m)), each = nrow(m)),
                     v = as.vector(m))
    df <- df[df$v != 0L, ]
    tb <- arrow::arrow_table(df)
    if (int64) {
        tb$i <- tb$i$cast(arrow::int64())
        tb$j <- tb$j$cast(arrow::int64())
    }
    path <- tempfile(fileext = ".parquet")
    arrow::write_parquet(tb, path)
    stopifnot(identical(tb$schema$GetFieldByName("i")$type$ToString(),
                        if (int64) "int64" else "int32"))
    DuckDBMatrix(path, datacol = "v",
                 keycols = list(i = setNames(seq_len(nrow(m)), rownames(m)),
                                j = setNames(seq_len(ncol(m)), colnames(m))))
}

test_that("a matrix with int64 index columns reads as the dense matrix", {
    m <- .i64_truth()
    x <- .i64_matrix(m)
    expect_equal(unname(as.matrix(x)), unname(m))
    expect_equal(unname(as.matrix(x[2:4, c(2, 4)])), unname(m[2:4, c(2, 4)]))
    expect_equal(unname(as.matrix(x[5:1, c(4, 1)])), unname(m[5:1, c(4, 1)]))
})

test_that("a matrix with int64 index columns coerces to the sparse classes", {
    m <- .i64_truth()
    x <- .i64_matrix(m)
    expect_equal(unname(as.matrix(as(x, "dgCMatrix"))), unname(m))
    expect_equal(unname(as.matrix(as(x, "COO_SparseArray"))), unname(m))
    expect_equal(unname(as.matrix(as(x, "SVT_SparseArray"))), unname(m))
    expect_identical(SparseArray::nzcount(as(x, "COO_SparseArray")), 4L)
})

test_that("int64 index columns give the same results as int32 ones", {
    m <- .i64_truth()
    x32 <- .i64_matrix(m, int64 = FALSE)
    x64 <- .i64_matrix(m, int64 = TRUE)
    expect_identical(as.matrix(x64), as.matrix(x32))
    expect_identical(as(x64, "dgCMatrix"), as(x32, "dgCMatrix"))
    expect_identical(as.vector(rowSums(x64)), as.vector(rowSums(x32)))
    expect_identical(as.vector(colSums(x64)), as.vector(colSums(x32)))
    # the collected index matrix is integer, whatever the stored index type
    coo <- DuckDBArray:::.collectCOO(x64@seed)
    expect_type(coo$nzcoo, "integer")
})

test_that(".match_int always returns plain integers", {
    f <- DuckDBArray:::.match_int
    ident <- 1:5
    expect_identical(f(c(3L, 1L), ident), c(3L, 1L))
    expect_identical(f(bit64::as.integer64(c(3, 1)), ident), c(3L, 1L))
    expect_identical(f(c(3, 1), ident), c(3L, 1L))
    expect_identical(f(bit64::as.integer64(c(30, 10)), c(10L, 20L, 30L)), c(3L, 1L))
    expect_identical(f(bit64::as.integer64(c(30, 99)), c(10L, 20L, 30L)), c(3L, NA))
})
