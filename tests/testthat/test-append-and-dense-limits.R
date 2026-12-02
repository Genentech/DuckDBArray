# An append whose offset overlaps what is written, and a dense array that is
# larger than DuckDBDataFrame.max_values.

.openCoord <- function(path, dims) {
    DuckDBMatrix(path, datacol = "value",
                 keycols = list(index1 = seq_len(dims[1L]), index2 = seq_len(dims[2L])))
}

test_that("an append whose offset overlaps the written coordinates is refused", {
    grid <- RegularArrayGrid(c(50L, 4L), c(25L, 2L))
    path <- file.path(tempfile(), "ovl")
    on.exit(unlink(dirname(path), recursive = TRUE))
    writeCoordArray(state.x77[, 1:4], path, grid = grid)
    before <- sort(list.files(path, recursive = TRUE))

    # the slab would start at coordinate 3 and repeat 3 and 4
    expect_error(
        writeCoordArray(state.x77[, 5:8], path, grid = grid, append = TRUE,
                        along = 2L, offset = 2L, group_offset = 2L),
        class = "duckdbarray_append_error")
    expect_error(
        writeCoordArray(state.x77[, 5:8], path, grid = grid, append = TRUE,
                        along = 2L, offset = 2L, group_offset = 2L),
        "already written|already there")
    expect_identical(sort(list.files(path, recursive = TRUE)), before)

    # the right offset appends, once
    writeCoordArray(state.x77[, 5:8], path, grid = grid, append = TRUE,
                    along = 2L, offset = 4L, group_offset = 2L)
    x <- .openCoord(path, c(50L, 8L))
    expect_identical(dim(x), c(50L, 8L))
    expect_equal(unname(as.matrix(x)), unname(state.x77))
})

test_that("a dense array larger than DuckDBDataFrame.max_values is refused before it is built", {
    path <- tempfile()
    on.exit(unlink(path, recursive = TRUE))
    m <- matrix(as.numeric(seq_len(3000)), 50L, 60L)
    writeCoordArray(m, path, grid = RegularArrayGrid(dim(m), c(25L, 30L)))
    x <- .openCoord(path, dim(m))

    old <- options(DuckDBDataFrame.max_values = 100)
    on.exit(options(old), add = TRUE)
    # as.matrix() reaches the guard while R selects a method for drop(), which
    # re-wraps the error as a plain one, so the message is what survives there
    expect_error(as.matrix(x), "3,000 values.*max_values")
    expect_error(as.array(x), "3,000 values")
    # the class is on the error of extract_array() itself
    idx <- list(seq_len(50L), seq_len(60L))
    expect_error(S4Arrays::extract_array(x@seed, idx), class = "duckdbarray_too_large")
    expect_error(S4Arrays::extract_array(x@seed, idx), class = "duckdbdataframe_too_large")
    # a subset within the limit is fine, and the summaries do not densify
    expect_equal(unname(as.matrix(x[1:5, 1:5])), m[1:5, 1:5])
    expect_equal(sum(x), sum(m))
    expect_equal(as.vector(colSums(x)), as.vector(colSums(m)))

    options(DuckDBDataFrame.max_values = 5e8)
    expect_equal(unname(as.matrix(x)), m)
})
