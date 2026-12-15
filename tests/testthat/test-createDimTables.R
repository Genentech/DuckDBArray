# Tests for createDimTables.
# library(testthat); library(DuckDBArray); source("setup.R"); source("test-createDimTables.R")

test_that("createDimTables accepts table objects", {
    dtbls <- createDimTables(Titanic,
                             grid = RegularArrayGrid(dim(Titanic), dim(Titanic)))
    expect_length(dtbls, length(dim(Titanic)))
    expect_named(dtbls, names(dimnames(Titanic)))
})

test_that("createDimTables returns named list for single-cell grid", {
    dtbls <- createDimTables(state.x77,
                             grid = RegularArrayGrid(dim(state.x77), dim(state.x77)))
    expect_length(dtbls, 2L)
    expect_named(dtbls, c("index1", "index2"))
})

test_that("createDimTables matches writeCoordArray grid layout", {
    dtbls <- createDimTables(state.x77, grid = state_grid)
    expect_length(dtbls, 2L)
    expect_true(nrow(dtbls[[1L]]) > 0L)
    expect_true(nrow(dtbls[[2L]]) > 0L)
    expect_true("index1_group" %in% colnames(dtbls[[1L]]))
    expect_true("index2_group" %in% colnames(dtbls[[2L]]))
})

test_that("createDimTables rejects non-array inputs", {
    expect_error(createDimTables(1:10), "array-like")
})

test_that("createDimTables gives each index the group of its grid cell", {
    # 7 x 5 x 4 array in cells of 3 x 2 x 4: partial cells at the edges
    x <- array(0, c(7L, 5L, 4L), dimnames = list(a = letters[1:7], b = LETTERS[1:5], c = 1:4))
    grid <- RegularArrayGrid(dim(x), c(3L, 2L, 4L))
    dtbls <- createDimTables(x, grid = grid, grid_suffix = "_g")
    expect_named(dtbls, c("a", "b", "c"))
    expect_identical(names(dtbls$a), "a_g")
    expect_identical(dtbls$a[[1L]], c(1L, 1L, 1L, 2L, 2L, 2L, 3L))
    expect_identical(dtbls$b[[1L]], c(1L, 1L, 2L, 2L, 3L))
    expect_identical(dtbls$c[[1L]], rep(1L, 4L))
    expect_equal(nrow(dtbls$a), 7L)
    # an irregular grid
    grid2 <- ArbitraryArrayGrid(list(c(2L, 7L), 5L, c(1L, 4L)))
    d2 <- createDimTables(x, grid = grid2)
    expect_identical(d2[[1L]][[1L]], c(1L, 1L, rep(2L, 5L)))
    expect_identical(d2[[3L]][[1L]], c(1L, rep(2L, 3L)))
})
