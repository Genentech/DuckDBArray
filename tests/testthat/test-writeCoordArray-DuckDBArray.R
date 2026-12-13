# Tests for writeCoordArray,DuckDBArray (SQL COPY fast path).
# library(testthat); library(DuckDBArray); source("setup.R"); source("test-writeCoordArray-DuckDBArray.R")

.newCoordPath <- function(label) {
    path <- file.path(tempdir(), paste0("ddb_", label, "_", sample.int(.Machine$integer.max, 1L)))
    dir.create(path, recursive = TRUE)
    path
}

.rebuildMatrixFromCoord <- function(tbl, template) {
    mat <- matrix(0, nrow = nrow(template), ncol = ncol(template),
                  dimnames = dimnames(template))
    if (nrow(tbl) > 0L) {
        storage.mode(mat) <- typeof(template)
        mat[cbind(tbl$index1, tbl$index2)] <- tbl$value
    }
    mat
}

test_that("writeCoordArray,DuckDBArray round-trips a matrix (single-cell grid)", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    path <- .newCoordPath("single")
    grid <- RegularArrayGrid(dim(state.x77), dim(state.x77))
    writeCoordArray(pqmat, path, grid = grid)

    expect_true(dir.exists(path))
    expect_gte(length(list.files(path, pattern = "\\.parquet$", recursive = TRUE)), 1L)
    tbl <- as.data.frame(arrow::open_dataset(path) |> dplyr::collect())
    expect_equal(.rebuildMatrixFromCoord(tbl, state.x77), state.x77)
})

test_that("writeCoordArray,DuckDBArray round-trips a matrix (multi-cell grid)", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    path <- .newCoordPath("multi")
    grid <- RegularArrayGrid(dim(state.x77), c(10L, 4L))
    writeCoordArray(pqmat, path, grid = grid)

    row_dirs <- list.dirs(path, recursive = FALSE, full.names = FALSE)
    expect_equal(sort(row_dirs), paste0("index1_group=", 1:5))
    tbl <- as.data.frame(arrow::open_dataset(path) |> dplyr::collect())
    expect_true(all(c("index1", "index2", "value",
                      "index1_group", "index2_group") %in% names(tbl)))
    expect_equal(.rebuildMatrixFromCoord(tbl, state.x77), state.x77)
})

test_that("writeCoordArray,DuckDBArray respects dimtbls during partitioned write", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)),
                          dimtbls = state_tables)
    path <- .newCoordPath("dimtbls")
    grid <- RegularArrayGrid(dim(state.x77), c(10L, 4L))
    writeCoordArray(pqmat, path, grid = grid)

    tbl <- as.data.frame(arrow::open_dataset(path) |> dplyr::collect())
    expect_equal(.rebuildMatrixFromCoord(tbl, state.x77), state.x77)
})

test_that("writeCoordArray,DuckDBArray infers schema from DuckDB column types", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    path <- .newCoordPath("schema_probe")
    writeCoordArray(pqmat, path,
                    grid = RegularArrayGrid(dim(state.x77), dim(state.x77)))
    types <- vapply(list.files(path, pattern = "\\.parquet$", full.names = TRUE),
                    function(f) {
                        sch <- arrow::schema(arrow::read_parquet(f, as_data_frame = FALSE))
                        sch$GetFieldByName("value")$type$ToString()
                    }, character(1L))
    expect_true(all(types == "double"))
})

# the DuckDB fast path must type the index columns from the pre-computed
# idxtypes (max_dim-aware) rather than inferring from the remapped indices, so a
# pinned-wide index (and, on a > 2^31 offset, a double index) does not narrow /
# overflow differently from the R write path.
.f4IndexType <- function(path, column) {
    f <- list.files(path, pattern = "parquet$", recursive = TRUE,
                    full.names = TRUE)[1L]
    arrow::ParquetFileReader$create(f)$GetSchema()$
        GetFieldByName(column)$type$ToString()
}

test_that("fast path types the index from max_dim (idxtypes honored, not inferred)", {
    skip_if_not_installed("arrow")
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    path <- .newCoordPath("f4-maxdim")
    # Row axis pinned to 70000 (int32) though its 50 values alone infer uint8.
    writeCoordArray(pqmat, path,
                    grid = RegularArrayGrid(dim(state.x77), c(10L, 4L)),
                    max_dim = c(70000L, 8L))
    expect_identical(.f4IndexType(path, "index1"), "int32")
})

test_that("fast path types the index from a > 2^31 max_dim (no float64/overflow)", {
    skip_if_not_installed("arrow")
    names(dimnames(state.x77)) <- c("index1", "index2")
    pqmat <- DuckDBMatrix(state_path, datacol = "value",
                          keycols = lapply(dimnames(state.x77),
                                           function(x) setNames(seq_along(x), x)))
    path <- .newCoordPath("f4-bigdim")
    # Declare axis 2 larger than the 32-bit range.
    writeCoordArray(pqmat, path,
                    grid = RegularArrayGrid(dim(state.x77), c(10L, 4L)),
                    max_dim = c(nrow(state.x77), 3e9 + ncol(state.x77)))
    expect_identical(.f4IndexType(path, "index2"), "uint32")
})

# the DuckDB fast-path append (COPY ... PARTITION_BY into an existing hive
# dataset) must write new files alongside the existing parts (via the APPEND
# option) instead of failing "directory not empty".
test_that("fast path append round-trips a second slab (F9)", {
    skip_if_not_installed("arrow")
    names(dimnames(state.x77)) <- c("index1", "index2")
    keys <- lapply(dimnames(state.x77), function(x) setNames(seq_along(x), x))
    pqmat <- DuckDBMatrix(state_path, datacol = "value", keycols = keys)
    slab1 <- pqmat[, 1:4]
    slab2 <- pqmat[, 5:8]

    path <- .newCoordPath("f9-append")
    g1 <- RegularArrayGrid(dim(slab1), c(25L, 1L))
    g2 <- RegularArrayGrid(dim(slab2), c(25L, 1L))
    writeCoordArray(slab1, path, grid = g1)
    writeCoordArray(slab2, path, grid = g2, append = TRUE, along = 2L,
                    offset = ncol(slab1), group_offset = dim(g1)[2L])

    tbl <- as.data.frame(arrow::open_dataset(path) |> dplyr::collect())
    combined <- state.x77[, 1:8]
    expect_equal(.rebuildMatrixFromCoord(tbl, combined), combined)
})

test_that("fast path append past 2^31 keeps the index wide + exact (F9 + F4)", {
    skip_if_not_installed("arrow")
    names(dimnames(state.x77)) <- c("index1", "index2")
    keys <- lapply(dimnames(state.x77), function(x) setNames(seq_along(x), x))
    pqmat <- DuckDBMatrix(state_path, datacol = "value", keycols = keys)
    slab1 <- pqmat[, 1:4]
    slab2 <- pqmat[, 5:8]

    path <- .newCoordPath("f9-bigappend")
    big <- 3e9
    g1 <- RegularArrayGrid(dim(slab1), c(25L, 1L))
    g2 <- RegularArrayGrid(dim(slab2), c(25L, 1L))
    md <- c(nrow(state.x77), big + ncol(state.x77))
    writeCoordArray(slab1, path, grid = g1, max_dim = md)
    writeCoordArray(slab2, path, grid = g2, append = TRUE, along = 2L,
                    offset = big, group_offset = dim(g1)[2L], max_dim = md)

    expect_identical(.f4IndexType(path, "index2"), "uint32")
    tbl <- as.data.frame(arrow::open_dataset(path) |> dplyr::collect())
    expect_false(anyNA(tbl$index2))
    expect_true(max(tbl$index2) > .Machine$integer.max)     # appended slab past 2^31
    expect_equal(nrow(tbl), sum(state.x77[, 1:8] != 0))     # every entry preserved
})

.value_array <- function(m) {
    path <- tempfile()
    writeCoordArray(m, path, indexcols = c("index1", "index2"),
                    grid = RegularArrayGrid(dim(m), dim(m)))
    DuckDBMatrix(path, datacol = "value",
                 keycols = list(index1 = seq_len(nrow(m)), index2 = seq_len(ncol(m))))
}

.field_types <- function(path) {
    fields <- arrow::open_dataset(path)$schema$fields
    setNames(vapply(fields, function(f) f$type$ToString(), ""),
             vapply(fields, function(f) f$name, ""))
}

test_that("a DuckDBArray is written as the type of the values that was asked for", {
    set.seed(6)
    m <- matrix(0, 30L, 20L)
    m[sample(length(m), 150L)] <- sample(1:200, 150L, TRUE)
    x <- .value_array(m)
    for (grid in list(RegularArrayGrid(dim(m), dim(m)), RegularArrayGrid(dim(m), c(15L, 10L)))) {
        info <- length(grid)
        for (case in list(list(arrow::float64(), "double"), list(arrow::uint16(), "uint16"),
                          list(arrow::uint8(), "uint8"), list(arrow::float32(), "float"))) {
            path <- tempfile()
            writeCoordArray(x, path, grid = grid, arrowtype = case[[1L]])
            expect_identical(.field_types(path)[["value"]], case[[2L]], info = paste(info, case[[2L]]))
            got <- DuckDBMatrix(path, datacol = "value", keycols = list(
                index1 = seq_len(nrow(m)), index2 = seq_len(ncol(m))))
            expect_equal(unname(as.matrix(got)), unname(m) + 0, info = paste(info, case[[2L]]))
            unlink(path, recursive = TRUE)
        }
        # when no type is asked for, the values are written as the array has them
        path <- tempfile()
        writeCoordArray(x, path, grid = grid)
        expect_identical(.field_types(path)[["value"]], "int32")
        unlink(path, recursive = TRUE)
    }
})

test_that("a DuckDBArray is not written as a type that would change its values", {
    set.seed(7)
    m <- matrix(0, 10L, 8L)
    m[sample(length(m), 30L)] <- c(1.5, 2.25, 3)
    x <- .value_array(m)
    path <- tempfile()
    expect_error(writeCoordArray(x, path, grid = RegularArrayGrid(dim(m), dim(m)),
                                 arrowtype = arrow::int32()),
                 "cannot be stored as int32 without changing them")
    expect_false(dir.exists(path))
    expect_error(writeCoordArray(x, path, grid = RegularArrayGrid(dim(m), c(5L, 4L)),
                                 arrowtype = arrow::uint8()),
                 "cannot be stored as uint8 without changing them")
    expect_error(writeCoordArray(x, path, grid = RegularArrayGrid(dim(m), dim(m)),
                                 arrowtype = arrow::date32()),
                 "unsupported Arrow type")
    # a whole number that the type holds is written
    ints <- m
    ints[ints != 0] <- 7
    path <- tempfile()
    writeCoordArray(.value_array(ints), path, grid = RegularArrayGrid(dim(m), dim(m)),
                    arrowtype = arrow::uint8())
    expect_identical(.field_types(path)[["value"]], "uint8")
})

test_that("the index of a DuckDBArray written to one file has the type that max_dim gives", {
    x <- .value_array(matrix(c(0, 1, 2, 0, 3, 4), 2L, 3L))
    path <- tempfile()
    writeCoordArray(x, path, grid = RegularArrayGrid(dim(x), dim(x)), max_dim = c(70000L, 70000L))
    expect_identical(unname(.field_types(path)[c("index1", "index2")]), c("int32", "int32"))
    path <- tempfile()
    writeCoordArray(x, path, grid = RegularArrayGrid(dim(x), dim(x)))
    expect_identical(unname(.field_types(path)[c("index1", "index2")]), c("uint8", "uint8"))
})

test_that("a DuckDBArray with no stored entries is written as a file that can be read", {
    m <- matrix(0, 6L, 3L)
    m[4:6, ] <- 1
    x <- .value_array(m)[1:3, ]
    for (type in list(NULL, arrow::uint8())) {
        path <- tempfile()
        writeCoordArray(x, path, grid = RegularArrayGrid(c(3L, 3L), c(3L, 1L)), arrowtype = type)
        files <- list.files(path, pattern = "parquet$", recursive = TRUE)
        expect_identical(files, "part-0.parquet")
        got <- DuckDBMatrix(path, datacol = "value", keycols = list(index1 = 1:3, index2 = 1:3))
        expect_identical(dim(got), c(3L, 3L))
        expect_equal(unname(as.matrix(got)), matrix(0, 3L, 3L))
        expect_identical(unname(.field_types(path)[["value"]]), if (is.null(type)) "int32" else "uint8")
    }
    # an append with nothing to add leaves what is there
    path <- tempfile()
    writeCoordArray(.value_array(m), path, grid = RegularArrayGrid(dim(m), c(3L, 3L)))
    before <- sort(list.files(path, recursive = TRUE))
    writeCoordArray(x, path, grid = RegularArrayGrid(c(3L, 3L), c(3L, 1L)), append = TRUE,
                    along = 1L, offset = 6L, group_offset = 2L)
    expect_identical(sort(list.files(path, recursive = TRUE)), before)
})
