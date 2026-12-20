# The directory of an array write is marked in progress ('_INCOMPLETE') from before
# the first file until the write returns: a write that fails or is killed leaves the
# marker, and a reader refuses the directory.

.marker_path <- function() file.path(tempdir(), paste0("mk_", sample.int(.Machine$integer.max, 1L)))
.marker <- function(path) file.path(path, "_INCOMPLETE")

.marker_matrix <- function() {
    m <- matrix(as.numeric(1:24), 6, 4, dimnames = list(paste0("r", 1:6), paste0("c", 1:4)))
    m[2:3, 1:2] <- 0
    names(dimnames(m)) <- c("index1", "index2")
    m
}

.marker_duckdb <- function(m) {
    d <- do.call(expand.grid, setNames(lapply(dim(m), seq_len), names(dimnames(m))))
    d$value <- as.vector(m)
    d <- d[d$value != 0, ]
    f <- tempfile(fileext = ".parquet")
    arrow::write_parquet(d, f)
    DuckDBMatrix(f, datacol = "value", keycols = lapply(dimnames(m), function(x) setNames(seq_along(x), x)))
}

.read_back <- function(path) {
    tbl <- as.data.frame(arrow::open_dataset(path) |> dplyr::collect())
    out <- matrix(0, 6, 4)
    out[cbind(tbl$index1, tbl$index2)] <- tbl$value
    out
}

test_that("a finished write leaves no marker, on every write path", {
    m <- .marker_matrix()
    dm <- .marker_duckdb(m)
    cases <- list(
        any_single = function(p) writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))),
        any_grid = function(p) writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), c(3L, 2L))),
        duckdb_single = function(p) writeCoordArray(dm, p, grid = RegularArrayGrid(dim(m), dim(m))),
        duckdb_grid = function(p) writeCoordArray(dm, p, grid = RegularArrayGrid(dim(m), c(3L, 2L))))
    for (nm in names(cases)) {
        p <- .marker_path()
        cases[[nm]](p)
        expect_false(file.exists(.marker(p)), info = nm)
        expect_equal(.read_back(p), unname(m), ignore_attr = TRUE, info = nm)
        # no file of the write is the marker's, and the part files are the usual ones
        expect_false(any(grepl("_INCOMPLETE", list.files(p, recursive = TRUE, all.files = TRUE))), info = nm)
        unlink(p, recursive = TRUE)
    }
    # an array with no stored entry is the same
    z <- matrix(0, 3, 2, dimnames = list(paste0("r", 1:3), paste0("c", 1:2)))
    names(dimnames(z)) <- c("index1", "index2")
    p <- .marker_path()
    writeCoordArray(z, p, grid = RegularArrayGrid(dim(z), dim(z)))
    expect_false(file.exists(.marker(p)))
    expect_length(list.files(p, pattern = "[.]parquet$"), 1L)
})

test_that("the marker is there while the files are written, and a write that fails leaves it", {
    m <- .marker_matrix()
    dm <- .marker_duckdb(m)
    seen <- NULL
    p <- .marker_path()
    local_mocked_bindings(
        .writeCoordArray = function(x, path, ...) {
            seen <<- file.exists(file.path(dirname(path), "_INCOMPLETE")) ||
                file.exists(file.path(path, "_INCOMPLETE"))
            dir.create(path, recursive = TRUE, showWarnings = FALSE)
            writeLines("a part of a file", file.path(path, "part-0.parquet"))
            stop("the disk is full")
        }, .package = "DuckDBArray")
    expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))), "the disk is full")
    expect_true(seen)
    expect_true(file.exists(.marker(p)))
    unlink(p, recursive = TRUE)

    p <- .marker_path()
    local_mocked_bindings(
        .writeDuckDBArrayPartitionedWithPartitionBy = function(x, path, ...) {
            seen <<- file.exists(file.path(path, "_INCOMPLETE"))
            dir.create(file.path(path, "index1_group=1"), recursive = TRUE)
            writeLines("a part of a file", file.path(path, "index1_group=1", "data_0.parquet"))
            stop("killed")
        }, .package = "DuckDBArray")
    expect_error(writeCoordArray(dm, p, grid = RegularArrayGrid(dim(m), c(3L, 2L))), "killed")
    expect_true(seen)
    expect_true(file.exists(.marker(p)))
})

test_that("a directory with the marker is refused by a reader, a second write and an append", {
    original <- DuckDBArray:::.writeCoordArray
    m <- .marker_matrix()
    p <- .marker_path()
    local_mocked_bindings(.writeCoordArray = function(x, path, ...) {
        writeLines("a part of a file", file.path(path, "part-0.parquet"))
        stop("killed")
    }, .package = "DuckDBArray")
    expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))), "killed")
    local_mocked_bindings(.writeCoordArray = original, .package = "DuckDBArray")
    expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))), "marked incomplete")
    expect_error(DuckDBArray(p), "marked incomplete")
    expect_true(file.exists(.marker(p)))

    # an append onto a directory that holds the files of a write that did not finish
    dm <- .marker_duckdb(m)
    p2 <- .marker_path()
    s1 <- dm[, 1:2]; s2 <- dm[, 3:4]
    g1 <- RegularArrayGrid(dim(s1), c(3L, 1L)); g2 <- RegularArrayGrid(dim(s2), c(3L, 1L))
    writeCoordArray(s1, p2, grid = g1)
    file.create(.marker(p2))
    before <- list.files(p2, recursive = TRUE, all.files = TRUE)
    expect_error(writeCoordArray(s2, p2, grid = g2, append = TRUE, along = 2L, offset = 2L,
                                 group_offset = dim(g1)[2L]), "_INCOMPLETE")
    expect_identical(list.files(p2, recursive = TRUE, all.files = TRUE), before)
})

test_that("a directory that already holds files is refused, and an empty one is taken", {
    m <- .marker_matrix()
    dm <- .marker_duckdb(m)
    p <- .marker_path()
    dir.create(p)
    writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), c(3L, 2L)))
    before <- list.files(p, recursive = TRUE)
    expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), c(3L, 2L))), "not empty")
    expect_error(writeCoordArray(dm, p, grid = RegularArrayGrid(dim(m), c(3L, 2L))), "not empty")
    expect_identical(list.files(p, recursive = TRUE), before)
})

test_that("an append adds to a marked-free directory, and leaves no marker", {
    m <- .marker_matrix()
    dm <- .marker_duckdb(m)
    p <- .marker_path()
    s1 <- dm[, 1:2]; s2 <- dm[, 3:4]
    g1 <- RegularArrayGrid(dim(s1), c(3L, 1L)); g2 <- RegularArrayGrid(dim(s2), c(3L, 1L))
    writeCoordArray(s1, p, grid = g1)
    writeCoordArray(s2, p, grid = g2, append = TRUE, along = 2L, offset = 2L, group_offset = dim(g1)[2L])
    expect_false(file.exists(.marker(p)))
    expect_equal(.read_back(p), unname(m), ignore_attr = TRUE)
})

test_that("a remote path is not marked", {
    expect_null(DuckDBArray:::.claimCoordPath("s3://bucket/array", FALSE))
    expect_identical(DuckDBArray:::.copyIntoMarkedDir("COPY (SELECT 1) TO 'x' (FORMAT PARQUET)"),
                     "COPY (SELECT 1) TO 'x' (FORMAT PARQUET, OVERWRITE_OR_IGNORE true)")
})

test_that("a write that fails before it has written a file leaves the directory as it was", {
    original <- DuckDBArray:::.writeCoordArray
    m <- .marker_matrix()
    p <- .marker_path()
    local_mocked_bindings(.writeCoordArray = function(x, path, ...) stop("refused before a file"),
                          .package = "DuckDBArray")
    expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))), "refused before a file")
    expect_false(file.exists(.marker(p)))
    expect_length(list.files(p, all.files = TRUE, no.. = TRUE), 0L)
    local_mocked_bindings(.writeCoordArray = original, .package = "DuckDBArray")
    writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m)))   # and the write can be made
    expect_equal(.read_back(p), unname(m), ignore_attr = TRUE)
})

test_that("marker cleanup treats the directory name literally", {
    root <- tempfile()
    on.exit(unlink(root, recursive = TRUE))
    path <- file.path(root, "run[1]")
    other <- file.path(root, "run1")
    dir.create(other, recursive = TRUE)
    file.create(.marker(other))

    for (cleanup in list(.releaseCoordPath, .abandonCoordPath)) {
        claim <- .claimCoordPath(path)
        cleanup(claim)
        expect_false(file.exists(.marker(path)))
        expect_true(file.exists(.marker(other)))
    }
})
