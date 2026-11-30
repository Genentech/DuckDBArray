# The order in which the entries of an array are written. An array that is not a
# DuckDBArray went to arrow, which split the rows into row groups in the order
# that its threads finished them, so two writes of one array differed, the row
# groups overlapped and nothing could be skipped on a read.

.ord_files <- function(path) sort(list.files(path, "[.]parquet$", recursive = TRUE, full.names = TRUE))

# the row groups of the files under 'path': rows, and the smallest and largest value
# of each of the columns
.ord_row_groups <- function(path) {
    conn <- DuckDBDataFrame::acquireDuckDBConn()
    glob <- paste0(gsub("'", "''", path), "/**/*.parquet")
    DBI::dbGetQuery(conn, sprintf(
        "SELECT file_name, row_group_id, path_in_schema AS col, num_values AS n,
                CAST(stats_min_value AS BIGINT) AS lo, CAST(stats_max_value AS BIGINT) AS hi
         FROM parquet_metadata('%s') WHERE path_in_schema IN ('i', 'j') ORDER BY file_name,
         row_group_id, path_in_schema", glob))
}

.ord_matrix <- function(nr = 1100L, nc = 900L, density = 0.6) {
    set.seed(2)
    m <- Matrix::rsparsematrix(nr, nc, density)
    m@x <- abs(m@x) + 1
    m
}

test_that("two writes of one array are the same files, and the row groups are in order", {
    m <- .ord_matrix()
    out <- c(tempfile(), tempfile())
    on.exit(unlink(out, recursive = TRUE))
    for (p in out) {
        writeCoordArray(m, p, indexcols = c("i", "j"), datacol = "value")
    }
    f1 <- .ord_files(out[1L]); f2 <- .ord_files(out[2L])
    expect_identical(basename(f1), basename(f2))
    expect_identical(unname(tools::md5sum(f1)), unname(tools::md5sum(f2)))

    rg <- .ord_row_groups(out[1L])
    j <- rg[rg$col == "j", ]
    expect_gt(nrow(j), 1L)
    # the row groups have the rows that are asked for, except the last
    expect_true(all(j$n[-nrow(j)] == 491520L))
    # and cover ranges of the second index that do not go back
    expect_true(all(j$lo[-1L] >= j$hi[-nrow(j)]))
    expect_true(all(diff(j$lo) >= 0))
})

test_that("an array is written with every entry, whatever order the entries are written in", {
    m <- .ord_matrix(60L, 50L, 0.4)
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    writeCoordArray(m, out, indexcols = c("i", "j"), datacol = "value", cluster_by = "i")
    got <- do.call(rbind, lapply(.ord_files(out), function(f) as.data.frame(arrow::read_parquet(f))))
    expect_identical(nrow(got), length(m@x))
    back <- Matrix::sparseMatrix(i = as.integer(got$i), j = as.integer(got$j), x = got$value,
                                 dims = dim(m))
    expect_equal(as.matrix(back), as.matrix(m), ignore_attr = TRUE)
})

test_that("cluster_by sorts the entries of an array that is not a DuckDBArray", {
    m <- .ord_matrix(60L, 50L, 0.4)
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    writeCoordArray(m, out, indexcols = c("i", "j"), datacol = "value", cluster_by = "i")
    got <- do.call(rbind, lapply(.ord_files(out), function(f) as.data.frame(arrow::read_parquet(f))))
    expect_false(is.unsorted(got$i))
    # entries with the same i keep the order that they had, which is by j
    expect_false(any(tapply(got$j, got$i, is.unsorted)))
    # the columns together
    out2 <- tempfile()
    on.exit(unlink(out2, recursive = TRUE), add = TRUE)
    writeCoordArray(m, out2, indexcols = c("i", "j"), datacol = "value",
                    cluster_by = c("j", "i"))
    got2 <- do.call(rbind, lapply(.ord_files(out2), function(f) as.data.frame(arrow::read_parquet(f))))
    expect_identical(order(got2$j, got2$i), seq_len(nrow(got2)))
})

test_that("cluster_by sorts the entries of each cell of a grid", {
    m <- .ord_matrix(40L, 30L, 0.5)
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    writeCoordArray(m, out, indexcols = c("i", "j"), datacol = "value",
                    grid = S4Arrays::RegularArrayGrid(dim(m), c(20L, 15L)), cluster_by = "i")
    files <- .ord_files(out)
    expect_gt(length(files), 1L)
    for (f in files) {
        d <- as.data.frame(arrow::read_parquet(f))
        expect_false(is.unsorted(d$i), info = f)
    }
    expect_identical(sum(vapply(files, function(f) nrow(arrow::read_parquet(f)), 1L)), length(m@x))
})

test_that("cluster_by names columns of the write, and nothing else", {
    m <- .ord_matrix(10L, 10L, 0.3)
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    expect_error(writeCoordArray(m, out, indexcols = c("i", "j"), cluster_by = "nope"),
                 "names columns that the write does not have: 'nope'")
    expect_error(writeCoordArray(m, out, indexcols = c("i", "j"), cluster_by = 1L),
                 "must be NULL or a character vector")
    expect_error(writeCoordArray(m, out, indexcols = c("i", "j"), cluster_by = character()),
                 "must be NULL or a character vector")
    expect_false(dir.exists(out))
})

test_that("a part is written as part-0.parquet by every path", {
    m <- .ord_matrix(10L, 10L, 0.3)
    out <- tempfile()
    on.exit(unlink(out, recursive = TRUE))
    writeCoordArray(m, out, indexcols = c("i", "j"), datacol = "value")
    expect_identical(basename(.ord_files(out)), basename(DuckDBDataFrame::parquetPartPath(out, 0L)))
    empty <- tempfile()
    on.exit(unlink(empty, recursive = TRUE), add = TRUE)
    writeCoordArray(matrix(0, 3, 3), empty, indexcols = c("i", "j"), datacol = "value")
    expect_identical(basename(.ord_files(empty)), "part-0.parquet")
})
