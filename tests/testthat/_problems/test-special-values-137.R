# Extracted from test-special-values.R:137

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "DuckDBArray", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
.sv_matrix <- function(v, nr = 2L, nc = 3L) {
    m <- matrix(0, nr, nc)
    m[seq_along(v)] <- v
    dimnames(m) <- list(seq_len(nr), seq_len(nc))
    m
}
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

# test -------------------------------------------------------------------------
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
ok <- matrix(c(5, 6, 7, 8), 2L, 2L, dimnames = list(1:2, 1:2))
writeCoordArray(ok, out, indexcols = c("row", "col"), grid = grid,
                    append = TRUE, along = 2L, offset = 2L, group_offset = 2L)
