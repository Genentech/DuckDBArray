# Extracted from test-write-marker.R:113

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "DuckDBArray", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
.marker_path <- function() file.path(tempdir(), paste0("mk_", sample.int(.Machine$integer.max, 1L)))
.marker <- function(path) file.path(path, "_INCOMPLETE")
.marker_matrix <- function() {
    m <- matrix(as.numeric(1:24), 6, 4, dimnames = list(paste0("r", 1:6), paste0("c", 1:4)))
    m[2:3, 1:2] <- 0
    names(dimnames(m)) <- c("index1", "index2")
    m
}
.marker_duckdb <- function(m) {
    d <- do.call(expand.grid, c(dimnames(m), stringsAsFactors = FALSE))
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

# test -------------------------------------------------------------------------
m <- .marker_matrix()
dm <- .marker_duckdb(m)
p <- .marker_path()
s1 <- dm[, 1:2]
s2 <- dm[, 3:4]
g1 <- RegularArrayGrid(dim(s1), c(3L, 1L))
g2 <- RegularArrayGrid(dim(s2), c(3L, 1L))
writeCoordArray(s1, p, grid = g1)
