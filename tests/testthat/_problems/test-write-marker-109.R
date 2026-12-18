# Extracted from test-write-marker.R:109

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

# test -------------------------------------------------------------------------
m <- .marker_matrix()
p <- .marker_path()
local_mocked_bindings(.writeCoordArray = function(x, path, ...) {
        writeLines("a part of a file", file.path(path, "part-0.parquet"))
        stop("killed")
    }, .package = "DuckDBArray")
expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))), "killed")
local_mocked_bindings(.writeCoordArray = DuckDBArray:::.writeCoordArray, .package = "DuckDBArray")
expect_error(writeCoordArray(m, p, grid = RegularArrayGrid(dim(m), dim(m))), "marked incomplete")
expect_true(file.exists(.marker(p)))
dm <- .marker_duckdb(m)
p2 <- .marker_path()
s1 <- dm[, 1:2]
s2 <- dm[, 3:4]
g1 <- RegularArrayGrid(dim(s1), c(3L, 1L))
g2 <- RegularArrayGrid(dim(s2), c(3L, 1L))
writeCoordArray(s1, p2, grid = g1)
file.create(.marker(p2))
before <- list.files(p2, recursive = TRUE, all.files = TRUE)
expect_error(writeCoordArray(s2, p2, grid = g2, append = TRUE, along = 2L, offset = 2L,
                                 group_offset = dim(g1)[2L]), "marked incomplete")
