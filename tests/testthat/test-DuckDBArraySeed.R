# Tests the basic functions of a DuckDBArraySeed.
# library(testthat); library(DuckDBArray); source("setup.R"); source("test-DuckDBArraySeed.R")

test_that("basic methods work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))
    checkDuckDBArraySeed(seed, titanic_array)
    expect_true(is_sparse(seed))

    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array), type = "double")
    expect_s4_class(seed, "DuckDBArraySeed")
    expect_identical(type(seed), "double")
    expect_identical(length(seed), length(titanic_array))
    expect_identical(dim(seed), dim(titanic_array))
    expect_identical(dimnames(seed), dimnames(titanic_array))
    expect_equal(as.array(seed), titanic_array)

    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array), type = "character")
    expect_s4_class(seed, "DuckDBArraySeed")
    expect_identical(type(seed), "character")
    expect_identical(length(seed), length(titanic_array))
    expect_identical(dim(seed), dim(titanic_array))
    expect_identical(dimnames(seed), dimnames(titanic_array))
})

test_that("basic methods work as expected for a sparse DuckDBArraySeed", {
    seed <- DuckDBArraySeed(sparse_parquet, datacol = "value", keycols = list(dim1 = LETTERS, dim2 = letters, dim3 = month.abb))
    checkDuckDBArraySeed(seed, sparse_array)
    expect_true(is_sparse(seed))

    seed <- DuckDBArraySeed(sparse_parquet, datacol = "value", keycols = list(dim1 = LETTERS, dim2 = letters, dim3 = month.abb), type = "double")
    expect_s4_class(seed, "DuckDBArraySeed")
    expect_identical(type(seed), "double")
    expect_identical(length(seed), length(sparse_array))
    expect_identical(dim(seed), dim(sparse_array))
    expect_identical(dimnames(seed), dimnames(sparse_array))
    expect_equal(as.array(seed), sparse_array)

    seed <- DuckDBArraySeed(sparse_parquet, datacol = "value", keycols = list(dim1 = LETTERS, dim2 = letters, dim3 = month.abb), type = "character")
    expect_s4_class(seed, "DuckDBArraySeed")
    expect_identical(type(seed), "character")
    expect_identical(length(seed), length(sparse_array))
    expect_identical(dim(seed), dim(sparse_array))
    expect_identical(dimnames(seed), dimnames(sparse_array))
})

test_that("DuckDBArraySeed can be cast to a different type", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))
    type(seed) <- "double"
    expected <- titanic_array
    storage.mode(expected) <- "double"
    checkDuckDBArraySeed(seed, expected)

    seed <- DuckDBArraySeed(sparse_parquet, datacol = "value", keycols = list(dim1 = LETTERS, dim2 = letters, dim3 = month.abb))
    type(seed) <- "double"
    expected <- sparse_array
    storage.mode(expected) <- "double"
    checkDuckDBArraySeed(seed, expected)
})

test_that("nonzero functions work for DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))
    checkDuckDBArraySeed(is_nonzero(seed), is_nonzero(titanic_array))
    expect_equal(nzcount(seed), nzcount(titanic_array))

    seed <- DuckDBArraySeed(sparse_parquet, datacol = "value", keycols = list(dim1 = LETTERS, dim2 = letters, dim3 = month.abb))
    checkDuckDBArraySeed(is_nonzero(seed), is_nonzero(sparse_array))
    expect_equal(nzcount(seed), nzcount(sparse_array))
})

test_that("extraction methods work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))

    expect_error(seed[,])

    object <- seed[]
    checkDuckDBArraySeed(object, titanic_array)

    object <- seed[, 2:1, , ]
    expected <- titanic_array[, 2:1, , ]
    checkDuckDBArraySeed(object, expected)

    object <- seed[c(4, 2), , 1, ]
    expected <- titanic_array[c(4, 2), , 1, ]
    checkDuckDBArraySeed(object, expected)

    object <- seed[c(4, 2), , 1, , drop = FALSE]
    expected <- titanic_array[c(4, 2), , 1, , drop = FALSE]
    checkDuckDBArraySeed(object, expected)

    object <- seed[4, 2, 1, 2]
    expected <- as.array(titanic_array[4, 2, 1, 2])
    checkDuckDBArraySeed(object, expected)

    object <- seed[4, 2, 1, 2, drop = FALSE]
    expected <- titanic_array[4, 2, 1, 2, drop = FALSE]
    checkDuckDBArraySeed(object, expected)

    object <- seed[c("1st", "2nd", "3rd"), "Female", "Child", ]
    expected <- titanic_array[c("1st", "2nd", "3rd"), "Female", "Child", ]
    checkDuckDBArraySeed(object, expected)
})

test_that("aperm and t methods work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))

    object <- aperm(seed, c(4, 2, 1, 3))
    expected <- aperm(titanic_array, c(4, 2, 1, 3))
    checkDuckDBArraySeed(object, expected)

    names(dimnames(state.x77)) <- c("index1", "index2")
    seed <- DuckDBArraySeed(state_path, datacol = "value",
                            keycols = lapply(dimnames(state.x77),
                                             function(x) setNames(seq_along(x), x)),
                            dimtbls = state_tables)

    object <- t(seed)
    expected <- t(state.x77)
    expect_s4_class(object, "DuckDBArraySeed")
    expect_identical(type(object), "double")
    expect_identical(length(object), length(expected))
    expect_identical(dim(object), dim(expected))
    expect_identical(dimnames(object)[[1L]], dimnames(expected)[[1L]])
    expect_setequal(dimnames(object)[[2L]], dimnames(expected)[[2L]])
    expect_identical(as.array(object)[, colnames(expected)], expected)
})

test_that("Arith methods work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))

    checkDuckDBArraySeed(seed + sqrt(seed), as.array(seed) + sqrt(as.array(seed)))
    checkDuckDBArraySeed(+ seed, + as.array(seed))
    checkDuckDBArraySeed(seed - 1L, as.array(seed) - 1L)
    checkDuckDBArraySeed(- seed, - as.array(seed))
    checkDuckDBArraySeed(seed * 3.14, as.array(seed) * 3.14)
    checkDuckDBArraySeed(1L / seed, 1L / as.array(seed))
    checkDuckDBArraySeed(3.14 ^ seed, 3.14 ^ as.array(seed))
    checkDuckDBArraySeed(seed %% sqrt(seed), as.array(seed) %% sqrt(as.array(seed)))
    checkDuckDBArraySeed(seed %/% 3.14, as.array(seed) %/% 3.14)
})

test_that("Compare methods work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))

    checkDuckDBArraySeed(seed == sqrt(seed), as.array(seed) == sqrt(as.array(seed)))
    checkDuckDBArraySeed(seed > 1L, as.array(seed) > 1L)
    checkDuckDBArraySeed(seed < 3.14, as.array(seed) < 3.14)
    checkDuckDBArraySeed(1L != seed, 1L != as.array(seed))
    checkDuckDBArraySeed(3.14 <= seed, 3.14 <= as.array(seed))
    checkDuckDBArraySeed(seed >= sqrt(seed), as.array(seed) >= sqrt(as.array(seed)))
})

test_that("Logic methods work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate", keycols = dimnames(titanic_array))

    ## "&"
    x <- seed > 70
    y <- seed < 4000
    checkDuckDBArraySeed(x & y, as.array(x) & as.array(y))

    ## "|"
    x <- seed > 70
    y <- sqrt(seed) > 0
    checkDuckDBArraySeed(x | y, as.array(x) | as.array(y))

    ## "!"
    x <- seed > 70
    checkDuckDBArraySeed(!x, !as.array(x))
})

test_that("show method works for DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate",
                            keycols = dimnames(titanic_array))
    expect_output(show(seed), "DuckDBArraySeed")
    expect_output(show(seed), "sparse")
})

test_that("aperm and t validate their arguments for DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate",
                            keycols = dimnames(titanic_array))
    expect_error(aperm(seed, 1:3), "'perm' must be a permutation")
    expect_error(t(seed), "2-dimensional")
})

test_that("sweep rejects non-zero-filled DuckDBArraySeed", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate",
                            keycols = dimnames(titanic_array))
    seed@fill <- 1L
    expect_error(sweep(seed, 1L, 1:4, "/"), "zero-filled")
})

test_that("Math methods work as expected for a DuckDBArraySeed", {
    names(dimnames(state.x77)) <- c("index1", "index2")
    seed <- DuckDBArraySeed(state_path, datacol = "value",
                            keycols = lapply(dimnames(state.x77),
                                             function(x) setNames(seq_along(x), x)),
                            dimtbls = state_tables)

    income <- seed[, "Income"]
    ikeep <-
      c("Colorado", "Delaware", "Idaho", "Illinois", "Indiana", "Iowa", "Kansas",
        "Maine", "Maryland", "Michigan", "Minnesota", "Missouri", "Montana",
        "Nebraska", "Nevada", "New Hampshire", "North Dakota", "Ohio", "Oregon",
        "Pennsylvania", "South Dakota", "Utah", "Vermont", "Washington", "Wisconsin",
        "Wyoming")
    illiteracy <- seed[ikeep, "Illiteracy"]

    checkDuckDBArraySeed(abs(income), abs(as.array(income)))
    checkDuckDBArraySeed(sqrt(income), sqrt(as.array(income)))
    checkDuckDBArraySeed(ceiling(income), ceiling(as.array(income)))
    checkDuckDBArraySeed(floor(income), floor(as.array(income)))
    checkDuckDBArraySeed(trunc(income), trunc(as.array(income)))

    expect_error(cummax(income))
    expect_error(cummin(income))
    expect_error(cumprod(income))
    expect_error(cumsum(income))

    checkDuckDBArraySeed(log(income), log(as.array(income)))
    checkDuckDBArraySeed(log10(income), log10(as.array(income)))
    checkDuckDBArraySeed(log2(income), log2(as.array(income)))
    checkDuckDBArraySeed(log1p(income), log1p(as.array(income)))

    checkDuckDBArraySeed(acos(illiteracy), acos(as.array(illiteracy)))
    checkDuckDBArraySeed(acosh(income), acosh(as.array(income)))
    checkDuckDBArraySeed(asin(illiteracy), asin(as.array(illiteracy)))
    checkDuckDBArraySeed(asinh(income), asinh(as.array(income)))
    checkDuckDBArraySeed(atan(income), atan(as.array(income)))
    checkDuckDBArraySeed(atanh(illiteracy), atanh(as.array(illiteracy)))

    checkDuckDBArraySeed(exp(income), exp(as.array(income)))
    checkDuckDBArraySeed(expm1(income), expm1(as.array(income)))

    checkDuckDBArraySeed(cos(illiteracy), cos(as.array(illiteracy)))
    checkDuckDBArraySeed(cosh(illiteracy), cosh(as.array(illiteracy)))

    expect_error(cospi(illiteracy))

    checkDuckDBArraySeed(sin(illiteracy), sin(as.array(illiteracy)))
    checkDuckDBArraySeed(sinh(illiteracy), sinh(as.array(illiteracy)))

    expect_error(sinpi(illiteracy))

    checkDuckDBArraySeed(tan(illiteracy), tan(as.array(illiteracy)))
    checkDuckDBArraySeed(tanh(illiteracy), tanh(as.array(illiteracy)))

    expect_error(tanpi(illiteracy))

    checkDuckDBArraySeed(gamma(illiteracy), gamma(as.array(illiteracy)))
    checkDuckDBArraySeed(lgamma(illiteracy), lgamma(as.array(illiteracy)))

    expect_error(digamma(illiteracy))
    expect_error(trigamma(illiteracy))
})

test_that("Special numeric functions work as expected for a DuckDBArraySeed", {
    seed <- DuckDBArraySeed(special_path, datacol = "x", keycols = list(id = letters[1:4]))

    checkDuckDBArraySeed(is.finite(seed), is.finite(as.array(seed)))
    checkDuckDBArraySeed(is.infinite(seed), is.infinite(as.array(seed)))
    checkDuckDBArraySeed(is.nan(seed), is.nan(as.array(seed)))
})

test_that("a dense array has its entries wherever its keys put them", {
    m <- matrix(c(1, 0, 3, 0, 5, 6, 7, 0, 9, 10, 0, 12), 3L, 4L,
                dimnames = list(c("a", "b", "c"), c("w", "x", "y", "z")))
    names(dimnames(m)) <- c("g", "c")
    path <- tempfile(fileext = ".parquet")
    on.exit(unlink(path))
    arrow::write_parquet(data.frame(g = rep(rownames(m), 4L), c = rep(colnames(m), each = 3L),
                                    value = as.vector(m))[as.vector(m) != 0, ], path)
    x <- DuckDBMatrix(path, datacol = "value", keycols = dimnames(m))
    expect_equal(as.matrix(x), m)
    # in an order that is not the order of the keys, and with a key twice absent
    expect_equal(as.matrix(x[c("c", "a"), c("z", "x", "w")]), m[c("c", "a"), c("z", "x", "w")])
    expect_equal(as.array(x[, "y", drop = FALSE]), m[, "y", drop = FALSE])
    # keys without labels, that are not 1 to n
    path2 <- tempfile(fileext = ".parquet")
    on.exit(unlink(path2), add = TRUE)
    arrow::write_parquet(data.frame(g = c(30L, 10L, 20L, 30L), c = c(5L, 5L, 9L, 9L), value = 1:4), path2)
    y <- DuckDBMatrix(path2, datacol = "value", row = "g", col = "c")
    expect_identical(unname(as.matrix(y)), matrix(c(2L, 0L, 1L, 0L, 3L, 4L), 3L, 2L))
    expect_identical(dimnames(y), list(g = c("10", "20", "30"), c = c("5", "9")))
})

test_that("reading the stored entries into memory is held to the limit of a dense array", {
    set.seed(8)
    m <- matrix(0, 40L, 25L)
    m[sample(length(m), 250L)] <- 1:250
    path <- tempfile()
    on.exit(unlink(path, recursive = TRUE))
    writeCoordArray(m, path, indexcols = c("g", "c"), grid = RegularArrayGrid(dim(m), dim(m)))
    x <- DuckDBMatrix(path, datacol = "value", keycols = list(g = 1:40, c = 1:25))

    # 250 entries of 2 indices and a value are 750 values, and the whole array is 3000
    old <- options(DuckDBDataFrame.max_values = 700)
    on.exit(options(old), add = TRUE)
    for (to in c("dgCMatrix", "CsparseMatrix", "COO_SparseArray", "SparseArray", "SVT_SparseArray")) {
        expect_error(as(x, to), class = "duckdbarray_too_large", info = to)
    }
    expect_error(as(x, "dgCMatrix"), "250 stored entries")
    # a block that the caller has chosen is a part of the array, and is not held to it
    block <- SparseArray::extract_sparse_array(x@seed, list(1:5, 1:5))
    expect_identical(dim(block), c(5L, 5L))
    # a subset has fewer entries, and is read
    expect_s4_class(as(x[1:3, 1:3], "dgCMatrix"), "dgCMatrix")

    options(DuckDBDataFrame.max_values = 800)
    expect_equal(unname(as.matrix(as(x, "dgCMatrix"))), m, ignore_attr = TRUE)
    # an array whose cells could not exceed the limit is not counted
    options(DuckDBDataFrame.max_values = 1e6)
    calls <- 0L
    testthat::local_mocked_bindings(nzcount = function(x, ...) { calls <<- calls + 1L; 250 },
                                    .package = "DuckDBArray")
    as(x, "dgCMatrix")
    expect_identical(calls, 0L)
})
