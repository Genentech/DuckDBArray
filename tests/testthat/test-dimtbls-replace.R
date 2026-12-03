# dimtbls<- on a seed or an array returns the same class, not the table.

test_that("dimtbls<- returns the seed and the array it was given", {
    seed <- DuckDBArraySeed(titanic_parquet, datacol = "fate",
                            keycols = dimnames(titanic_array))
    tbls <- DuckDBDataFrame::dimtbls(seed@table)

    seed2 <- seed
    DuckDBDataFrame::dimtbls(seed2) <- tbls
    expect_s4_class(seed2, "DuckDBArraySeed")
    expect_identical(dim(seed2), dim(seed))
    expect_equal(as.array(seed2), titanic_array)

    arr <- DuckDBArray(titanic_parquet, datacol = "fate",
                       keycols = dimnames(titanic_array))
    arr2 <- arr
    DuckDBDataFrame::dimtbls(arr2) <- tbls
    expect_s4_class(arr2, "DuckDBArray")
    expect_identical(dim(arr2), dim(arr))
    expect_equal(as.array(arr2), titanic_array)
})
