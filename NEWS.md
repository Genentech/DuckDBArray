# DuckDBArray 1.1.11

## Bug fixes

- A write of an array with `writeCoordArray()` marks its directory in progress, `_INCOMPLETE`,
  from before the first file is written until the write returns. A write that fails or is
  killed leaves the marker, so a reader refuses the directory, as it does for a streamed
  resource, where before a killed write of a grid left some of its cells and no sign that the
  others were missing. A directory that already holds files is refused with a message that
  says so, instead of the error of the engine that happened to write first, and an append is
  refused into a directory that carries the marker, since the write before it did not finish.
  A new or empty directory is taken as before. A path on a remote store is not marked.
- A test of the margin statistics (`rowSums()` and the others) no longer assumes which of `NA`
  and `NaN` base R returns for a margin that holds both: R does not guarantee it, and the
  check of release 1.0.9 failed in this test on Linux.

# DuckDBArray 1.1.10

## Bug fixes

- A cell that is not stored is a zero, and an operation that meets a missing or non-finite
  value now gives what base R gives on the dense matrix: `0 * NA` is `NA`, and `0 * NaN`,
  `0 * Inf` and `0 / 0` are `NaN`. `x %*% y` and `y %*% x` with a `y` that has such a value,
  `crossprod()` and `tcrossprod()` of a matrix that stores one, and `crossprod(x, y)` and
  `crossprod(y, x)` left the cells that are not stored out, so `x %*% c(1, Inf)` was `1 Inf`
  where base R gives `NaN Inf` (issue 5; the correction for the products is based on the one
  proposed in pull request 6). A call with a finite operand is computed as before. When `NA`
  and `NaN` reach the same cell the result is `NA`, which base R leaves to the platform.
- `sweep()` left the cells that are not stored at zero where `0 FUN s` is not zero: for
  `"*"` with a `STATS` that is `NA`, `NaN` or infinite, and for `"/"`, `"%/%"` and `"%%"`
  with a `STATS` that is `NA`, `NaN` or zero (`sweep(x, 2, c(2, 0, 3), "/")` gave `0` for a
  column with a zero size factor, where base R gives `NaN`). Those cells are written now.
- `rowVars()`, `colVars()`, `rowSds()` and `colSds()` of a row or column that stores a single
  `Inf` or `-Inf` were `Inf` and are `NaN`, as in base R.
- `log(x, base)` used the natural logarithm for every `base`.
- The statistics of the rows and columns of an array whose cells that are not stored are not
  finite (the result of `x * Inf`, `x * NA` or `x + Inf`) stop with an error of class
  `duckdbarray_nonfinite_fill`. `rowSums()` and `colSums()` failed with an unclear message, and
  `rowMins()`, `colMaxs()`, `rowVars()` and others returned wrong numbers.

## New

- The option `DuckDBArray.implicit_zero_limit` (by default the limit on the values that can be
  collected into R) is the most cells that `sweep()`, `crossprod()` or `tcrossprod()` may write
  for cells that are not stored when they meet a value that is not finite or a zero divisor. A
  call over it stops before it runs, with an error of class
  `duckdbarray_implicit_zero_too_large`, a kind of `duckdbarray_too_large`.

# DuckDBArray 1.1.9

## Bug fixes

- An array stored with 64-bit integer index columns (`BIGINT`) is read correctly. The
  indices were not mapped to positions, so `as.matrix()` of such an array was all zeros
  and the sparse conversions placed the entries wrongly.
- `rowVars()`, `colVars()`, `rowSds()`, `colSds()`, `rowMins()` and the other row and
  column statistics of an array with a `NaN` in it give what matrixStats gives when every
  stored value is the same: DuckDB folded the test for `NaN` away using the file
  statistics, so `rowVars(c(2, NaN, 2))` was `NaN` where `NA` is the value and `rowMins()`
  was 2 where `NaN` is.
- `createDimTables()` works on an `ArbitraryArrayGrid`.

## Performance

- The row and column statistics above are 2 to 3 times faster, as the `NaN` test is one
  expression and not a printed string.
- `x %*% y` with a local `y` sends the values of `y` inline as one statement, not five
  (`runSVD(IrlbaParam())` on a small fixture: 6.3 s to 4.7 s). The values are exact: 17
  significant digits, and `NaN`, `Inf` and `-0` are kept.
- `crossprod()` and `tcrossprod()` compute the upper triangle once and mirror it
  (about 30% faster).
- `writeCoordArray()` of an in-memory sparse array finds its cells with one scan of the
  stored entries, where it made a pass for each cell (about 25% faster), and
  `createDimTables()` builds its tables by vector operations (300 cells: 760 ms to 4 ms).

# DuckDBArray 1.1.8

## Behavior changes

- Reading all the stored entries of an array into memory as a sparse array is held to the
  same limit as turning it into a dense one (`options(DuckDBDataFrame.max_values)`):
  `as(x, "dgCMatrix")`, `"CsparseMatrix"`, `"COO_SparseArray"`, `"SparseArray"` and
  `"SVT_SparseArray"` refuse an array whose entries (two indices and a value for each, for a
  matrix) are more values than that, with an error of class `duckdbarray_too_large` that says
  how many there are. They read whatever the size. An array that could not have that many
  cells is not counted. A block that a caller asks for, as `extract_sparse_array()` with an
  index does, is not held to it.
- `writeCoordArray()` of a DuckDBArray writes the values as the type of `arrowtype`, as it
  does for an array in memory, and `max_dim` gives the type of the indices of a write to one
  file, as it does for several. Both were ignored. A number that the type would change, such
  as 1.5 as an integer, is an error: DuckDB rounds it. A DuckDBArray whose values are stored
  as 8 or 16 bit integers is written as 32-bit integers when no `arrowtype` is given, since
  DuckDBDataFrame 1.1.13 reads them as 32-bit integers.

## Bug fixes

- `%*%`, `crossprod()` and `tcrossprod()` multiply in double, as R does. DuckDB multiplied in
  the type of the values, so 16-bit values such as 60000 overflowed, a logical array had no
  product ("No function matches"), and the product of two
  32-bit floats was rounded to 32 bits, about 2.5e-8 off.
- A DuckDBArray with no stored entries, such as a subset that holds only zeros, is written as
  a directory that can be read. A write to several files produced none, and the directory
  could not be opened. It holds one empty file with the types, as the write of an array in
  memory does.

## Improvements

- `as.matrix()` and `as.array()` of a DuckDBArray put the entries in by position and not by
  the names of the dimensions: 0.72 s to 0.08 s for 1.8 million stored entries.
- The error of a `crossprod()` or `tcrossprod()` that is over `DuckDBArray.gram_pair_limit`
  names the option. The count of pairs is an estimate that does not know how few groups they
  fall into, so a product that the machine has room for can be over it.

## Documentation

- `?writeCoordArray` says how the output is laid out: the group numbers of the hive
  directories start at 1 and only name the groups, the files of an array in memory are
  sorted sample-major, and the files of a DuckDBArray written to several files are not.
- `?DuckDBArraySeed` says that the sums over a margin add duplicate keys, as the coercion to
  `dgCMatrix` does.

# DuckDBArray 1.1.7

## Bug fixes

- A matrix whose keys are integers without labels can be realized, as a
  matrix, an array, a sparse matrix or a result of `rowSums()` and the other
  margins, whatever the values of the keys. A key such as `3` or `7` was read
  as a position and failed with "subscript contains out-of-bounds indices";
  only keys 1 to n worked.
- `%*%`, `crossprod()` and `tcrossprod()` return NA for a sum with a stored NA
  in it, as base R and `dgCMatrix` do. The NA was dropped and a number
  returned. A stored `NaN` gives `NaN`, and a cell that is not stored is still
  zero.

# DuckDBArray 1.1.6

## Bug fixes

- `dimtbls<-` on a `DuckDBArraySeed` and a `DuckDBArray` returns the object that
  was given, with the new tables. It returned the underlying `DuckDBTable`.

# DuckDBArray 1.1.5

## Renamed

- The limit on turning an array into an ordinary array is read with
  `DuckDBDataFrame::maxValues()`, and the option is
  `options(DuckDBDataFrame.max_values)`, which was `DuckDBDataFrame.max_cells`
  in 1.1.4. The old name is not read, and there is no alias. Without the option the
  limit is a quarter of the memory that the session can use, as a number of
  doubles, and not a fixed 5e8, as in DuckDBDataFrame.

# DuckDBArray 1.1.4

## Bug fixes

- `writeCoordArray(append = TRUE)` and the DuckDBArray write path refuse an
  `offset` that is below the last coordinate already written along `along`. The
  slab was written a second time over coordinates that were there, with no
  message (16 distinct coordinates came back as 24 rows). The error has class
  `duckdbarray_append_error` and says what `offset` to use. A correct offset
  is never refused.
- Turning a `DuckDBArray` into an ordinary array (`as.matrix()`, `as.array()`)
  honors `options(DuckDBDataFrame.max_cells)`, as collecting a `DuckDBDataFrame`
  does. A request for more values than the limit is refused before anything is
  allocated, whatever the array stores (class `duckdbarray_too_large` when
  `extract_array()` is called directly; `as.matrix()` shows the message). The
  blocks of a block-wise computation are far below the limit.

## Documentation

- `?DuckDBMatrix-utils` has an Options section for `DuckDBArray.gram_pair_limit`
  and `DuckDBDataFrame.max_cells`.

# DuckDBArray 1.1.3

## Bug fixes

- `sum()`, `min()`, `max()`, `range()`, `any()` and `all()` of a `DuckDBArray`
  returned the value for an array with nothing in it: `sum(x)` was 0, `max(x)`
  was `-Inf`, `min(x)` was `Inf` and `range(x)` was `Inf, -Inf`, with no message,
  for a matrix whose sum is 74. DelayedArray reduces them block by block and the
  blocks of a DuckDBArray came back empty. They are computed in DuckDB, from the
  summaries of the margins, so the array is not read into memory and the values
  that the array does not store are counted as base R counts the zeros of a
  sparse array. `na.rm` is as in base R, further arguments are combined with the
  result (`max(x, 100)`), the sum of an integer array is an integer when it
  fits, and `any()` and `all()` are for an array of logicals. `prod()` of a
  `DuckDBArray` is an error that says so, where it had returned 1.
- `colCounts()` and `rowCounts()` of an array with `na.rm = TRUE` were `NA` for
  a column or row whose only stored value was an `NA`: DuckDB gives `NULL` for
  `countif()` of a group of `NULL`s and not 0. The count is 0 and the fill
  is counted as before.
- An array that is not a `DuckDBArray` was written with the row groups in the
  order in which arrow's threads finished them, so two writes of one array gave
  two files, the row groups held ranges of the index that overlapped, and no row
  group could be skipped on a read. The rows are written in order, so the files
  are the same from one write to the next and the row groups cover separate
  ranges of the sort key.

## New features

- `writeCoordArray()` takes `cluster_by` for an array that is not a
  `DuckDBArray`: a character vector of the names of the index and value columns,
  by which the stored entries of each cell of the grid are sorted before they
  are written. It was only for a `DuckDBArray`, and for any other array it was
  passed to arrow, which stopped on it. A name that is not a column of the write
  is an error that lists the columns.

## Changes

- The part file of an array that is written in one file is named by
  `parquetPartPath()`, as every other writer of the suite names its parts.

# DuckDBArray 1.1.2

## Bug fixes

- `writeCoordArray()` wrote `NaN` as 0, and the infinities and numbers as large
  as 1e19 as the largest integer or as a missing value. The type of the value
  column was taken to be an integer when every value was a whole number, and
  `NaN` and `Inf` were taken to be whole numbers, and `Array$create(x, type =)`
  does not check that the values are the same in the type. An array that has
  `NaN`, `Inf` or `-Inf`, or a number that no integer holds, is written as
  `double`. `NA` stays missing, and an integer or whole-number array keeps the
  narrowest integer type.
- A value is no longer changed to fit a type. When the type is given as
  `arrowtype`, or is the type of the dataset that is appended to, and a value
  does not fit, the write stops and says which values and how to widen the type.
  An append of 1.5 to a dataset of `uint8` wrote 1, and of `NaN` wrote 0, with no
  message. The check is made on the values of each cell of the grid.
- A logical matrix, or an array of `NA` and logical values, is written as
  `bool`. It failed with "Invalid: cannot convert", since `TRUE` and `FALSE`
  were taken to be the whole numbers 1 and 0 of an integer column.

# DuckDBArray 1.1.1

## Significant changes

- `writeCoordArray()` refuses names of the index columns and of the value column
  that it used to rename, and says which names are the problem. Before, two
  names that were equal were made different with `make.unique()`, so
  `indexcols = c("value", "col")` with `datacol = "value"` was written with the
  value column as `value_1`, and a reader that looked for `value` found the
  index. It is now an error when
  - two of the names are the same up to case, as `Row` and `row` are: DuckDB, which
    reads the files, binds a column name without regard to the case of the
    letters A to Z, so a query for one returns the values of the other;
  - an index name is `NA`, empty, `.` or `..`, or has a `/`, a backslash, a
    control character or a `=`, as the name of an index column is also the name of
    a directory (`<index><suffix>=<n>`) when an array is written in a grid;
  - `datacol` is not a single string; or
  - with a grid, the value column is named like the column that holds the grid
    cell of an index, as `row_group` is.

  Names that are not valid R names, as `n cells` and `CD3-positive`, are written
  as they are. Rename the columns that are refused before writing.

# DuckDBArray 0.99.17

## Bug fixes

- `rowSums()`, `colSums()`, `rowMeans()`, `colMeans()`, `rowMaxs()`, `colMaxs()`,
  `rowMins()`, `colMins()`, `rowVars()`, `colVars()`, `rowSds()` and `colSds()`
  on a `DuckDBMatrix` or `DuckDBArray` failed with "formal argument 'fill'
  matched by multiple actual arguments" whenever `fill` was given, even with the
  array's own value, as did `rowCounts()` and `colCounts()`. The methods passed
  the array's `fill` along with the arguments of the call, so a `fill` in the
  call was passed twice. `fill` is now an argument of these methods. It is the
  value of the elements that are not stored, which is a property of the array,
  so a `fill` that equals the array's is accepted and one that differs is an
  error that says so, because a different value would describe a different
  array.
- `rowSums()` and `colSums()` with `na.rm = TRUE` returned `NA` for a margin
  whose stored values are all `NA`, where base R gives 0, and, with a non-zero
  `fill`, lost the contribution of the elements that are not stored. The empty
  sum was `NULL` in SQL. It is now 0, so the sum is that of the fill alone.
- `rowVars()`, `colVars()`, `rowSds()` and `colSds()` returned 0 for a margin
  with one element in which no value is stored, such as a row of a matrix with a
  single column, where base R gives `NA` because a variance needs two values. A
  margin with no stored value has no row in the grouped result and is padded with
  the value of a margin in which every element is the fill. That value is 0 when
  the margin has several elements and is now `NA` when it has one. The number of
  elements is that of the trailing dimensions for the row functions and of the
  leading dimensions for the column functions, so it also holds for an array
  with `dims` greater than 1.
- `rowSums()`, `colSums()`, `rowMeans()`, `colMeans()`, `rowMaxs()`, `colMaxs()`,
  `rowVars()`, `colVars()`, `rowSds()` and `colSds()` did not drop a stored `NaN`
  with `na.rm = TRUE`, as base R does, because SQL aggregates skip `NULL` but
  keep `NaN`. A `NaN` is now treated as missing with `na.rm = TRUE`, as an `NA`
  is. This applies to a floating point column, the only kind that can hold a
  `NaN`.
- With `na.rm = FALSE`, a variance or standard deviation of a margin that holds a
  `NaN` is now `NA`, as `matrixStats` gives, and a minimum is `NaN`, where DuckDB
  orders `NaN` above every number and left the smallest other value. A margin
  that holds both an `NA` and a `NaN` is `NA`; base R gives `NA` or `NaN` for a
  sum or mean of such a margin depending on the order of the values, and this is
  not matched.
- `rowMaxs()`, `colMaxs()`, `rowMins()` and `colMins()` with `na.rm = TRUE`
  returned `NA` for a margin in which no value is left, such as one made only of
  `NA` values. They now return `-Inf` for a maximum and `Inf` for a minimum, as
  base R and `matrixStats` do for an empty set.

## Testing

- New tests check that the margin functions on a `DuckDBMatrix` accept the
  array's own `fill` and reject another one, compare the table-level margin
  functions with a non-zero `fill` against a dense matrix that holds stored `NA`
  values, and check the sums of a margin with only `NA` values. They fail on the
  previous code.
- New tests compare the variances and standard deviations of one-column,
  one-row and all-zero margins, with and without `na.rm`, and of a 3-dimensional
  array with `dims = 2`, against `matrixStats`. They fail on the previous code.
- New tests compare all twelve margin functions with `matrixStats` on matrices
  that hold stored `NaN` and `NA` values, with and without `na.rm`, by row and by
  column, and check the maximum and minimum of a margin with no value left. They
  fail on the previous code.

# DuckDBArray 0.99.16

## Bug fixes

- `rowMeans()`, `colMeans()`, `rowVars()`, `colVars()`, `rowSds()` and
  `colSds()` gave wrong results with `na.rm = TRUE` when the data held stored
  `NA` values. The `NA` values left the sum but not the count, so a mean was
  divided by too many elements, and a variance used the full extent of the
  margin. They now leave the `NA` values out of the count as well, as
  `matrixStats` does. Reported in #1, with a fix proposed by Buyan Khurelbaatar
  in #2 that this change builds on.
- A variance or standard deviation over a margin with fewer than two values
  left, such as a margin that is all `NA`, came back as `NaN`, because DuckDB
  returns `NaN` for `0/0`. It is now `NA`, as in `matrixStats`. The mean of
  such a margin is still `NaN`, which is also what `matrixStats` gives.

## Testing

- New tests compare these six functions with `matrixStats` on matrices with
  stored `NA` values, an all-`NA` margin, and a margin with a single value,
  and compare `NA` and `NaN` exactly. They fail on the previous code.

# DuckDBArray 0.99.15

## Bug fixes

- `.writeEmptyParquet()`/`.writeParquetDataset()` hardcoded
  `compression = "zstd"`, which errors on a "minimal" `arrow` build without
  zstd codec support (see `DuckDBDataFrame`#1). Now use
  `DuckDBDataFrame::resolveParquetCompression()`, which falls back to
  `snappy` (with no compression level, since a level paired with a
  non-zstd codec errors on both DuckDB and `arrow`) when zstd is
  unavailable, and still prefers zstd otherwise.

# DuckDBArray 0.99.14

## Bug fixes

- Fixed two Bioconductor `nebbiolo2` build-report `NOTE`s. Vendored a local
  `.extract_Nindex_from_syscall()` helper (used by the `[` methods for
  `DuckDBArraySeed`, `DuckDBArray`, and `DuckDBMatrix`) instead of calling
  unexported `S4Arrays:::extract_Nindex_from_syscall()`. Replaced unanchored
  `\linkS4class{ArrayGrid}`/`\link{DuckDBTable-class}` Rd cross-references
  (to classes defined in `S4Arrays` and `DuckDBDataFrame` respectively) with
  explicit `\link[pkg]{...}` package anchors.

# DuckDBArray 0.99.13

## Bug fixes

- `.check_gram_size()` (`DuckDBMatrix-utils.R`), the size tripwire run before
  a `crossprod(x)`/`tcrossprod(x)` self-join, called `nzcount(x@seed)` to
  bound the self-join unconditionally. If `x` was itself the lazy,
  uncollected result of a prior `crossprod()`/`tcrossprod()` call (these
  deliberately return a still-lazy `DuckDBMatrix`), `nzcount()` re-executed
  that entire upstream join + GROUP BY, embedded as a subquery, just to
  answer a count, e.g. `G <- tcrossprod(pqmat); tcrossprod(G)` ran `pqmat`'s
  self-join twice. `.check_gram_size()` now first checks a matrix's shape
  (`prod(dim(x))`), which is always a valid, zero-query upper bound on its
  true nonzero count, and only falls back to the real `nzcount()` query when
  that cheap bound alone cannot already prove the operation is within
  budget. On a chained lazy Gram matrix built from a 600 x 100, 20%-dense
  fixture, this measures a 580x-840x median wall-clock speedup for the size
  check alone across repeated runs (15 reps each; see `test-DuckDBMatrix.R`);
  an earlier pass had reported 205x from a single run. Re-measurement (with
  the fixture rewritten under a density-aware `writeCoordArray()` block
  configuration, per the methodology note on the `.marginVars()` entry
  below) found the new path's cost is a pure shape/metadata check with no
  query at all (~0.14 ms, flat across every run and both block
  configurations), so the fix is structural (1 query -> 0 queries) rather
  than throughput-per-row and is insensitive to Parquet partition/row-group
  layout: writing the fixture under corrected vs. uncorrected block settings
  changed the measured speedup only from 813x to 839x, well within run-to-run
  noise (both writes landed in a single partition at this fixture size, so
  this particular case never actually exercised the block-shape distortion
  either way). What *did* move the number run-to-run was ambient DuckDB
  thread count / machine load, which changes how expensive the eliminated
  old-path self-join happens to be (580x-840x across sessions with the new
  path pinned at ~0.14 ms throughout); 205x sits below that range but is the
  same phenomenon, not evidence of a smaller real effect.

## Performance

- `.duckdb_matmult_copy()` (`DuckDBMatrix-utils.R`), used by the `%*%`/
  `crossprod(x, v)`-style matrix-vector product pushdown to register the
  vector operand as a temp table before joining it against the underlying
  data, called `copy_to()` with its defaults (`analyze = TRUE,
  in_transaction = TRUE`), adding an unconditional BEGIN/CREATE TEMP TABLE/
  ANALYZE/COMMIT sequence for a table that is joined exactly once and
  immediately discarded. It now passes `analyze = FALSE, in_transaction =
  FALSE` (both plain pass-through arguments `copy_to()`/
  `db_copy_to.DBIConnection()` already accept, not a new dependency). On the
  fixture sizes measured (a 500 x 400 and a 20000 x 5000 sparse matrix),
  this overhead was a small fraction of total `copy_to()` cost (measured
  1.00-1.04x), so this is primarily a hygiene fix (removing DDL/transaction
  overhead that buys nothing for a single-use table) rather than a
  measurable win at these scales; the benefit should grow with call
  frequency and under lock contention from concurrent matrix-vector
  products, which were not measured here. `dbplyr::copy_inline()` was
  considered as an alternative (avoiding the round trip entirely) and
  rejected per an earlier evaluation: DuckDB's SQL parser re-parsing
  inlined literals was found to cost more than its native zero-copy
  dataframe registration via `copy_to()`, making it slower overall despite
  fewer round trips.
- `.marginVars()`'s `fill != 0` branch (`DuckDBTable-matrixStats.R`, used by
  `rowVars`/`colVars`/`rowSds`/`colSds` on a non-zero-filled `DuckDBArray`/
  `DuckDBMatrix`) was a genuine two-pass query: a `group_by`/`summarize` to
  compute each group's mean, a `left_join` back to the underlying data, and a
  second `group_by`/`summarize` on squared deviations, scanning the
  underlying data twice. It has been generalized to a single query, reusing
  the same `n = COUNT(*)`, `sum_y = SUM(y)`, `S2 = COALESCE(VAR_SAMP(y), 0)`
  native aggregates already used by the (already single-pass) `fill == 0`
  case, and folding in the implicit fill-valued elements analytically via
  the law of total variance. `VAR_SAMP` (DuckDB's numerically stable
  aggregate) is still the sole source of the stored-value variance; no
  hand-rolled sum-of-squares is introduced. On a 2000 x 300, ~60%-dense
  fixture (`fill = 7`, `rowVars`), this measures a 1.6x-1.7x median
  wall-clock speedup over the old two-pass query (15-25 reps; see
  `test-DuckDBTable-matrixStats.R`); on a larger, more realistic single-cell-
  like 20000 x 5000, 2%-dense fixture, 1.8x-1.85x. An earlier pass had
  reported 1.57x from the smaller fixture alone.

## Documentation

- Documented a real, previously-unstated inconsistency: a `DuckDBArraySeed`'s
  `keycols` are implicitly expected to uniquely identify each row (each
  `(i, j)` key combination appears at most once), but this was not written
  down anywhere, and the invariant is not enforced at construction time. If
  it is violated, every materialization path behaves differently: the
  `dgCMatrix` coercion (`DuckDBArray-class.R`'s
  `setAs(..., "dgCMatrix", ...)`, via `Matrix::sparseMatrix(..., repr =
  "C")`) silently SUMS duplicate `(i, j)` entries, while `as.matrix()`,
  `as(x, "COO_SparseArray")`, and `as(x, "SparseArray")` silently keep the
  LAST one. Added a "Keycol uniqueness" section to `?DuckDBArray` and
  `?DuckDBArraySeed`, plus comments at `.collectCOO()` and the `dgCMatrix`
  coercion itself. This is documentation only: `sparseMatrix(...,
  use.last.ij = TRUE)` (to make the `dgCMatrix` path match the others) was
  measured 7-10x slower on the normal, invariant-holding case, and an eager
  duplicate-key guard was measured to cost 159% of the construction it would
  protect; both are an unacceptable cost to guard against a case that is
  supposed to be structurally impossible.

# DuckDBArray 0.99.12

## Bug fixes

- `rowDeviances(x, family = "poisson")`'s sparse path (`.poissonDevianceBlock`,
  `rowDeviances.R`) computed `v * log(v / sz[j])` directly on a `dgCMatrix`'s
  stored values with no zero guard, unlike the dense path three lines above
  it (`ratio[x == 0] <- 1  # so log(1) = 0`). A `dgCMatrix` is not required to
  be `drop0()`'d; an explicitly stored zero hit this unguarded branch as
  `log(0) = -Inf`, so `0 * -Inf = NaN`, which then propagated through
  `rowSums` into that gene's deviance and was silently zeroed by the
  function's own `dev[is.na(dev)] <- 0` cleanup, reporting a plausible-looking
  `0` instead of the correct value. Found while checking BiocDuckDB against
  an independently discovered deviance bug of the same shape in an unrelated
  codebase (stored zeros/saturated counts silently returning 0 instead of the
  correct likelihood). The production `DuckDBMatrix` method was never
  affected: its generated SQL already guards both families with
  `if (value > 0) ... else 0`, so it never evaluates `log(0)`. Only an
  in-memory `dgCMatrix` with an explicitly stored zero (never produced by
  `as(x, "dgCMatrix")` from a dense matrix, but not excluded by the class
  itself) could trigger this. A swept check of every other sparse/dense
  statistical computation in the BiocDuckDB suite (`scran.R`, `scuttle.R`,
  the matrix-stats files) found no other instance of this pattern; it is an
  isolated case, not a systemic one, since `rowDeviances.R` is the only file
  in the suite that does manual arithmetic on a `dgCMatrix`'s stored-value
  slot rather than pushing the computation down as SQL.

# DuckDBArray 0.99.11

## Bug fixes

- `Ops(DuckDBArray, atomic)`/`Ops(atomic, DuckDBArray)` (`DuckDBArray-utils.R`)
  only ever supported a length-1 `atomic` operand; anything longer fell
  through to `Ops(DuckDBTable, atomic)`'s scalar-only check and errored with
  "can only perform binary operations with a scalar value". This was latent
  but harmless as long as every caller realized a `%*%`/`crossprod` result
  (itself a lazy `DuckDBMatrix` by design, see 0.99.9) before combining it
  with a plain vector. CRAN's `irlba` 2.4.1 (2026-10-05) rewrote its Lanczos
  loop and, while doing so, dropped the `drop()` call that used to wrap
  `mult()`'s result before the subsequent `F <- F - sub` centering step; for
  ordinary dense/sparse matrices this is invisible, since `%*%` already
  returns a realized object, but it left `F` as a lazy `DuckDBMatrix` for
  `DuckDBMatrix` input, so centered SVDs (`BiocSingular::runSVD(center =
  TRUE)`, and anything built on it: `scran::fixedPCA()`,
  `scater::runPCA()`) started failing. Found via BiocDuckDB's
  `DuckDBIrlbaParam`/SVD composition tests immediately after the 2.4.1
  release. Fixed by having these two `Ops` methods realize `e1`/`e2` via
  `as.array()` and hand off to base R whenever the atomic operand isn't a
  true scalar, since elementwise arithmetic between two plain vectors is
  never something base R itself defers.

# DuckDBArray 0.99.10

## Documentation

- Documented `writeCoordArray()`'s partition sizing for large or sparse
  arrays: the `grid = NULL` default (`defaultAutoGrid(COO_SparseArray(dim(x)))`)
  budgets partitions from `dim(x)` alone, with no sparsity awareness; the
  density correction via `setAutoBlockSize()`/`setAutoBlockShape("scale")`;
  and the hard ceiling on `block.length` (`.Machine$integer.max`) beyond
  which no such tuning can reach a given partition-count target.
  `createDimTables()` cross-references this. Added a matching vignette
  section with a worked example.

# DuckDBArray 0.99.9

## Bug fixes

- `%*%`/`crossprod`/`tcrossprod`'s vector-multiply helpers
  (`.matmult_DuckDBMatrix_vector`/`.matmult_vector_DuckDBMatrix`,
  `DuckDBMatrix-utils.R`) named their `left_join(..., copy = TRUE)` temp
  table via `dplyr`'s default, `dbplyr::unique_table_name()`, which draws its
  "random" 10-character suffix from R's **global RNG stream**, not an
  independent source. Under a caller-seeded RNG, e.g. any reproducible
  analysis that pins `set.seed()` before an iterative solver like `irlba`
  (needed for deterministic SVD results, since `irlba` also draws its
  starting vector from the global RNG when none is supplied), repeated
  `%*%` calls within one Lanczos iteration, or separate calls across a
  session that reset to the same seed, could regenerate the exact same
  "random" table name and collide with a still-live temp table: none of
  these helpers ever drop theirs (matching every other lazy pushdown in this
  file, the result stays an un-executed lazy query, so dropping the source
  temp table on function return would break it before anyone materializes
  the result). Found via BiocDuckDB's SVD composition tests, which pin
  `set.seed()` for reproducibility and hit exactly this collision under a
  full test run. Fixed by copying the small in-memory vector explicitly with
  a monotonic, RNG-independent name (`.duckdb_matmult_copy()`) instead of
  relying on `copy = TRUE`'s naming.

# DuckDBArray 0.99.8

## Bug fixes

- Constructing a `DuckDBArray`/`DuckDBArraySeed`/`DuckDBMatrix` over a
  genuinely `BIGINT`/`HUGEINT`-typed value column no longer crashes with
  `vector: cannot make a vector of mode 'integer64'`. `coltypes()` reports
  `"integer64"` for such columns, and 9 call sites across
  `DuckDBArraySeed-class.R` / `DuckDBArraySeed-matrixStats.R` built the
  seed's structural fill value via `vector(coltypes(...), 1L)`, which errors
  because `"integer64"` is a `bit64` package class name, not a valid
  `vector()` mode. Replaced with a shared `.coltypeFillVector()` helper.
- Fixed a second, related bug this surfaced: `as.matrix()` /
  `extract_array()` on a successfully-constructed `integer64`-valued
  `DuckDBArray` (the standard construction path opens its DuckDB connection
  with `bigint = "integer64"`, see `acquireDuckDBConn()`) silently returned
  garbage values (e.g. `4.94e-324` instead of `1`) rather than erroring.
  `array()` and `[<-` are class-blind and operate on the underlying
  `double` storage only, so they never invoke `bit64`'s
  `as.double.integer64()` conversion; a genuinely `integer64`-classed value
  copied into a plain array reinterprets its raw 64-bit pattern as a double
  instead of converting it. `rowSums()` / `rowCounts()` were unaffected
  (computed via SQL, not R-side materialization). `DuckDBArray` already
  treats `integer64` as double-precision fidelity everywhere else, so
  `extract_array()`, `extract_sparse_array()`, and the COO fast path
  (`.collectCOO()`) now normalize any `integer64`-classed datacol value to
  plain `double` at the point it's materialized from the database, via a
  new `.dropInteger64()` helper, instead of trying to keep a real
  `bit64`-classed value alive through `array()`/`[<-`/`COO_SparseArray()`.
- The `DuckDBArraySeed` `fill` slot is now `"ANY"` (was `"atomic"`), with
  validity enforced via `is.atomic()` (`TRUE` for `integer64` values too)
  rather than the slot's formal class, so a genuine `integer64` fill value
  is accepted.

## Documentation

- `writeCoordArray()`'s `arrowtype` and `max_dim` docs now correctly
  describe the `DuckDBArray` fast-path method: unlike the `ANY` method,
  which infers the narrowest type from the data (or from `dim(x)` for
  index columns) when these are `NULL`, the `DuckDBArray` method does not
  materialize values to compute this; it takes the source's existing
  declared column type as-is. Pass `arrowtype`/`max_dim` explicitly to
  narrow the on-disk type for a `DuckDBArray` source.

# DuckDBArray 0.99.7

## New features

- Added `scanKeycols(path, keycols)`, a convenience function that scans a
  COO Parquet file/dataset for the distinct, sorted values of the named key
  columns and returns them already in the list shape expected by the
  `keycols` argument of `DuckDBArray()`/`DuckDBMatrix()`. Introduced in
  response to Bioconductor review feedback on the introspection example in
  the vignette, which required repeating a manual
  `distinct()`/`arrange()`/`collect()` scan by hand for each key column; the
  sort is pushed down into the query plan rather than done in R after
  collecting. The vignette's "Introspecting a Parquet file you did not
  write" section now uses it.

## Testing

- Added `skip_if_not_installed("sparseMatrixStats")` to the `rowNnzs()`
  tests that exercise a `dgCMatrix` (`test-rowNnzs.R`), which otherwise
  error rather than skip when `sparseMatrixStats`/`DelayedMatrixStats`
  aren't installed, since `MatrixGenerics::rowCounts()` on a `dgCMatrix`
  has no method without one of them.

# DuckDBArray 0.99.6

## Bug fixes

- Removed two duplicate `switch()` case labels ("integer", "double") in
  `.duckdbTypeToArrow()` (`writeCoordArray-types.R`); R's `switch()` only ever
  matches the first occurrence of a label, so the later entries were dead code.
  Both duplicates mapped to the same value as their first occurrence, so this
  is not a behavior change.
- Removed the unused internal helper `.buildTempTableFilter()`.
- `sapply()` calls in `R/DuckDBTable-matrixStats.R` are replaced with
  `lapply()` (where the result's names already came from a named input) or
  `setNames(lapply(...), ...)` (where `sapply()`'s auto-naming of an unnamed
  character-vector input was load-bearing), resolving the corresponding
  `BiocCheck` NOTE with no behavior change.
- The multi-line `paste0()`-built format string in `.check_gram_size()`'s
  error message (`R/DuckDBMatrix-utils.R`) is replaced with two `sprintf()`/
  literal arguments passed directly to `stop()`, which concatenates its `...`
  arguments natively; this resolves the "avoid paste in condition signals"
  NOTE and produces byte-identical message text (verified).

## Documentation

- Benchmarking vignette: the `rowVars()` comparison against a plain
  `dgCMatrix` (which dispatches through `MatrixGenerics` to a method supplied
  by `sparseMatrixStats` or `DelayedMatrixStats`) is now gated on one of those
  optional packages being installed, so the vignette no longer errors when
  neither is available. `rowDeviances()`, DuckDBArray's own generic, is
  unaffected and always runs.
- Introduction vignette: added a section on introspecting a Parquet file's
  columns and key-column value ranges with `arrow::open_dataset()` before
  constructing a `DuckDBArray`/`DuckDBMatrix`, for the case where the file was
  produced by another tool and the key structure isn't already known.

## Testing

- Loading the `airway` Suggests package in `tests/testthat/setup.R` is now
  conditional, and the `test_that()` blocks that use `airway_counts` /
  `airway_counts_path` call `skip_if_not_installed("airway")`. Previously the
  unconditional `data(airway, ...)` call in `setup.R` would fail and abort the
  entire test suite (not just the airway-dependent tests) when `airway` was
  not installed.

# DuckDBArray 0.99.5

## Documentation

- Replaced em dashes with commas or colons in the vignettes.

# DuckDBArray 0.99.4

## Documentation

- Added `URL` and `BugReports` fields to DESCRIPTION.
- Added a package-level man page (`?DuckDBArray`).
- Removed the redundant `library(BiocStyle)` call from the vignettes (the
  `BiocStyle::html_document` output and `::`-qualified helpers apply the style
  without loading the package). Applied suite-wide for consistency with the
  Bioconductor review of DuckDBDataFrame.

# DuckDBArray 0.99.3

## New features

- `writeCoordArray()` / `writeParquet()` for `DuckDBArray` gain a `cluster_by`
  argument: an optional within-partition row ordering (a
  `DuckDBDataFrame::zorder()` / `hilbert()` spec, or a character vector of index
  columns) lowered to the `COPY TO` `ORDER BY` via
  `DuckDBDataFrame::clusterOrderSQL()`. Clustering the COO on a chosen axis (e.g.
  `cluster_by = "<sample index>"`) tightens that axis's row-group zonemaps so a
  range or point query on it prunes row groups, a faithful reorder (the COO is
  order-agnostic on read; no schema, contract, or reader change). Default `NULL`
  keeps the existing index ordering, so output is byte-identical and existing
  goldens are unaffected. Reuses DuckDBDataFrame's single Morton/Hilbert
  generator rather than re-deriving it.

# DuckDBArray 0.99.2

## Bug fixes

- The DuckDB fast-path append now writes new parts into an existing
  hive-partitioned dataset (via the DuckDB `APPEND` copy option) instead of
  failing with "Directory ... is not empty". A second `writeCoordArray(...,
  append = TRUE)` slab is preserved alongside the first, and the combined
  dataset round-trips; previously the fast path supported only a fresh write.

# DuckDBArray 0.99.1

## Bug fixes

- The DuckDB fast write path now types the coordinate-index columns from the
  pre-computed, `max_dim`-aware `idxtypes` (`.buildIndexMappings()`) instead of
  inferring them from the remapped indices. Previously a `> 2^31` along-axis
  offset made the remapped indices a double, which inferred `float64` and
  degraded to a DuckDB `INTEGER` temp column that overflowed; and an append part
  could narrow differently from part 0. The index type now matches the R write
  path and is consistent across parts.

- `writeCoordArray()` accepts a whole-number `max_dim` beyond the 32-bit integer
  range (a coordinate axis larger than ~2.1e9). The validator previously coerced
  `max_dim` via `as.integer()`, overflowing such a dimension to `NA`; it now
  validates integrality without coercion and keeps within-32-bit dims as integer.

# DuckDBArray 0.9.20

## New features

- Fast one-query coercions to concrete sparse-matrix targets:
  `as(x, "dgCMatrix")` / `as(x, "CsparseMatrix")` / `as(x, "COO_SparseMatrix")` /
  `as(x, "COO_SparseArray")` on a `DuckDBArray` / `DuckDBMatrix` now fetch the
  whole COO in a single query and build the target directly, skipping the
  `COO_SparseArray -> SVT_SparseArray` round-trip the default DelayedArray
  coercions pay for (measured ~1.3-1.7x on a cell x gene realize, byte-identical
  to the default). They fall back to the default path when the array is not
  zero-filled, dropped, the wrong rank, or (for `dgCMatrix`) non-numeric, so
  correctness is never traded for speed. Dense `as.matrix` / `as.array` stay on
  the existing (already single-query) path: a direct dense build measured only
  ~1.1x, not worth a separate code path.

## Changes

- The test harness pins DuckDB to a single thread
  (`options(DuckDBDataFrame.threads = 1L)` in `setup.R`) so parallel
  floating-point reductions (`sum` / `var_samp`) accumulate in a fixed order and
  tight-tolerance expectations stay reproducible run-to-run. This is a
  test-only change; real sessions use all cores.

# DuckDBArray 0.9.19

## Changes

- Relicensed under the MIT License.

# DuckDBArray 0.9.18

## Bug fixes

- `crossprod()` and `tcrossprod()` on a `DuckDBMatrix` (the SQL self-join form,
  with no second operand) now raise a clear error before the self-join can
  exhaust memory, instead of silently OOMing on a large matrix. The self-join
  emits roughly `nnz^2 / contracted_dim` intermediate row-pairs before the
  `GROUP BY` can reduce them — quadratic and un-spillable at scale — so a size
  estimate now trips a `stop()` with guidance (subset to highly variable genes,
  or materialize with `as.matrix()`) above a safeguard of 5e8 pairs. The
  threshold is overridable with `options(DuckDBArray.gram_pair_limit = )` on a
  machine with more memory.

# DuckDBArray 0.9.17

## Bug fixes

- The `DuckDBTable` margin statistics (`rowSums`/`colSums`, `rowMeans`/`colMeans`,
  `rowVars`/`colVars`, `rowSds`/`colSds`, `rowMaxs`/`colMaxs`, `rowMins`/`colMins`,
  `rowCounts`/`colCounts`) now honor their `na.rm` argument. Previously `na.rm`
  was accepted but ignored — the statistic always dropped `NA`/`NULL`, diverging
  from the `MatrixGenerics` default of `na.rm = FALSE`. Because SQL aggregate
  functions inherently drop `NULL`, `na.rm = FALSE` is emulated with a per-group
  guard: a group containing any `NULL` yields `NA`. The common `na.rm = TRUE`
  path (and any group without `NULL`s) is unchanged.

# DuckDBArray 0.9.16

## Documentation

- Restructured the vignettes into a user-first set:
  *Introduction to DuckDBArray* (overview and usage),
  *Benchmarking DuckDBArray* (a best-effort comparison against in-memory,
  HDF5Array, and TileDBArray), and
  *Implementing the DuckDBArray backend* (the DelayedArray seed contract and
  SQL translation, for developers).
- The benchmarking vignette renders precomputed results (produced offline by
  `inst/scripts/run_vignette_benchmarks.R`) for both a single-threaded and a
  best-effort-parallel regime, with each backend configured at its best and the
  configuration recorded alongside the numbers.
- Rewrote the README.

## Internal changes

- Added `\value` sections to all exported-object man pages.
- Manual-page examples build objects via their constructors/accessors instead of
  accessing S4 slots with `@`.
