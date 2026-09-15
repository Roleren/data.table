# Opt-in large-input audits

These are standalone developer tests, excluded from the normal test runner.
Run against an isolated installation of this fork. Copy this directory to a
scratch disk before compiling the audit-only ALTREP fixture; do not compile in
the checkout or run large tests automatically on CI.

Example after copying here to a scratch directory and changing into it:

```sh
R CMD SHLIB boundary_fixture.c
export DATATABLE_RUN_LONG_TESTS=true
export DATATABLE_LONG_TEST_LIB=/absolute/path/to/isolated/R/library
# Adjust only after checking actual available RAM. Limit below is 16 GiB
# virtual address space, and was used on the 32 GiB development computer.
ulimit -v 16777216
Rscript --vanilla boundary.R
Rscript --vanilla boundary_keys.R
Rscript --vanilla many_groups.R
Rscript --vanilla gc_stress.R
```

Set `TMPDIR` to a directory on the scratch disk before launching R if needed.
The scripts abort unless the opt-in flag is exactly `true`. The fixture is not
part of the package's native code or public API.

- `boundary.R`: two real approximately 8 GiB long integer allocations through
  `rbindlist()`, both single-long-input and multiple-short-input cases. Both
  then traverse the actual allocation in grouped sum. Checks a group with
  2,147,483,648 rows and a distinct representative beyond the short-index limit.
- `boundary_keys.R`: actual 2,147,483,650-row scan using lazy test-only factors,
  integer positions/scores and character CIGAR. Checks that a CIGAR distinction
  first appearing after the limit is preserved. Only fixture storage is lazy;
  the production reducer still visits every row. Not a realistic RAM benchmark.
- `many_groups.R`: 10 million physical input rows and 5 million distinct
  chromosome/position/strand/CIGAR groups, checking every output column against
  independently known expected values.
- `gc_stress.R`: aggressive garbage collection plus recovery after native
  group-limit errors. Small allocations.
- `parallel-factor.R /absolute/path/to/isolated/library`: 10,000,001 rows,
  one and six threads, physical integer/double/logical scores and lazy ALTREP
  scores, NA/NaN handling and malformed factor codes at the level boundary.
  Requires the compiled fixture and the same explicit opt-in environment flag.
- `boundary_factor.R`: three lazy source partitions of 715,827,883 rows,
  each with factor and score. Binding physically allocates both output columns
  (about 16 GiB) and tests identity mappings and reordered levels across the
  INT_MAX boundary, followed by grouped sum. Requires a larger memory allowance
  than the example above: used a 22 GiB virtual-memory limit with about 24 GiB
  available RAM on the development computer. Check available RAM before use;
  do not run this under the example's 16 GiB limit.

The regular regression suite additionally sources `tests/long-input.Rraw`.
It covers factors and mixed levels, CIGAR keys, empty inputs, name alignment,
type promotion, NA/NaN/infinities, integer sum overflow, UTF-8/Latin-1 equality,
random multi-key comparisons, hash resizes, validation failures, capability
queries, rejected operations and errors from direct native calls.

## Old versus new three-partition benchmark

`benchmark_three_parts.R` creates three independent physical partitions of
125 million rows, each with a three-level factor and integer score. The full
boundary-sized two-column case needs more than 32 GiB for inputs plus the
bound object alone and was not safe on the development computer. A pilot at
250 million rows per partition exceeded the original reducer's memory limit.

Set `DATATABLE_OLD_LIB` to an isolated unmodified package library. The new
library uses `DATATABLE_LONG_TEST_LIB` as above. For example, in fresh processes:

```sh
Rscript --vanilla benchmark_three_parts.R old 1 6
Rscript --vanilla benchmark_three_parts.R new 1 6
Rscript --vanilla benchmark_three_parts.R new 2 6
Rscript --vanilla benchmark_three_parts.R old 2 6
```

Arguments are method, repetition identifier, and thread setting. Old binds
partitions 1+2, aggregates, then binds that short result with partition 3 and
aggregates again. New binds all three, then aggregates once. Since this test
is below the row limit, `long=TRUE` forces the same restricted native code
used above it. Setup is excluded; total includes necessary intermediate
cleanup. Every result is checked against independently calculated sums.
Each run writes a small timing CSV in the working directory. Run sequentially
without other heavy work; use an external peak-memory monitor such as
`/usr/bin/time -v`. The new reducer is serial regardless of the thread setting.
