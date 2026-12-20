# Get a cohort object from the global environment or an RDS lock file

Looks up a named cohort object in `.GlobalEnv` (returning it if found)
and otherwise falls back to reading `rds_file_1L` from `lock_dir_1L` via
[`readRDS()`](https://rdrr.io/r/base/readRDS.html).

## Usage

``` r
get_cohort_obj(obj_name_1L, rds_file_1L, lock_dir_1L = NULL)
```

## Arguments

- obj_name_1L:

  Length-1 character name of the object to look up in `.GlobalEnv`
  (e.g., `"aus_rev_allp"` or `"intl_fix3"`).

- rds_file_1L:

  Length-1 character filename (or relative path within `lock_dir_1L`) of
  the fallback `.rds` file to read if the object is not found in
  `.GlobalEnv`.

- lock_dir_1L:

  Optional length-1 character path to the directory containing
  `rds_file_1L` (default `NULL`; skipped when `NULL` or `""`).

## Value

The retrieved cohort object from `.GlobalEnv` (or its search path) or
from `file.path(lock_dir_1L, rds_file_1L)`, or `NULL` if neither exists.
