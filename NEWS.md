# framedf (development version)

* `frame()` is renamed `triage()`, so attaching framedf no longer masks
  `graphics::frame()`.
* `triage()` no longer stops on `Inf`, `-Inf` or `NaN` in a numeric column.
  Pair screens treat them as missing; an infinite value is still counted
  as an outlier.
* `triage()` no longer stops when one column of a pair is constant on the
  rows where both are observed, or when sums of squares overflow. The pair
  is left unscreened.
* Unused factor levels no longer change the result. They made a factor
  look like an identifier, hid categorical associations, reported
  capitalisation variants that do not occur in the data, and stopped the
  clustered-missingness check with an error.
* `POSIXlt` columns are read as temporal.
* `triage()` restores the caller's random-number state on exit. On data
  above `subsample_threshold` it used to leave the generator seeded with
  `seed`.
* `adjustment` must be a character vector naming numeric or logical columns
  of the data; anything else is an error. A value that is not a character
  vector, or a name that is not in the data, used to be ignored without a
  message, so the result was unadjusted.
* `relationships()` gives a clear error for an unknown `min_strength`.
* `relationships()` prints every finding it returns. Weak and negligible
  pairs now have their own sections; they used to be returned while the
  output said that no relationships meet the criteria. A weak group effect,
  drift or categorical association has kind `"weak"` instead of
  `"negligible"`, and an unknown `kind` is an error.
* `anomalies()` returns an empty list, as documented, when nothing is
  flagged.
* A column named like a latitude or longitude is a coordinate whenever
  its values are in degrees (within `[-180, 180]`). A latitude column
  holding values beyond 90 used to be read as a plain measurement, so
  neither the implausible-range check nor the swap check saw it; swapped
  latitude and longitude columns are now reported.
* `relationships()` describes confounded, nonlinear, multi-target and
  categorical-categorical findings with pattern, strength and method; it
  used to print only the `y ~ x` line for them. `anomalies()` describes
  isolated dates and possible coordinate swaps in the same way.
* Nested structure is checked on all rows. Above 50,000 rows it used to be
  checked on a random sample drawn from the caller's random-number stream,
  so the result could change between calls.
* A grouping column is tried as a confounder only when removing its level
  means leaves at least `min_obs` free observations. With nearly as many
  levels as rows the adjusted strength was noise and could produce a
  "confounded" finding by chance.
* In the printed overview the verb agrees with the number of columns:
  "g has categorical levels represented by very few rows", "x occasionally
  exceeds expected totals".
* The pure-R copies of the regression primitives are removed; screening
  always runs on the compiled ones.

# framedf 0.1.0

Initial public release.

## Triage

* `frame()` builds a single triage object from a data frame, infers a
  semantic role for every column, screens all sensible pairs of columns,
  and lists anomalies in one pass.
* Roles: `id`, `admin_index`, `group_id`, `temporal`, `coord_lat`,
  `coord_lon`, `measurement`, `compositional`, `categorical`, `flag`,
  `near_constant`, `constant`, `unknown`.

## Reader functions

* `print.frame_df()`: narrative overview with **Structure**,
  **Relationships**, **Anomalies**, and **Ignored** sections. Output is
  qualitative; no raw test statistics in the default view.
* `relationships()`: relationships grouped into **meaningful**,
  **suspicious**, **structural**, and **ignored** with direction,
  strength, stability, and method per pair.
* `anomalies()`: per-column oddities grouped by pattern.
* `details()`: analysis mode, column roles, skipped rules, backend.

## Screening

* Numeric × numeric: simple OLS, optionally residualised against an
  adjustment set via `adjustment = c(...)`.
* Two-stage progressive subsampling for large data: a small probe
  sample drops obviously weak pairs, surviving pairs are confirmed on a
  larger sample. Stability tier (`high` / `medium` / `low`) reflects
  agreement across passes.
* Categorical × numeric: one-way analysis-of-variance summaries with
  eta squared. Strong group effects on identifier-like categoricals are
  flagged as **suspicious** (possible observer effect).
* Temporal × spatial drift: a dedicated check that surfaces sampling
  designs where coordinates move systematically with time.
* Compositional pairs: cover-like columns whose pairwise sum is stable
  are flagged as **structural** (constrained complement).

## Anomalies

* Tukey-fence outliers and moment-based skew on continuous columns.
* Implausible coordinate ranges (latitude / longitude bounds).
* Compositional totals that exceed the inferred 0–1 or 0–100 scale.
* Inconsistent capitalisation in categorical columns.
* Very rare categorical levels (configurable via `min_level_n`).

## Tunables

* `framedf_settings()` exposes every threshold:
  `min_obs`, `strong_threshold`, `moderate_threshold`, `weak_threshold`,
  `near_constant_ratio`, `id_unique_ratio`, `skew_threshold`,
  `subsample_threshold`, `subsample_probe`, `subsample_confirm`,
  `compositional_cv`, `observer_min_levels`, `min_level_n`, `seed`.

## Backend

* C++ primitives (Rcpp) for `lm_simple`, `residualize`, and
  `group_summary`. Falls back to pure-R implementations when the shared
  library is not loaded.
