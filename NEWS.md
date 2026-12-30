# rpanelauto 1.1.2

Version 1.1.2 corresponds to version 1.2.0 of the Python package pypanelauto
and of the Julia package PanelAuto.jl, and to Stata's `xtarimau` 1.2.2 and
`xtetsu` 1.0.4, which follow forecast 9.1.0.

## Fixed

* `panelauto_forecast()`: with `gaps = "warn"`, `time` follows the last
  observation of the series, as in Python, Julia and Stata; it was counted
  from the first one, too early by the number of missing periods.

# rpanelauto 1.1.0

Version 1.1.0 brings `panelauto()` closer to Stata's `xtarimau` and adds
forecasting, backcasting and error handling. The arguments of 1.0.0 keep
their positions, so unnamed arguments still reach `estimate`; the new ones
follow `...` and must be named. Behavior changes for existing code: a
missing `estimate` uses `forecast::auto.arima` (it was an error), the model
records gain an `error` component, the `ts` of a series starts at its first
time value instead of 1, and unequally spaced time values give a warning
(whole numbers at frequency 1 are years, so 2000, 2002, 2004 have gaps; set
`time_step` for other grids).

The summaries of `auto.arima()` and `ets()` models have the same columns as
those of Stata's `xtarimau` 1.2.0 and `xtetsu` 1.0.0, so that both give the
same tables on the same data.

The preparation of version 1.1.0 — code changes, tests and documentation —
was assisted by Claude (Anthropic), an AI assistant.

## Added
* `as.data.frame()` and `summary()` have an `aicc` column (the AICc of
  `forecast::Arima` and `forecast::ets` fits).
* Exponential smoothing models (`estimate = forecast::ets`): the columns
  `error_type`, `trend`, `damped`, `season`, `m`, `alpha`, `beta`, `gamma`,
  `phi` and `sigma2`, which are left out when no model is an `ets` fit.
  `panelauto_heterogeneity()` describes the dispersion of the components,
  coded as in Stata's `xtetsu` (`error_type` 1 A, 2 M; `trend` and `season`
  0 N, 1 A, 2 M; `damped` 0 or 1).
* `estimate` defaults to `forecast::auto.arima` (when 'forecast' is
  installed), as Stata's `xtarimau` uses `arimaauto`.
* `as.data.frame()` and `summary()` methods: one row per series with the
  ARIMA orders p, d, q, P, D, Q and the period, the constant, the
  log-likelihood, AIC, BIC and numbers of observations and coefficients
  (Stata's `r(models)`); `print()` method.
* `panelauto_heterogeneity()`: the dispersion of the selected orders across
  the panels (replaces Stata's `sdtest`, whose `sdtesti` against a standard
  deviation of 0 is not a meaningful test of selected orders).
* `panelauto_forecast()`: forecasts of all models in one long data frame,
  with prediction intervals.
* `gaps` argument: unequally spaced time values warn (default), stop, or are
  filled with `NA` in the series passed to `estimate`; with `"fill"`, two
  observations in one period or between periods are an error. `time_step`
  sets the length of a period for other grids.
* Grouping dimensions named like an output column (e.g. `p`) appear as
  `group_<name>` in `as.data.frame()` and `panelauto_forecast()`, with the
  prefix repeated while that name is taken, so column names stay unique.
* `panelauto_forecast()` accepts `predict()` methods that return point
  forecasts only (`lower` and `upper` are then `NA`), and returns a typed
  zero-row data frame when no model can be forecast.
* `integer64` time values (package 'bit64') are spaced in exact 64-bit
  arithmetic, also beyond 2^53. With `time_step`, a time off the grid of
  whole steps counts as unequally spaced (exactly for whole numbers and
  `integer64`), and times on the grid are not flagged for the rounding error
  of doubles (e.g. `POSIXct` values 0.1 s apart). Numeric and `integer64`
  times of 2^31 and more (a conservative cutoff of the package) start the
  `ts` at 1, and forecast times are then periods 1, 2, ... `POSIXct` times
  use calendar periods only while each period holds one time; otherwise the
  step is inferred from the series. An inferred step is estimated from the
  runs of single steps, and among the decimals and simple fractions (a
  decimal over 2 to 12, e.g. 1/3 s) within its error the one that keeps every
  time closest to its grid point (gaps included) is taken, with the fewest
  digits on a tie (so 1 ms for POSIXct seconds 1 ms apart, and 1.0001 ms for
  a 1.0001 ms stream) for the spacing check. `gaps = "fill"` needs
  `time_step` for decimal times with an inferred step, since steps that fit
  the same times can count the periods of a gap differently; whole numbers,
  `integer64`, whole seconds and calendar periods are inferred exactly (a
  time only near a whole number, e.g. 2 + 2^-30, or near a period of the
  frequency, e.g. 2 + 2^-22 at frequency 2, counts as decimal), and the
  spacing message then points to `time_step`; it recommends `"fill"` only
  where filling can work, not for times between periods. The grid
  tolerance for decimal times grows with the length of the series, as grids
  accumulated in doubles drift, up to 1% of a step, but is never less than
  the rounding error of a single time. Numeric times in years at a calendar
  frequency (2 to 366) are computed from their year, so below 1 in
  magnitude (e.g. weeks of year -1, -1 + 50/52) they carry the rounding
  error of 1, at most 1% of a step; other times only their own, so the
  check does not depend on their units.
* The `ts` of each series starts at the first time value (numeric years,
  numeric times such as 2001.25, and `Date`s with frequency 1, 4 or 12).
* `on_error` argument: a failing series stops (default), warns and is kept
  with its error message, or is skipped.
* `reverse` argument: estimate every series in reverse time order, as
  prepared by 'rpanelrev', so that forecasts are backcasts.
* `parallel_panels` (with 'future.apply') and `progress` arguments.
* `keep_models` and `save` arguments: drop the fitted models after their
  summary has been stored, and save the result as an `.rds` file (Stata's
  `export()`).
* The Grunfeld investment data (ten firms, Stata's `webuse grunfeld`) as
  `extdata/grunfeld.csv`. The README (Example 11) and `?panelauto`
  reproduce the R-compatible examples of the help files of Stata's
  `xtarimau` and `xtetsu` on it.

## Fixed
* The arguments of `estimate` are no longer partially matched to those of
  `panelauto()`: `d = 1` of `forecast::auto.arima` was taken for `data` or
  `dimensions` and stopped with "argument matches multiple formal
  arguments". The arguments `data` to `postestimation` now follow `...`;
  unnamed arguments still fill them in their order, so existing calls work
  as before.
* Panels whose grouping values contain periods were combined: the keys
  ("a.b", "c") and ("a", "b.c") formed one group, so one model was fitted to
  two series (also in 1.0.0). Groups are now formed from tuples of integer
  codes, matched exactly on the values, so keys that print alike (subsecond
  times, numbers one machine epsilon apart, `bit64::integer64`
  values) stay separate. Found in an
  external review.

## Infrastructure
* R session files (`.Rproj.user/`, `.Rhistory`) are no longer tracked;
  `.gitignore` added.
* GitHub Actions workflow `R-CMD-check` (macOS, Windows, Ubuntu).

# rpanelauto 1.0.0

* First release.
