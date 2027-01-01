# rpanelauto — Automatic Estimation on Time Series in Multidimensional Panels

**rpanelauto** applies an automatic time-series estimator, by default `forecast::auto.arima()`, independently to every time series of a multidimensional panel (e.g. country × sector × year), and collects the results: the fitted models, one table of the selected models, the dispersion of the selected orders across the panels, and forecasts with prediction intervals of all series. Any estimator that accepts a `ts` as its first argument can be used, e.g. `forecast::ets()` for exponential smoothing state space models or a user-defined function. The package checks the spacing of the time dimension, handles failing series, estimates in reverse time order for backcasting and can estimate the panels in parallel.

Version 1.1.2 of rpanelauto corresponds to the Stata commands [`xtarimau`](https://github.com/econcz/stata-xtarimau) 1.2.2 (with `arimaauto`'s option `r`) and [`xtetsu`](https://github.com/econcz/stata-xtetsu) 1.0.4, which follow forecast 9.1.0: on the same data, both give the same models, criteria and forecasts except for rounding (see [Correspondence with Stata, Python and Julia](#correspondence-with-stata-python-and-julia)). The same functions exist in Python ([pypanelauto](https://github.com/econcz/pypanelauto)) and Julia ([PanelAuto.jl](https://github.com/econcz/PanelAuto.jl)); to reverse time series and estimate models on the reversed data, see [rpanelrev](https://github.com/econcz/rpanelrev) (Stata: [`xtrevu`](https://github.com/econcz/stata-xtrevu)). Changes between versions are listed in [NEWS.md](NEWS.md).

## Contents

- [Installation](#installation)
- [How rpanelauto Works](#how-rpanelauto-works): [In Plain Terms](#in-plain-terms), [Notation](#notation), [The Algorithm](#the-algorithm)
- [Examples](#examples):
  [1. Automatic ARIMA in a Panel](#1-automatic-arima-in-a-panel),
  [2. Exponential Smoothing in a Panel](#2-exponential-smoothing-in-a-panel),
  [3. Backcasting](#3-backcasting-reverse--true),
  [4. A Single Time Series](#4-a-single-time-series),
  [5. Failing Series](#5-failing-series-on_error),
  [6. A User-Defined Estimator](#6-a-user-defined-estimator-and-keep_models),
  [7. Pre- and Post-Estimation](#7-pre--and-post-estimation),
  [8. Monthly Dates](#8-monthly-dates-frequency--12),
  [9. Gaps](#9-gaps-in-the-time-dimension-gaps),
  [10. Large Panels](#10-large-panels-keep_models-save-parallel_panels),
  [11. The Examples of Stata's xtarimau and xtetsu](#11-the-examples-of-statas-xtarimau-and-xtetsu)
- [User Reference](#user-reference)
- [Warnings and Troubleshooting](#warnings-and-troubleshooting)
- [Correspondence with Stata, Python and Julia](#correspondence-with-stata-python-and-julia)
- [Limitations](#limitations)
- [What's New in 1.1.2](#whats-new-in-112)
- [Citing](#citing) · [Acknowledgments](#acknowledgments) · [Bibliography](#bibliography) · [License](#license)

## Installation

```r
install.packages("rpanelauto")
# development version
# remotes::install_github("econcz/rpanelauto")
```

or, from the conda channel `ilyabolotov`,

```bash
conda install -c ilyabolotov -c conda-forge r-rpanelauto
```

The version on CRAN can be older than the one on GitHub and conda.

The package requires R ≥ 4.3. The default estimator needs [forecast](https://cran.r-project.org/package=forecast); parallel estimation needs [future.apply](https://cran.r-project.org/package=future.apply); 64-bit integer times need [bit64](https://cran.r-project.org/package=bit64). All are suggested, not required.

## How rpanelauto Works

### In Plain Terms

In a panel, every unit — a country, a firm, a product — has its own time series, and their dynamics usually differ: one series is a random walk, another one is seasonal, a third one has a trend. A single pooled model ignores these differences; fitting one automatic model per series respects them but requires a loop, error handling, a table of the results and forecasts of every series. `panelauto()` does all of this in one call: it splits the panel into its time series, builds a `ts` of each one, runs an automatic estimator such as `forecast::auto.arima()` or `forecast::ets()` on it, and gathers the selected models, the dispersion of their orders across the panels and their forecasts.

### Notation

| Symbol | Meaning | In the package |
|---|---|---|
| g | a group (panel): one combination of the grouping dimensions | all `dimensions` but the last |
| t | time, the last of the dimensions | `dimensions[length(dimensions)]` |
| y_{g,t} | a modeled variable | `vars` |
| f | the frequency (seasonal period) of every `ts` | `frequency` |
| M_g | the model of series g returned by the estimator | `result$models[[i]]$model` |
| p, d, q, P, D, Q | ARIMA orders of M_g (`forecast::Arima` and `stats::arima` fits) | `as.data.frame()` columns |
| E, T, S, φ | ETS error, trend, season and damping of M_g (`forecast::ets` fits) | `error_type`, `trend`, `season`, `damped` |

### The Algorithm

`panelauto(data, vars, dimensions, estimate)` takes a data frame in long format. The **last** element of `dimensions` is the time dimension; the others define the panels (groups). Every combination of the dimensions must identify one observation, and the dimensions must not be missing. Groups are formed from tuples of integer codes matched exactly on the values (not from pasted labels, which can collide), so that keys that print alike (subsecond times, numbers one machine epsilon apart, `bit64::integer64` values) stay separate. For every group and every variable in `vars`:

1. **Time order and spacing.** The observations are ordered by time. The time values are placed on a grid of periods: numeric years and `Date`/`POSIXct` values at a calendar frequency (1, 4, 12) are counted in calendar years, quarters or months; other times use `time_step` or a step inferred from the series. Unequally spaced values warn and are treated as equally spaced (`gaps = "warn"`), stop (`"stop"`) or are filled with `NA` in the missing periods (`"fill"`); values in the same period or between periods cannot be filled.
2. **The series.** A `ts` with the given `frequency` is built; it starts at the first time value (numeric years, numeric times such as 2001.25, and `Date`s at frequency 1, 4 or 12), so that the forecasts have calendar times.
3. **Reverse.** With `reverse = TRUE`, the series is reversed, so that its forecasts are backcasts.
4. **Pre-estimation.** `preestimation(data)` may transform the data of the group (same rows, unchanged dimensions).
5. **Estimation.** `estimate(series, ...)` is called (by default `forecast::auto.arima`). A failure stops the function (`on_error = "stop"`), is kept with its message (`"warn"`) or is skipped (`"skip"`).
6. **Post-estimation.** `postestimation(data, model)` returns `list(data = , model = )`; if it declares an argument `variable`, the name of the current variable is supplied. Variables it adds are collected in `result$data`.
7. **Parallel estimation.** With `parallel_panels = TRUE`, the groups are estimated by `future.apply::future_lapply()` under the user's `future::plan()`; `progress = TRUE` shows a progress bar.

The result is an object of class `"panelauto"` with the transformed data and one record per series (variable, group, model, error). Three functions read it:

- `as.data.frame()` / `summary()`: one row per series with the ARIMA orders p, d, q, P, D, Q, the period, the constant, the log-likelihood, AIC, AICc, BIC, the numbers of observations and coefficients, and — for `ets` fits — the components and smoothing parameters;
- `panelauto_heterogeneity()`: the number of series, of distinct values, the mode and its share, the mean and the standard deviation of every order or component across the panels (the selected orders are discrete, so they are described without a test);
- `panelauto_forecast()`: forecasts of all models in one long data frame, with prediction intervals.

## Examples

The examples use the Grunfeld investment data (Stata's `webuse grunfeld`: ten firms, `company`, `year` 1935–1954, `invest`, `mvalue`, `kstock`), which the package ships as `extdata/grunfeld.csv`; Examples 1 to 10 use its first three firms. The same results are obtained in Stata with the commands shown below each example.

### 1. Automatic ARIMA in a Panel

```r
library(rpanelauto)
grunfeld <- read.csv(system.file("extdata", "grunfeld.csv", package = "rpanelauto"))
d <- data <- grunfeld[grunfeld$company <= 3, c("company", "year", "invest")]

fit <- panelauto(data, vars = "invest", dimensions = c("company", "year"))
summary(fit)
panelauto_forecast(fit, h = 2)
```

```text
Best models for each time series:
                          variable company    class p d q P D Q period constant
variable=invest;company=1   invest       1 fc_model 0 1 0 0 0 0      1     TRUE
variable=invest;company=2   invest       2 fc_model 0 1 0 0 0 0      1    FALSE
variable=invest;company=3   invest       3 fc_model 0 1 0 0 0 0      1    FALSE
                              loglik      aic     aicc      bic nobs ncoef error
variable=invest;company=1 -117.68239 239.3648 240.1148 241.2537   19     1  <NA>
variable=invest;company=2 -116.14031 234.2806 234.5159 235.2251   19     0  <NA>
variable=invest;company=3  -91.46978 184.9396 185.1748 185.8840   19     0  <NA>

Dispersion of the orders across the panels:
  variable order series distinct mode modal_share mean sd
1   invest     p      3        1    0           1    0  0
2   invest     d      3        1    1           1    1  0
...
  variable company step time     mean     lower     upper
1   invest       1    1 1955 1548.232 1309.6214 1786.8418
2   invest       1    2 1956 1609.763 1272.3174 1947.2089
3   invest       2    1 1955  459.300  245.1588  673.4412
4   invest       2    2 1956  459.300  156.4586  762.1414
5   invest       3    1 1955  189.600  131.1492  248.0509
6   invest       3    2 1956  189.600  106.9380  272.2620
```

All three series are random walks; the first has a drift (`constant = TRUE`, one coefficient). In Stata, option `r` of `arimaauto` gives the same models, criteria and forecasts:

```stata
webuse grunfeld, clear
xtarimau invest if company <= 3, r forecast(2) heterogeneity
matrix list r(forecasts)
```

### 2. Exponential Smoothing in a Panel

Any estimator can be passed as `estimate`; for `forecast::ets()` fits, the table has the components and smoothing parameters, and the heterogeneity describes the components (coded `error_type` 1 A, 2 M; `trend` and `season` 0 N, 1 A, 2 M; `damped` 0 or 1).

```r
ets <- panelauto(data, vars = "invest", dimensions = c("company", "year"),
                 estimate = forecast::ets)
as.data.frame(ets)[, c("company", "error_type", "trend", "damped", "season",
                       "alpha", "loglik", "aicc", "bic")]
panelauto_heterogeneity(ets)
panelauto_forecast(ets, h = 2)
```

```text
                          company error_type trend damped season     alpha    loglik
variable=invest;company=1       1          M     N  FALSE      N 0.9998999 -123.5659
variable=invest;company=2       2          A     N  FALSE      N 0.4131415 -123.3349
variable=invest;company=3       3          A     N  FALSE      N 0.9999000  -97.3500
                              aicc      bic
variable=invest;company=1 254.6317 256.1189
variable=invest;company=2 254.1698 255.6570
variable=invest;company=3 202.2000 203.6872
  variable      order series distinct mode modal_share     mean        sd
1   invest error_type      3        2    1   0.6666667 1.333333 0.5773503
2   invest      trend      3        1    0   1.0000000 0.000000 0.0000000
3   invest     damped      3        1    0   1.0000000 0.000000 0.0000000
4   invest     season      3        1    0   1.0000000 0.000000 0.0000000
  variable company step time      mean    lower     upper
1   invest       1    1 1955 1486.6817 836.9042 2136.4593
2   invest       1    2 1956 1486.6817 556.4514 2416.9121
3   invest       2    1 1955  535.8242 315.6355  756.0128
4   invest       2    2 1956  535.8242 297.5839  774.0644
5   invest       3    1 1955  189.5990 129.5452  249.6528
6   invest       3    2 1956  189.5990 104.6744  274.5236
```

The Stata equivalent is `xtetsu`, whose `r(models)` has the same models, `llf`, `aicc` and `bic`:

```stata
xtetsu invest if company <= 3, forecast(2) heterogeneity
```

### 3. Backcasting (`reverse = TRUE`)

With `reverse = TRUE`, every series is estimated in reverse time order, so that the forecasts are backcasts: `step` counts the periods before the first observation (1934, 1933), and `time` is `NA`.

```r
back <- panelauto(data, vars = "invest", dimensions = c("company", "year"),
                  reverse = TRUE)
panelauto_forecast(back, h = 2)
```

```text
  variable company step time     mean       lower     upper
1   invest       1    1   NA 256.0684   17.457193 494.67967
2   invest       1    2   NA 194.5369 -142.910397 531.98410
3   invest       2    1   NA 209.9000   -4.241269 424.04125
4   invest       2    2   NA 209.9000  -92.941483 512.74146
5   invest       3    1   NA  33.1000  -25.350917  91.55091
6   invest       3    2   NA  33.1000  -49.562079 115.76207
```

```stata
xtarimau invest if company <= 3, r reverse forecast(2)
```

To reverse the variables themselves (and to restore the predictions to the original time order), see the companion package [rpanelrev](https://github.com/econcz/rpanelrev) and Stata's `xtrevu`.

### 4. A Single Time Series

Without grouping dimensions, `panelauto()` estimates one series; for a single series, `forecast::auto.arima()` itself is the reference of Stata's `arimaauto, r`:

```r
forecast::auto.arima(AirPassengers)
```

```text
Series: AirPassengers
ARIMA(2,1,1)(0,1,0)[12]

Coefficients:
         ar1     ar2      ma1
      0.5960  0.2142  -0.9819
s.e.  0.0888  0.0880   0.0292

sigma^2 = 132.3:  log likelihood = -504.92
AIC=1017.85   AICc=1018.17   BIC=1029.35
```

```stata
webuse air2, clear
arimaauto air, r period(12)       // ARIMA(2,1,1)(0,1,0,12), LLF -504.924
```

### 5. Failing Series (`on_error`)

A series whose estimation fails stops the function (`on_error = "stop"`, the default), is kept with its error message (`"warn"`) or is left out (`"skip"`). Here the second firm has no observations:

```r
broken <- data
broken$invest[broken$company == 2] <- NA
res <- panelauto(broken, vars = "invest", dimensions = c("company", "year"),
                 on_error = "warn")
as.data.frame(res)[, c("company", "p", "d", "q", "aicc", "error")]
```

```text
Warning message:
Estimation failed for variable=invest;company=2: argument of length 0
                          company  p  d  q     aicc                error
variable=invest;company=1       1  0  1  0 240.1148                 <NA>
variable=invest;company=2       2 NA NA NA       NA argument of length 0
variable=invest;company=3       3  0  1  0 185.1748                 <NA>
```

In Stata, `onerror(warn)` keeps a row with missing values and the return code in column `rc` of `r(models)`.

### 6. A User-Defined Estimator and `keep_models`

`estimate` can be any function of the series; further arguments of `panelauto()` are passed to it. `keep_models = FALSE` drops the fitted models after their summary has been stored (for large panels); `save` writes the result to an `.rds` file.

```r
bic <- panelauto(data, vars = "invest", dimensions = c("company", "year"),
                 estimate = function(series) forecast::auto.arima(series, ic = "bic"),
                 keep_models = FALSE)
as.data.frame(bic)[, c("company", "p", "d", "q", "constant", "bic")]
```

```text
                          company p d q constant      bic
variable=invest;company=1       1 0 1 0     TRUE 241.2537
variable=invest;company=2       2 0 1 0    FALSE 235.2251
variable=invest;company=3       3 0 1 0    FALSE 185.8840
```

```stata
xtarimau invest if company <= 3, r ic(bic)
```

### 7. Pre- and Post-Estimation

`preestimation(data)` transforms the data of a group before the estimation; `postestimation(data, model)` returns `list(data = , model = )`, the data with new variables (e.g. fitted values), which are collected in `result$data`. If `postestimation` declares an argument `variable`, the name of the current variable is supplied, so that several variables can be modeled without overwriting each other's results.

```r
fit <- panelauto(data, vars = "invest", dimensions = c("company", "year"),
                 postestimation = function(data, model, variable) {
                   data[[paste0(variable, "_fit")]] <- as.numeric(fitted(model))
                   list(data = data, model = model)
                 })
head(fit$data, 3)
```

```text
  company year invest invest_fit
1       1 1935  317.6   317.3439
2       1 1936  391.8   379.1316
3       1 1937  410.6   453.3316
```

```stata
xtarimau invest if company <= 3, r post(predict double invest_fit, y)
```

The fitted values agree from the second year; for the first observation of a differenced model, Stata's `predict, y` gives a missing value, while R's `fitted()` gives 317.34.

### 8. Monthly Dates: `frequency = 12`

```r
m <- data.frame(id = rep(1:2, each = 48),
                month = rep(seq(as.Date("2001-01-01"), by = "month",
                                length.out = 48), 2),
                y = c(AirPassengers[1:48], AirPassengers[49:96]))
f <- panelauto(m, "y", c("id", "month"), frequency = 12)
as.data.frame(f)[, c("id", "p", "d", "q", "P", "D", "Q", "period", "aicc")]
panelauto_forecast(f, 2)
```

```text
                id p d q P D Q period     aicc
variable=y;id=1  1 1 1 0 1 1 0     12 246.3708
variable=y;id=2  2 0 1 0 0 1 0     12 262.9068
  variable id step     time     mean    lower    upper
1        y  1    1 2005.000 199.7220 185.8100 213.6339
2        y  1    2 2005.083 206.0561 190.4570 221.6553
3        y  2    1 2005.000 312.0000 292.3204 331.6796
4        y  2    2 2005.083 305.0000 277.1689 332.8311
```

Monthly dates are counted in calendar months, so they are equally spaced, and the `ts` starts in January 2001; `time` is the time of the `ts` (2005.083 = February 2005). Python and Julia give the same models and forecasts, with the times as dates (2005-01-01, 2005-02-01).

### 9. Gaps in the Time Dimension: `gaps`

```r
g <- d[!(d$company == 1 & d$year %in% c(1940, 1941)), ]       # two missing years
panelauto(g, "invest", c("company", "year"))                   # gaps = "warn"
fill <- panelauto(g, "invest", c("company", "year"), gaps = "fill")
as.data.frame(fill)[, c("company", "p", "d", "q", "nobs", "aicc")]
panelauto(g, "invest", c("company", "year"), gaps = "stop")
```

```text
Warning message:
Unequally spaced values of 'year' in group company=1; the series is treated as equally spaced (use gaps = "fill" to insert NA in the missing periods).
                          company p d q nobs     aicc
variable=invest;company=1       1 0 2 1   16 205.4300
variable=invest;company=2       2 0 1 0   19 234.5159
variable=invest;company=3       3 0 1 0   19 185.1748
Error: Unequally spaced values of 'year' in group company=1. Use gaps = "warn" or gaps = "fill".
```

`time_step` sets the length of a period for other grids (e.g. `time_step = 2` for biennial data).

### 10. Large Panels: `keep_models`, `save`, `parallel_panels`

```r
library(future)
plan(multisession, workers = 4)
res <- panelauto(d, "invest", c("company", "year"),
                 parallel_panels = TRUE, progress = TRUE,
                 keep_models = FALSE, save = "grunfeld_models.rds")
as.data.frame(res)              # the summaries are kept
panelauto_forecast(res, 2)      # Error: The models were dropped (keep_models = FALSE).
```

`parallel_panels = TRUE` estimates the groups with `future.apply` under the current `future::plan()` (the results are identical to the sequential ones); `keep_models = FALSE` drops the fitted models after their summary is stored; `save` writes the result to an `.rds` file (Stata: `export()` to a `.ster` file).

### 11. The Examples of Stata's `xtarimau` and `xtetsu`

The R-compatible examples of the Stata help files of [`xtarimau`](https://github.com/econcz/stata-xtarimau) (Examples 6 and 7) and [`xtetsu`](https://github.com/econcz/stata-xtetsu) (Examples 5 and 6) use all ten firms. The Stata command is shown in the comment above each call.

```r
library(rpanelauto)
d  <- read.csv(system.file("extdata", "grunfeld.csv", package = "rpanelauto"))
d3 <- d[d$company <= 3, ]
cols <- c("company", "p", "d", "q", "constant", "aicc")

# xtarimau invest if company <= 3, r forecast(2) heterogeneity
r <- panelauto(d3, "invest", c("company", "year"), estimate = forecast::auto.arima)
as.data.frame(r)[, cols]
panelauto_forecast(r, h = 2)
```

```text
                          company p d q constant     aicc
variable=invest;company=1       1 0 1 0     TRUE 240.1148
variable=invest;company=2       2 0 1 0    FALSE 234.5159
variable=invest;company=3       3 0 1 0    FALSE 185.1748
  variable company step time     mean     lower     upper
1   invest       1    1 1955 1548.232 1309.6214 1786.8418
2   invest       1    2 1956 1609.763 1272.3174 1947.2089
3   invest       2    1 1955  459.300  245.1588  673.4412
4   invest       2    2 1956  459.300  156.4586  762.1414
5   invest       3    1 1955  189.600  131.1492  248.0509
6   invest       3    2 1956  189.600  106.9380  272.2620
```

```r
# xtarimau invest if company <= 3, r reverse forecast(1)
b <- panelauto(d3, "invest", c("company", "year"),
               estimate = forecast::auto.arima, reverse = TRUE)
panelauto_forecast(b, h = 1)         # backcasts of 1934
```

```text
  variable company step time     mean      lower     upper
1   invest       1    1   NA 256.0684  17.457193 494.67967
2   invest       2    1   NA 209.9000  -4.241269 424.04125
3   invest       3    1   NA  33.1000 -25.350917  91.55091
```

```r
# xtarimau invest, r heterogeneity
a <- panelauto(d, "invest", c("company", "year"), estimate = forecast::auto.arima)
panelauto_heterogeneity(a)
```

```text
  variable order series distinct mode modal_share mean        sd
1   invest     p     10        1    0         1.0  0.0 0.0000000
2   invest     d     10        2    1         0.9  1.1 0.3162278
3   invest     q     10        2    0         0.9  0.1 0.3162278
4   invest     P     10        1    0         1.0  0.0 0.0000000
5   invest     D     10        1    0         1.0  0.0 0.0000000
6   invest     Q     10        1    0         1.0  0.0 0.0000000
```

```r
# xtarimau mvalue, r ic(bic)
m <- panelauto(d, "mvalue", c("company", "year"),
               estimate = forecast::auto.arima, ic = "bic")
as.data.frame(m)[, c("company", "p", "d", "q", "constant", "bic")]

# xtarimau invest, r nostepwise approximation(false)
x <- panelauto(d, "invest", c("company", "year"), estimate = forecast::auto.arima,
               stepwise = FALSE, approximation = FALSE)
as.data.frame(x)[, cols]
```

```text
                           company p d q constant      bic
variable=mvalue;company=1        1 0 0 0     TRUE 334.0098
variable=mvalue;company=2        2 0 0 0     TRUE 290.0192
variable=mvalue;company=3        3 0 0 1     TRUE 300.1809
variable=mvalue;company=4        4 0 0 0     TRUE 264.8796
variable=mvalue;company=5        5 0 1 0    FALSE 188.7933
variable=mvalue;company=6        6 0 2 1    FALSE 202.2454
variable=mvalue;company=7        7 0 0 1     TRUE 192.0019
variable=mvalue;company=8        8 0 1 0    FALSE 246.0490
variable=mvalue;company=9        9 1 0 0     TRUE 229.2072
variable=mvalue;company=10      10 0 0 1     TRUE 149.9923
                           company p d q constant      aicc
variable=invest;company=1        1 0 1 0     TRUE 240.11478
variable=invest;company=2        2 3 1 0    FALSE 233.52697
variable=invest;company=3        3 0 1 0    FALSE 185.17485
variable=invest;company=4        4 0 1 0    FALSE 174.12152
variable=invest;company=5        5 0 1 1    FALSE 154.46171
variable=invest;company=6        6 0 2 1    FALSE 135.65604
variable=invest;company=7        7 0 1 0    FALSE 150.75885
variable=invest;company=8        8 3 1 0     TRUE 149.74173
variable=invest;company=9        9 0 1 0    FALSE 144.86933
variable=invest;company=10      10 2 1 0    FALSE  53.47643
```

```r
# xtetsu invest, heterogeneity
e <- panelauto(d, "invest", c("company", "year"), estimate = forecast::ets)
panelauto_heterogeneity(e)

# xtetsu invest if company <= 3, forecast(2) heterogeneity
e3 <- panelauto(d3, "invest", c("company", "year"), estimate = forecast::ets)
as.data.frame(e3)[, c("company", "error_type", "trend", "damped", "season", "aicc")]
panelauto_forecast(e3, h = 2)

# xtetsu invest if company <= 3, reverse forecast(1)
panelauto_forecast(panelauto(d3, "invest", c("company", "year"),
                             estimate = forecast::ets, reverse = TRUE), h = 1)

# xtetsu mvalue, ic(bic) model(ZZN)
em <- panelauto(d, "mvalue", c("company", "year"), estimate = forecast::ets,
                ic = "bic", model = "ZZN")
as.data.frame(em)[, c("company", "error_type", "trend", "damped", "season", "bic")]
```

```text
  variable      order series distinct mode modal_share mean        sd
1   invest error_type     10        2    2         0.6  1.6 0.5163978
2   invest      trend     10        2    0         0.7  0.3 0.4830459
3   invest     damped     10        1    0         1.0  0.0 0.0000000
4   invest     season     10        1    0         1.0  0.0 0.0000000
                          company error_type trend damped season     aicc
variable=invest;company=1       1          M     N  FALSE      N 254.6317
variable=invest;company=2       2          A     N  FALSE      N 254.1698
variable=invest;company=3       3          A     N  FALSE      N 202.2000
  variable company step time      mean    lower     upper
1   invest       1    1 1955 1486.6817 836.9042 2136.4593
2   invest       1    2 1956 1486.6817 556.4514 2416.9121
3   invest       2    1 1955  535.8242 315.6355  756.0128
4   invest       2    2 1956  535.8242 297.5839  774.0644
5   invest       3    1 1955  189.5990 129.5452  249.6528
6   invest       3    2 1956  189.5990 104.6744  274.5236
  variable company step time      mean     lower     upper
1   invest       1    1   NA 322.42009 187.10495 457.73523
2   invest       2    1   NA 209.91454 -10.09629 429.92537
3   invest       3    1   NA  33.10119 -26.95273  93.15511
                           company error_type trend damped season      bic
variable=mvalue;company=1        1          A     N  FALSE      N 340.1646
variable=mvalue;company=2        2          A     N  FALSE      N 296.1741
variable=mvalue;company=3        3          A     N  FALSE      N 307.3912
variable=mvalue;company=4        4          M     N  FALSE      N 271.0340
variable=mvalue;company=5        5          M     N  FALSE      N 205.5754
variable=mvalue;company=6        6          M     A  FALSE      N 225.7080
variable=mvalue;company=7        7          M     N  FALSE      N 196.3025
variable=mvalue;company=8        8          A     N  FALSE      N 267.0186
variable=mvalue;company=9        9          A     N  FALSE      N 233.8289
variable=mvalue;company=10      10          A     N  FALSE      N 156.9615
```

Arguments after `...` (here `ic`, `stepwise`, `approximation` and `model`) are passed to the estimator, as Stata passes the options of `arimaauto` and `etsauto`. Stata's `if` and `in` correspond to subsetting the data frame. The default mode of Stata's `arimaauto` (without `r`), with its HEGY, DF-GLS and KPSS tests, has no counterpart in R.

## User Reference

### `panelauto()`

```r
panelauto(..., data, vars, dimensions, estimate = NULL, frequency = 1,
          preestimation = NULL, postestimation = NULL,
          gaps = c("warn", "stop", "fill"), time_step = NULL,
          on_error = c("stop", "warn", "skip"), reverse = FALSE,
          parallel_panels = FALSE, progress = FALSE,
          keep_models = TRUE, save = NULL)
```

The arguments `data` to `postestimation` follow `...` but may still be given by position: the first unnamed arguments fill them in this order, and further unnamed arguments reach `estimate`. Because they follow `...`, the arguments of `estimate` are never partially matched to them, so that, e.g., `panelauto(d, "invest", c("company", "year"), d = 1)` passes `d = 1` to `forecast::auto.arima`. The arguments `gaps` to `save` must be named.

**Arguments:**
`data` : *data frame*<br>
the data in long format (at least one row).

`vars` : *character*<br>
the numeric variables to model (unique, not dimensions).

`dimensions` : *character*<br>
the grouping dimensions followed by the time dimension; their combinations must be unique and not missing.

`estimate` : *function* or `NULL`<br>
the estimation function of a `ts` (its first argument); `NULL` uses `forecast::auto.arima` (if forecast is installed). Functions with another interface can be wrapped.

`frequency` : *numeric*, default = `1`<br>
the frequency of every `ts` (12 monthly, 4 quarterly).

`preestimation` : *function* or `NULL`<br>
a function of the data of a group returning the transformed data (same rows, unchanged dimensions).

`postestimation` : *function* or `NULL`<br>
a function of `(data, model)` (and `variable`, if declared) returning `list(data = , model = )`.

`...`<br>
further arguments of `estimate` (they keep their 1.0.0 positions; the arguments below must be named).

`gaps` : *character*, default = `"warn"`<br>
unequally spaced time values: `"warn"`, `"stop"` or `"fill"`.

`time_step` : *numeric* or `NULL`<br>
the length of a period in the units of the time dimension; by default inferred (calendar periods for dates at frequency 1, 4 and 12).

`on_error` : *character*, default = `"stop"`<br>
a failing estimation: `"stop"`, `"warn"` or `"skip"`.

`reverse` : *logical*, default = `FALSE`<br>
estimate every series in reverse time order (forecasts are backcasts).

`parallel_panels`, `progress` : *logical*, default = `FALSE`<br>
estimate the groups with `future.apply`; show a progress bar.

`keep_models` : *logical*, default = `TRUE`<br>
keep the fitted models (`FALSE` keeps their summary only).

`save` : *character* or `NULL`<br>
save the result as an `.rds` file.

**Value:**
an object of class `"panelauto"`: a list with `data` (the data with the variables added by pre- and post-estimation) and `models` (one record per series, named `"variable=…;dimension=…"`: `variable`, `group`, `model`, `error`), and the attribute `"panelauto"` (`dimensions`, `group_dimensions`, `time_dimension`, `frequency`, `reverse`, `groups`).

| Argument | Meaning | Stata |
|---|---|---|
| `data` | data frame in long format | the dataset |
| `vars` | names of the variables to model | *varlist* / *varname* |
| `dimensions` | grouping dimensions, then the time dimension (last) | `xtset` *panelvar* *timevar* |
| `estimate` | estimation function of a `ts` (default `forecast::auto.arima`) | `xtarimau` (`arimaauto`) or `xtetsu` (`etsauto`) |
| `frequency` | frequency of the `ts` | `period()` of `arimaauto, r` and `etsauto` |
| `preestimation`, `postestimation` | functions run before and after the estimation | `preestimation()`, `postestimation()` |
| `...` | further arguments of `estimate` | options of `arimaauto` / `etsauto` |
| `gaps`, `time_step` | unequally spaced times: warn, stop or fill; length of a period | `gaps()` |
| `on_error` | a failing series: stop, warn or skip | `onerror()` |
| `reverse` | estimate in reverse time order (backcasts) | `reverse` |
| `parallel_panels`, `progress` | parallel estimation (`future.apply`), progress messages | — |
| `keep_models`, `save` | keep the fitted models; save the result as `.rds` | `export()` (a `.ster` file) |

### `as.data.frame()`, `summary()`

One row per series: `variable`, the grouping dimensions, `class`, `p`, `d`, `q`, `P`, `D`, `Q`, `period`, `constant`, `loglik`, `aic`, `aicc`, `bic`, `nobs`, `ncoef`, then for `ets` fits `error_type`, `trend`, `damped`, `season`, `m`, `alpha`, `beta`, `gamma`, `phi`, `sigma2`, and the `error` message of a failed estimation. A grouping dimension named like an output column appears as `group_<name>`. Stata: `r(models)`.

### `panelauto_heterogeneity()`

For every variable and order or component: `series`, `distinct`, `mode`, `modal_share`, `mean`, `sd`. Stata: `r(heterogeneity)` and option `heterogeneity`.

### `panelauto_forecast(x, h = 1, level = 95)`

Columns `variable`, the grouping dimensions, `step`, `time`, `mean`, `lower`, `upper`; `time` follows the last observation, also with `gaps = "warn"`; with `reverse = TRUE`, the forecasts are backcasts and `time` is `NA`. Stata: `r(forecasts)` with options `forecast()` and `flevel()`.

## Warnings and Troubleshooting

| Message | Cause and remedy |
|---|---|
| *Unequally spaced values of '…' in group …; the series is treated as equally spaced …* | gaps in time; use `gaps = "fill"` or `time_step`. |
| *Estimation failed for variable=…: …* | `on_error = "warn"`: the record keeps the message in `error`. |
| *'estimate' is NULL, and its default forecast::auto.arima requires the 'forecast' package* | install forecast or supply `estimate`. |
| *Each combination of dimension variables must identify a unique observation.* | duplicate keys; add a dimension. |
| *Missing values are not permitted in dimension variables.* | complete the dimensions. |
| *'postestimation' must return a named list containing 'data' and 'model'.* | return `list(data = , model = )`. |
| *… fall in the same period or between periods …, so gaps = "fill" cannot place them on a grid.* | use `time_step`, or `gaps = "warn"`. |
| *The step of '…' cannot be inferred exactly from decimal time values, so gaps = "fill" needs 'time_step'.* | give `time_step`. |
| *The models were dropped (keep_models = FALSE).* | `panelauto_forecast()` needs the models. |
| *'parallel_panels = TRUE' requires the 'future.apply' package.* | install future.apply. |

## Correspondence with Stata, Python and Julia

| R (rpanelauto 1.1.2, forecast 9.1.0) | Stata | Python (pypanelauto 1.2.0), Julia (PanelAuto.jl 1.2.0) | Same results |
|---|---|---|---|
| `forecast::auto.arima(y)` | `arimaauto y, r` (1.3.0) | `auto_arima(y, m=…)` | model, constant, AICc, forecasts |
| `forecast::ets(y)` | `etsauto y` (1.1.0) | `ets(y, m=…)` | model, LLF, AICc, forecasts |
| `panelauto(..., estimate = forecast::auto.arima)` | `xtarimau y, r` (1.2.2) | `panelauto(...)` | model tables, heterogeneity, forecasts and backcasts |
| `panelauto(..., estimate = forecast::ets)` | `xtetsu y` (1.0.4) | `panelauto(..., estimate=ets)` | the same |
| `rpanelrev::panelrev()` | `xtrevu` | `pypanelrev`, `PanelRev.jl` | reversed variables, coefficients and predictions |

Python and Julia port R's `stats::arima()`, `optim()`, `auto.arima()` and `ets()` line by line, so their criteria agree with R's to 10⁻⁷; R's `parallel_panels` has no counterpart there, and they report dates as dates rather than as decimal `ts` times.

The default mode of Stata's `arimaauto` (without `r`) is a Stata-adjusted Hyndman–Khandakar algorithm with the HEGY, DF-GLS and KPSS tests; it does not reproduce `auto.arima()`. In Stata, `r(models)` codes the `ets` components as numbers (as in `panelauto_heterogeneity()`), and `k` is the number of coefficients (`ncoef`).

## Limitations

- The estimation of every series is independent: there is no pooling across panels.
- `gaps = "fill"` inserts `NA` values; `forecast::auto.arima()` handles them, and `forecast::ets()` does since forecast 9.0.0.
- Forecasts use `forecast::forecast()` when it supports the model and `stats::predict()` otherwise; models whose `predict()` gives point forecasts only have `NA` intervals.

## What's New in 1.1.2

- `panelauto_forecast()`: with `gaps = "warn"`, `time` follows the last observation of a series with gaps (it was counted from the first one).

Version 1.1.0 brought:

- `estimate` defaults to `forecast::auto.arima`; `as.data.frame()`, `summary()` and `print()` methods give one row per series, as Stata's `r(models)`.
- `panelauto_forecast()` and `panelauto_heterogeneity()`: forecasts with prediction intervals and the dispersion of the selected orders or components across the panels.
- The arguments `gaps`, `time_step`, `on_error`, `reverse` (backcasts), `parallel_panels`, `progress`, `keep_models` and `save`.
- `as.data.frame()` and `summary()` have an `aicc` column.
- `ets` fits have the columns `error_type`, `trend`, `damped`, `season`, `m`, `alpha`, `beta`, `gamma`, `phi` and `sigma2`, and `panelauto_heterogeneity()` describes their components.

See [NEWS.md](NEWS.md) for all changes.

## Citing

Bolotov, I. (2026). *rpanelauto: Perform Automatic Estimation on Time Series in Multidimensional Panels*. R package version 1.1.2. <https://github.com/econcz/rpanelauto>

## Acknowledgments

The preparation of versions 1.1.0 and 1.1.2 — code changes, tests and documentation — was assisted by Claude (Anthropic), an AI assistant.

## Bibliography

- Hyndman, R. J., & Khandakar, Y. (2008). Automatic time series forecasting: the forecast package for R. *Journal of Statistical Software*, 27(3), 1–22.
- Hyndman, R. J., Koehler, A. B., Ord, J. K., & Snyder, R. D. (2008). *Forecasting with Exponential Smoothing: The State Space Approach*. Springer.

## License

MIT © Ilya Bolotov. See [LICENSE](LICENSE).
