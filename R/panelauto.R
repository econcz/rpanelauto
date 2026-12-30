#' Perform Automatic Estimation on Time Series in Multidimensional Panels
#'
#' Applies an automatic estimation function (by default
#' \code{forecast::auto.arima}) independently to the selected time-series
#' variables in a data frame. Estimation is performed separately for every
#' combination of the preceding dimensions, while the final dimension
#' determines the ordering of observations within each time series.
#'
#' When only one dimension is supplied, each selected variable is treated as a
#' single ungrouped time series. Optional pre-estimation and post-estimation
#' functions can be evaluated before and after each automatic estimation.
#' The result has \code{summary} and \code{as.data.frame} methods that give the
#' best model of every series (the equivalent of Stata's \code{r(models)} of
#' \code{xtarimau}), and \code{\link{panelauto_forecast}} and
#' \code{\link{panelauto_heterogeneity}} work on it.
#'
#' @param data data frame
#'   Input data containing the dimension variables and the time-series
#'   variables to be modeled.
#'
#' @param vars character vector
#'   Names of the numeric variables for which models are to be estimated.
#'   A separate model is estimated for every selected variable and every
#'   combination of the grouping dimensions.
#'
#' @param dimensions character vector
#'   Names of the variables that uniquely identify observations. The last
#'   variable specifies the dimension along which observations are ordered,
#'   while all preceding variables define independent groups. When only one
#'   dimension is supplied, the selected variables are treated as ungrouped
#'   time series.
#'
#' @param estimate function or \code{NULL}, default = \code{NULL}
#'   Automatic estimation function applied independently to each time series.
#'   The function must accept a \code{\link[stats]{ts}} object as its first
#'   argument and return a fitted model object. Additional arguments required
#'   by the estimation function can be supplied through \code{...}. The
#'   function may be provided by another package or defined by the user.
#'   \code{NULL} uses \code{forecast::auto.arima}, which requires the
#'   \pkg{forecast} package.
#'
#' @param frequency numeric scalar, default = \code{1}
#'   Frequency used when converting each ordered variable to a
#'   \code{\link[stats]{ts}} object. For example, use \code{1} for annual,
#'   \code{4} for quarterly, and \code{12} for monthly observations.
#'
#' @param preestimation function or \code{NULL}, default = \code{NULL}
#'   Function evaluated after each panel group has been ordered and before
#'   estimation. The function must accept the ordered group data frame as its
#'   first argument and return a data frame with the same number of
#'   observations and unchanged dimension variables. The returned data frame
#'   is subsequently used to estimate all selected variables in that group.
#'
#' @param postestimation function or \code{NULL}, default = \code{NULL}
#'   Function evaluated after each model has been estimated. The function must
#'   accept the ordered group data frame as its first argument and the fitted
#'   model as its second argument. It may additionally accept a named argument
#'   \code{variable}, identifying the variable associated with the current
#'   model. It must return the final result as a named list containing
#'   components \code{data} and \code{model}. The function may add fitted
#'   values, residuals, forecasts, standard errors, or other post-estimation
#'   quantities to the group data frame.
#'
#' @param gaps character scalar, default = \code{"warn"}
#'   What to do when the values of the final dimension of a series are not
#'   equally spaced (\code{stats::ts()} assumes equal spacing): \code{"warn"}
#'   estimates the series as it is, with a warning; \code{"stop"} stops;
#'   \code{"fill"} passes the series to \code{estimate} with \code{NA} in the
#'   missing periods (the data themselves are not changed, so the fitted
#'   values of the model are then longer than the group data). With
#'   \code{"fill"}, two observations in the same period (e.g. two dates in one
#'   month at \code{frequency = 12}) or between periods are an error.
#'   \code{"fill"} also needs \code{time_step} for decimal times with an
#'   inferred step (e.g. \code{POSIXct} fractions of a second, or 1/3 s): such
#'   a step carries the rounding error of the times, and steps that fit the
#'   same times can count the periods of a gap differently. Whole numbers,
#'   \code{integer64}, whole seconds and calendar periods are inferred exactly.
#'
#' @param time_step positive number or \code{NULL}, default = \code{NULL}
#'   The length of one period in the units of the final dimension, for the
#'   spacing check and \code{gaps = "fill"}. \code{NULL} uses one year for
#'   whole numbers at \code{frequency = 1} (calendar years, so 2000, 2002,
#'   2004 have gaps), 1 / \code{frequency} for fractional years such as
#'   2001.25, the calendar month, quarter or year for \code{Date} and
#'   \code{POSIXct} values at \code{frequency} 12, 4 or 1 (for
#'   \code{POSIXct} only while each period holds one time), and otherwise the
#'   smallest step in the series, refined over the whole series. Give it for other grids, e.g. \code{10} for
#'   an index 10, 20, 30 or \code{7} for weekly dates.
#'
#' @param on_error character scalar, default = \code{"stop"}
#'   What to do when \code{estimate} fails for a series: \code{"stop"} stops;
#'   \code{"warn"} warns, skips \code{postestimation} and keeps the series with
#'   \code{model = NULL} and the error message in \code{error}; \code{"skip"}
#'   leaves the series out of \code{models} without a warning.
#'
#' @param reverse logical scalar, default = \code{FALSE}
#'   If \code{TRUE}, every series is estimated in reverse time order (as
#'   prepared by \code{rpanelrev::panelrev}), so that forecasts are
#'   backcasts. The data are returned in their original row order, and the
#'   values added by \code{postestimation} are aligned with the rows they were
#'   computed for. Lags in the models are leads of the original series.
#'
#' @param parallel_panels logical scalar, default = \code{FALSE}
#'   If \code{TRUE}, the panel groups are estimated in parallel with
#'   \code{future.apply::future_lapply} (requires the \pkg{future.apply}
#'   package and a \code{future::plan()}). The argument is not called
#'   \code{parallel} so as not to capture the \code{parallel} argument of
#'   \code{forecast::auto.arima}.
#'
#' @param progress logical scalar, default = \code{FALSE}
#'   If \code{TRUE}, a text progress bar over the panel groups is shown (the
#'   equivalent of the dots of Stata's \code{xtarimau}); ignored with
#'   \code{parallel_panels = TRUE}.
#'
#' @param keep_models logical scalar, default = \code{TRUE}
#'   If \code{FALSE}, the fitted models are dropped from \code{models} after
#'   their summary (see \code{\link{summary.panelauto}}) has been stored, to
#'   save memory with many panels; \code{panelauto_forecast} then needs the
#'   models and is not available.
#'
#' @param save character scalar or \code{NULL}, default = \code{NULL}
#'   Path of an \code{.rds} file to which the result is saved with
#'   \code{saveRDS} (the equivalent of Stata's \code{export()}).
#'
#' @param ... Optional.
#'   Additional arguments passed unchanged to \code{estimate}. The first
#'   unnamed arguments give \code{data}, \code{vars}, \code{dimensions},
#'   \code{estimate}, \code{frequency}, \code{preestimation} and
#'   \code{postestimation}, in this order, unless they are named; further
#'   unnamed arguments reach \code{estimate}. The arguments of
#'   \code{estimate} are matched exactly, never partially, so that, e.g.,
#'   \code{d = 1} of \code{forecast::auto.arima} is not taken for
#'   \code{data} or \code{dimensions}. The arguments \code{gaps} to
#'   \code{save} must be named.
#'
#' @return
#' An object of class \code{"panelauto"}: a named list containing at least the
#' following components:
#' \describe{
#'   \item{\code{data}}{
#'     The complete data frame after application of the optional
#'     \code{preestimation} and \code{postestimation} functions. The original
#'     row order is preserved.
#'   }
#'   \item{\code{models}}{
#'     A named list containing one model record for every selected variable and
#'     every combination of the grouping dimensions. Each model record contains
#'     the following components:
#'     \describe{
#'       \item{\code{variable}}{
#'         Name of the modeled variable.
#'       }
#'       \item{\code{group}}{
#'         Named list identifying the values of the grouping dimensions. This
#'         component is an empty list when no grouping dimensions are supplied.
#'       }
#'       \item{\code{model}}{
#'         The fitted model returned by \code{estimate}, or the model component
#'         returned by \code{postestimation} (\code{NULL} when the estimation
#'         failed with \code{on_error = "warn"} or with
#'         \code{keep_models = FALSE}).
#'       }
#'       \item{\code{error}}{
#'         The error message of a failed estimation, otherwise \code{NULL}.
#'       }
#'     }
#'   }
#' }
#'
#' @details
#' The final variable in \code{dimensions} determines the ordering of
#' observations within each time series. All preceding dimension variables
#' define independent groups.
#'
#' For example, with
#'
#' \preformatted{
#' dimensions = c("country", "sector", "year")
#' }
#'
#' observations are ordered by \code{year}, and separate models are estimated
#' for every variable-country-sector combination.
#'
#' With
#'
#' \preformatted{
#' dimensions = "year"
#' }
#'
#' each variable listed in \code{vars} is treated as one ungrouped time series.
#'
#' The dimension variables themselves are not modified, and the original row
#' order of \code{data} is preserved.
#'
#' Each series is converted with \code{stats::ts(x, start, frequency)}. The
#' start is taken from the first value of the final dimension when it is a
#' calendar time: a whole-number year (\code{frequency = 1}, without
#' \code{time_step} or with \code{time_step = 1}), a numeric time such as
#' \code{2001.25} (\code{frequency > 1}), or a \code{Date} with
#' \code{frequency} 1, 4 or 12. Numeric and \code{integer64} (package 'bit64')
#' times count as calendar times only while their absolute values are below
#' \eqn{2^{31}}. This is a conservative cutoff of the package, not a limit of
#' R: doubles are exact far beyond it, but near \eqn{2^{53}} the start, end
#' and forecast times of a \code{ts} are no longer exact, and the cutoff keeps
#' a wide margin from that. Otherwise (and with \code{reverse = TRUE}) the series starts at 1,
#' and the \code{time} column of \code{panelauto_forecast()} then counts
#' periods from the first observation (1, 2, ...) instead of time values.
#'
#' With \code{time_step}, every time value must lie on the grid of the first
#' value plus whole multiples of \code{time_step}: exactly for whole numbers
#' and \code{integer64}, and up to the rounding error of doubles otherwise.
#' A value off the grid counts as unequally spaced.
#'
#' Missing values in variables listed in \code{vars} are passed unchanged to
#' the estimation function. Their admissibility and treatment therefore depend
#' on the selected estimator.
#'
#' Missing values in dimension variables are not permitted. Each combination
#' of the dimension variables must uniquely identify one observation.
#'
#' The order of operations within each panel group is:
#'
#' \enumerate{
#'   \item Order observations by the final dimension (in reverse with
#'         \code{reverse = TRUE}) and check their spacing (\code{gaps}).
#'   \item Apply \code{preestimation} to the ordered group data.
#'   \item Convert each selected variable to a \code{ts} object.
#'   \item Apply \code{estimate} independently to each time series.
#'   \item Apply \code{postestimation} to the group data and fitted model.
#'   \item Store the fitted model and copy the transformed data back to the
#'         original row positions.
#' }
#'
#' The \code{preestimation} and \code{postestimation} functions must preserve
#' the number of observations and the values of all dimension variables within
#' each group.
#'
#' When several variables are modeled, \code{postestimation} should generally
#' use variable-specific output names to avoid overwriting quantities created
#' for another model. When the function declares a \code{variable} argument,
#' \code{panelauto} supplies the name of the current variable automatically.
#'
#' Any estimation function can be used, provided that it accepts the time
#' series as its first argument. Functions with different interfaces can be
#' supplied through a user-defined wrapper.
#'
#' Version 1.1.2 of \pkg{rpanelauto} corresponds to version 1.2.0 of the
#' Python package \pkg{pypanelauto} and of the Julia package
#' \pkg{PanelAuto.jl}, and to the Stata commands \code{xtarimau} 1.2.2 and
#' \code{xtetsu} 1.0.4; these follow version 9.1.0 of \pkg{forecast}.
#'
#' @seealso
#' \code{\link{summary.panelauto}},
#' \code{\link{panelauto_forecast}},
#' \code{\link{panelauto_heterogeneity}},
#' \code{\link[stats]{arima}},
#' \code{\link[stats]{ts}},
#' \code{\link[forecast]{auto.arima}},
#' \code{\link[forecast]{ets}}; the Stata commands \code{xtarimau}
#' (\url{https://github.com/econcz/stata-xtarimau}) and \code{xtetsu}
#' (\url{https://github.com/econcz/stata-xtetsu}), the Python package
#' \code{pypanelauto} (\url{https://github.com/econcz/pypanelauto}) and the
#' Julia package \code{PanelAuto.jl}
#' (\url{https://github.com/econcz/PanelAuto.jl}).
#'
#' @examples
#'   ## Example: user-defined automatic autoregressive estimation
#'
#'   set.seed(123456789)
#'
#'   data <- data.frame(
#'       country = rep(c("A", "B"), each = 20L),
#'       year    = rep(2001:2020, 2L),
#'       y       = c(
#'           cumsum(stats::rnorm(20L)),
#'           cumsum(stats::rnorm(20L))
#'       )
#'   )
#'
#'   automatic_ar <- function(series, orders = 1:3) {
#'       models <- lapply(
#'           orders,
#'           function(p) {
#'               stats::arima(
#'                   series,
#'                   order = c(p, 0L, 0L)
#'               )
#'           }
#'       )
#'
#'       aic <- vapply(
#'           models,
#'           stats::AIC,
#'           numeric(1L)
#'       )
#'
#'       models[[which.min(aic)]]
#'   }
#'
#'   result <- panelauto(
#'       data       = data,
#'       vars       = "y",
#'       dimensions = c("country", "year"),
#'       estimate   = automatic_ar,
#'       orders     = 1:2
#'   )
#'
#'   print(result)
#'   summary(result)                        # the best model of every series
#'   panelauto_heterogeneity(result)        # dispersion of the orders
#'   panelauto_forecast(result, h = 3)      # forecasts for 2021-2023
#'
#'   ## Example: automatic ARIMA estimation (the default estimator)
#'
#'   if (requireNamespace("forecast", quietly = TRUE)) {
#'       result <- panelauto(
#'           data       = data,
#'           vars       = "y",
#'           dimensions = c("country", "year"),
#'           seasonal   = FALSE
#'       )
#'
#'       print(result$models[[1L]]$model)
#'
#'       # backcasts for 1998-2000
#'       backcast <- panelauto(
#'           data       = data,
#'           vars       = "y",
#'           dimensions = c("country", "year"),
#'           reverse    = TRUE,
#'           seasonal   = FALSE
#'       )
#'       panelauto_forecast(backcast, h = 3)
#'   }
#'
#'   ## Pre-estimation, estimation, and fitted values
#'
#'   result <- panelauto(
#'       data       = data,
#'       vars       = "y",
#'       dimensions = c("country", "year"),
#'       preestimation = function(data) {
#'           data$y <- data$y - mean(data$y)
#'           data
#'       },
#'       estimate = automatic_ar,
#'       orders   = 1:2,
#'       postestimation = function(data, model, variable) {
#'           fitted_name   <- paste0(variable, "_fitted")
#'           residual_name <- paste0(variable, "_residual")
#'
#'           data[[residual_name]] <- as.numeric(stats::residuals(model))
#'           data[[fitted_name]]   <- data[[variable]] -
#'                                    as.numeric(stats::residuals(model))
#'
#'           list(
#'               data  = data,
#'               model = model
#'           )
#'       }
#'   )
#'
#'   print(result$data)
#'
#'   ## Examples 6 and 7 of Stata's xtarimau and Example 6 of xtetsu:
#'   ## the Grunfeld investment data (ten firms, 1935-1954)
#'   if (requireNamespace("forecast", quietly = TRUE)) {
#'       d  <- utils::read.csv(system.file("extdata", "grunfeld.csv",
#'                                         package = "rpanelauto"))
#'       d3 <- d[d$company <= 3, ]
#'
#'       # xtarimau invest if company <= 3, r forecast(2) heterogeneity
#'       r <- panelauto(d3, "invest", c("company", "year"),
#'                      estimate = forecast::auto.arima)
#'       as.data.frame(r)        # ARIMA(0,1,0); AICc 240.115, 234.516, 185.175
#'       panelauto_forecast(r, h = 2)   # firm 1, 1955: 1548.23 [1309.62, 1786.84]
#'
#'       # xtarimau invest if company <= 3, r reverse forecast(1)
#'       b <- panelauto(d3, "invest", c("company", "year"),
#'                      estimate = forecast::auto.arima, reverse = TRUE)
#'       panelauto_forecast(b, h = 1)   # firm 1, 1934: 256.07 [17.46, 494.68]
#'
#'       # xtarimau invest, r heterogeneity
#'       panelauto_heterogeneity(panelauto(d, "invest", c("company", "year"),
#'                                         estimate = forecast::auto.arima))
#'
#'       # xtarimau mvalue, r ic(bic): options of auto.arima() follow '...'
#'       as.data.frame(panelauto(d, "mvalue", c("company", "year"),
#'                               estimate = forecast::auto.arima, ic = "bic"))
#'
#'       # xtetsu invest if company <= 3, forecast(2)
#'       e <- panelauto(d3, "invest", c("company", "year"),
#'                      estimate = forecast::ets)
#'       as.data.frame(e)        # ETS(M,N,N), ETS(A,N,N), ETS(A,N,N)
#'       panelauto_forecast(e, h = 2)   # firm 1, 1955: 1486.68 [836.90, 2136.46]
#'   }
#'
#' @export
panelauto <- function(..., data, vars, dimensions, estimate=NULL, frequency=1,
                      preestimation=NULL, postestimation=NULL,
                      gaps=c("warn", "stop", "fill"), time_step=NULL,
                      on_error=c("stop", "warn", "skip"), reverse=FALSE,
                      parallel_panels=FALSE, progress=FALSE, keep_models=TRUE,
                      save=NULL) {
  # the arguments 'data' to 'postestimation' follow '...', so that the
  # arguments of 'estimate' are not partially matched to them (e.g. 'd' of
  # forecast::auto.arima to 'data' or 'dimensions'); unnamed arguments fill
  # them in their order, as if they preceded '...'
  dots                            <- list(...)
  dot_names                       <- names(dots)
  if (is.null(dot_names)) dot_names <- rep("", length(dots))
  slots                           <- c("data", "vars", "dimensions",
                                       "estimate", "frequency",
                                       "preestimation", "postestimation")
  given                           <- c(!missing(data), !missing(vars),
                                       !missing(dimensions),
                                       !missing(estimate),
                                       !missing(frequency),
                                       !missing(preestimation),
                                       !missing(postestimation))
  unnamed                         <- which(dot_names == "")
  used                            <- integer(0)
  for (slot in slots[!given]) {
    if (length(unnamed) == length(used)) break
    k                             <- unnamed[length(used) + 1L]
    assign(slot, dots[[k]])
    given[slots == slot]          <- TRUE
    used                          <- c(used, k)
  }
  estimate_args                   <- if (length(used)) dots[-used] else dots
  if (!given[1L])
    stop("'data' must be a data frame.",                        call. = FALSE)
  if (!given[2L]) vars            <- NULL
  if (!given[3L]) dimensions      <- NULL
  # 'data' checks
  if (!is.data.frame(data))
    stop("'data' must be a data frame.",                        call. = FALSE)
  if (nrow(data)                                                      ==   0L)
    stop("'data' must contain at least one observation.",       call. = FALSE)
  # 'vars' checks
  if (is.null(vars)            || !is.character(vars)                         ||
      length(vars)       == 0L || anyNA(vars)                                 ||
      any(vars           == ""))
    stop("'vars' must be a non-empty character vector of ",
         "variable names.",                                     call. = FALSE)
  if (anyDuplicated(vars))
    stop("'vars' must not contain duplicated variable names.",  call. = FALSE)
  if (length(missing_vars         <- setdiff(vars, names(data)))        >  0L)
    stop("Variables not found in 'data': ",
         paste(missing_vars,       collapse=", "),        ".",  call. = FALSE)
  numeric_vars                    <- vapply(data[vars], is.numeric,
                                            logical(1L))
  if (any(!numeric_vars))
    stop("Variables in 'vars' must be numeric: ",
         paste(vars[!numeric_vars], collapse=", "),        ".", call. = FALSE)
  # 'dimensions' checks
  if (is.null(dimensions)      || !is.character(dimensions)                   ||
      length(dimensions) == 0L || anyNA(dimensions)                           ||
      any(dimensions     == ""))
    stop("'dimensions' must be a non-empty character vector ",
         "of variable names.",                                  call. = FALSE)
  if (anyDuplicated(dimensions))
    stop("'dimensions' must not contain duplicated variable ",
         "names.",                                              call. = FALSE)
  if (length(missing_dimensions   <- setdiff(dimensions, names(data)))  >  0L)
    stop("Dimension variables not found in 'data': ",
         paste(missing_dimensions, collapse=", "),        ".",  call. = FALSE)
  if (length(overlapping_vars     <- intersect(vars, dimensions))       >  0L)
    stop("Variables in 'vars' cannot also be dimension ",
         "variables: ",
         paste(overlapping_vars,   collapse=", "),        ".",  call. = FALSE)
  # observations checks
  if (anyNA(data[dimensions]))
    stop("Missing values are not permitted in dimension ",
         "variables.",                                          call. = FALSE)
  if (anyDuplicated(as.data.frame(lapply(as.data.frame(data)[dimensions], exact_codes))))
    stop("Each combination of dimension variables must ",
         "identify a unique observation.",                      call. = FALSE)
  # arguments checks
  if (is.null(estimate))          {
    if (!requireNamespace("forecast", quietly=TRUE))
      stop("'estimate' is NULL, and its default forecast::auto.arima ",
           "requires the 'forecast' package; install it or supply an ",
           "estimation function.",                              call. = FALSE)
    estimate                      <- forecast::auto.arima
  }
  if (!is.function(estimate))
    stop("'estimate' must be an estimation function.",          call. = FALSE)
  if (!is.numeric(frequency)   || length(frequency)                   !=   1L ||
      is.na(frequency)         || !is.finite(frequency)                       ||
      frequency <= 0)
    stop("'frequency' must be a positive finite numeric ",
         "scalar.",                                             call. = FALSE)
  if (!is.null(preestimation)  && !is.function(preestimation))
    stop("'preestimation' must be NULL or a function.",         call. = FALSE)
  if (!is.null(postestimation) && !is.function(postestimation))
    stop("'postestimation' must be NULL or a function.",        call. = FALSE)
  gaps                            <- choice(gaps,     "gaps",
                                            c("warn", "stop", "fill"))
  on_error                        <- choice(on_error, "on_error",
                                            c("stop", "warn", "skip"))
  for (flag in c("reverse", "parallel_panels", "progress", "keep_models")) {
    value                         <- get(flag)
    if (!is.logical(value)     || length(value) != 1L || is.na(value))
      stop("'", flag, "' must be either TRUE or FALSE.",        call. = FALSE)
  }
  if (!is.null(time_step)      &&
      (!is.numeric(time_step)  || length(time_step) != 1L                    ||
       !is.finite(time_step)   || time_step <= 0))
    stop("'time_step' must be NULL or a positive number.",      call. = FALSE)
  if (!is.null(save)           &&
      (!is.character(save)     || length(save) != 1L || is.na(save)          ||
       save == ""))
    stop("'save' must be NULL or a file path.",                 call. = FALSE)
  if (parallel_panels          && !requireNamespace("future.apply",
                                                    quietly=TRUE))
    stop("'parallel_panels = TRUE' requires the 'future.apply' ",
         "package.",                                            call. = FALSE)
  # parse dimensions
  time_dimension                  <- utils::tail(dimensions,  1L)
  group_dimensions                <- utils::head(dimensions, -1L)
  groups                          <- group_rows(data, group_dimensions)
  time_codes                      <- exact_codes(data[[time_dimension]])
  # parse estimation arguments
  post_formals                    <- if (is.null(postestimation)) NULL else
    names(formals(postestimation))
  accepts_variable                <- !is.null(post_formals)                   &&
    ("variable" %in% post_formals || "..." %in% post_formals)

  # estimate the series of one panel group
  estimate_group                  <- function(group_rows) {
    rows                          <- group_rows[order(
      time_codes[group_rows],
      method="radix")]
    # identify the group
    group_values                  <- if (length(group_dimensions) == 0L)
      list()                              else
        as.list(data[rows[1L], group_dimensions,
                     drop=FALSE])
    group_label                   <- if (length(group_dimensions) == 0L)
      character()                         else
        paste0(group_dimensions, "=",
               vapply(group_values, as.character,
                      character(1L)))
    # check the spacing of the time dimension
    timing                        <- time_index(data[[time_dimension]][rows],
                                                frequency, time_step)
    positions                     <- if (is.null(timing$index)) NULL else
      round(timing$index - timing$index[1L]) + 1
    irregular                     <- !is.null(positions)                      &&
      (any(abs(diff(timing$index) - 1) > 1e-8) || isTRUE(timing$offgrid))
    # filling needs an exact step: one inferred from decimal times (POSIXct
    # fractions of a second, 1/3 s) carries their rounding error, and steps
    # that fit the same times can count the periods of a gap differently
    if (gaps == "fill" && isTRUE(timing$inferred_decimal))
      stop("The step of '", time_dimension, "'",
           if (length(group_label)) paste0(" in group ",
                                           paste(group_label, collapse=", ")),
           " cannot be inferred exactly from decimal time values, so ",
           "gaps = \"fill\" needs 'time_step'.", call. = FALSE)
    # filling needs one observation per period, on the grid of periods
    unfillable                    <- !is.null(positions)                      &&
      (anyDuplicated(positions) > 0                                           ||
       any(abs(timing$index - round(timing$index)) > 1e-8)                   ||
       isTRUE(timing$offgrid))
    if (gaps == "fill" && unfillable)
      stop("Values of '", time_dimension, "'",
           if (length(group_label)) paste0(" in group ",
                                           paste(group_label, collapse=", ")),
           " fall in the same period or between periods (frequency ",
           frequency, if (!is.null(time_step)) paste0(", time_step ",
                                                      time_step),
           "), so gaps = \"fill\" cannot place them on a grid.", call. = FALSE)
    if (irregular && gaps != "fill") {
      # recommend "fill" only where it can be followed as written: decimal
      # times with an inferred step need 'time_step', and times in the same
      # period or between periods of an exact step cannot be filled
      decimal                     <- isTRUE(timing$inferred_decimal)
      fill                        <- if (decimal) "gaps = \"fill\" with 'time_step'"
                                     else if (!unfillable) "gaps = \"fill\""
      text                        <- paste0(
        "Unequally spaced values of '", time_dimension, "'",
        if (length(group_label)) paste0(" in group ",
                                        paste(group_label, collapse=", ")),
        if (!decimal && unfillable)
          "; some fall in the same period or between periods",
        if (gaps == "warn") paste0("; the series is treated as equally ",
                                   "spaced",
                                   if (!is.null(fill))
                                     paste0(" (use ", fill, " to insert NA ",
                                            "in the missing periods)"),
                                   ".") else
          paste0(". Use gaps = \"warn\"",
                 if (!is.null(fill)) paste0(" or ", fill), "."))
      if (gaps == "stop") stop(text, call. = FALSE)
      warning(text, call. = FALSE)
    }
    start                         <- if (reverse) 1 else timing$start
    # periods missing in a series treated as equally spaced: the forecasts
    # follow its last observation
    skipped                       <- if (irregular && gaps != "fill"          &&
                                         !reverse)
      (timing$index[length(rows)] - timing$index[1L] - length(rows) + 1)      /
      frequency else 0
    if (reverse)                  {
      rows                        <- rev(rows)
      if (!is.null(positions))
        positions                 <- max(positions) + 1 - rev(positions)
    }
    group_data                    <- data[rows, ,          drop=FALSE]
    original_dimensions           <- data[rows, dimensions, drop=FALSE]
    # apply the preestimation function (if provided)
    if (!is.null(preestimation))  {
      group_data                  <- preestimation(group_data)
      if (!is.data.frame(group_data))
        stop("'preestimation' must return a data frame.",       call. = FALSE)
      if (nrow(group_data) != length(rows))
        stop("'preestimation' must preserve the number of ",
             "observations within each time series.",           call. = FALSE)
      if (!all(dimensions %in% names(group_data)))
        stop("'preestimation' must preserve all dimension ",
             "variables.",                                      call. = FALSE)
      if (!identical(group_data[dimensions], original_dimensions))
        stop("'preestimation' must not modify the dimension ",
             "variables.",                                      call. = FALSE)
    }
    # estimate the models
    records                       <- list()
    for (variable in vars)        {
      if (!variable %in% names(group_data))
        stop("'preestimation' removed the modeled variable '",
             variable, "'.",                                    call. = FALSE)
      if (!is.numeric(group_data[[variable]]))
        stop("The modeled variable '", variable,
             "' must remain numeric after 'preestimation'.",    call. = FALSE)
      values                      <- group_data[[variable]]
      if (irregular && gaps == "fill") {
        filled                    <- rep(NA_real_, max(positions))
        filled[positions]         <- values
        values                    <- filled
      }
      series                      <- if (is.null(start))
        stats::ts(values, frequency=frequency) else
          stats::ts(values, start=start, frequency=frequency)
      label                       <- paste(c(paste0("variable=", variable),
                                             group_label), collapse=";")
      result_model                <- if (on_error == "stop")
        do.call(estimate, c(list(series), estimate_args)) else
          tryCatch(do.call(estimate, c(list(series), estimate_args)),
                   error=function(e) e)
      if (inherits(result_model, "error")) {
        if (on_error == "skip")   next
        warning("Estimation failed for ", label, ": ",
                conditionMessage(result_model),                 call. = FALSE)
        records[[length(records) + 1L]] <- list(
          name=label, record=list(variable=variable, group=group_values,
                                  model=NULL,
                                  error=conditionMessage(result_model)))
        next
      }
      model_data                  <- group_data
      # apply the postestimation function (if provided)
      if (!is.null(postestimation)) {
        result                    <- if (accepts_variable)
          postestimation(model_data, result_model,
                         variable=variable) else
                           postestimation(model_data, result_model)
        if (!is.list(result)       || is.data.frame(result))
          stop("'postestimation' must return a named list ",
               "containing 'data' and 'model'.",                call. = FALSE)
        if (is.null(names(result)) || anyDuplicated(names(result)))
          stop("'postestimation' must return a list with unique ",
               "component names.",                              call. = FALSE)
        if (!all(c("data", "model") %in% names(result)))
          stop("'postestimation' must return a named list ",
               "containing 'data' and 'model'.",                call. = FALSE)
        if (!is.data.frame(result$data))
          stop("The 'data' component returned by ",
               "'postestimation' must be a data frame.",        call. = FALSE)
        if (nrow(result$data)      != length(rows))
          stop("The 'data' component returned by ",
               "'postestimation' must preserve the number of ",
               "observations within each time series.",         call. = FALSE)
        if (!all(dimensions %in% names(result$data)))
          stop("'postestimation' must preserve all dimension ",
               "variables.",                                    call. = FALSE)
        if (!identical(result$data[dimensions], original_dimensions))
          stop("'postestimation' must not modify the dimension ",
               "variables.",                                    call. = FALSE)
        model_data                <- result$data
        result_model              <- result$model
      }
      records[[length(records) + 1L]] <- list(
        name=label, record=c(list(variable=variable, group=group_values,
                                  model=result_model, error=NULL),
                             if (skipped != 0) list(skipped=skipped)))
      # preserve additions for the next model in the same group
      group_data                  <- model_data
    }
    list(rows=rows, data=group_data, records=records)
  }

  # loop through panel groups (in parallel, with a progress bar or plainly)
  group_results                   <- if (parallel_panels)
    future.apply::future_lapply(groups, estimate_group, future.seed=TRUE)    else
      if (progress && length(groups) > 0L) {
        bar                       <- utils::txtProgressBar(
          min=0, max=length(groups), style=3)
        on.exit(close(bar), add=TRUE)
        lapply(seq_along(groups), function(i) {
          out                     <- estimate_group(groups[[i]])
          utils::setTxtProgressBar(bar, i)
          out
        })
      } else lapply(groups, estimate_group)
  # copy the transformed data to the original row positions
  result_data                     <- data
  models                          <- list()
  model_names                     <- character()
  for (group_result in group_results) {
    group_data                    <- group_result$data
    for (new_variable in setdiff(names(group_data), names(result_data)))
      result_data[[new_variable]] <- group_data[[new_variable]][
        rep(NA_integer_, nrow(result_data))]
    result_data[group_result$rows, names(group_data)] <- group_data
    for (entry in group_result$records) {
      models[[length(models) + 1L]] <- entry$record
      model_names                 <- c(model_names, entry$name)
    }
  }
  # name models
  names(models)                   <- make.unique(model_names)

  # the result
  result                          <- structure(
    list(data=result_data, models=models),
    panelauto=list(dimensions=dimensions, group_dimensions=group_dimensions,
                   time_dimension=time_dimension, frequency=frequency,
                   reverse=reverse, groups=length(groups)),
    class=c("panelauto", "list"))
  if (!keep_models)               {
    attr(result, "panelauto")$summary <- model_table(result)
    for (i in seq_along(result$models))
      result$models[[i]]["model"] <- list(NULL)
  }
  if (!is.null(save))
    saveRDS(result, file=save)
  result
}

# one of the allowed values of a character option (the first by default)
choice <- function(value, name, allowed) {
  if (identical(value, allowed))  return(allowed[1L])
  if (!is.character(value) || length(value) != 1L || !value %in% allowed)
    stop("'", name, "' must be one of ",
         paste0("\"", allowed, "\"", collapse=", "), ".",       call. = FALSE)
  value
}

# positions of time values in units of one period, and the ts start
time_index <- function(t, frequency, time_step=NULL) {
  if (length(t) == 0L)            return(list(index=NULL, start=NULL))
  # integer64 times (package 'bit64'): values beyond 2^53 collapse as
  # doubles, and t - t[1] can overflow 64 bits for times of both signs, so
  # each time is split as hi * 2^32 + lo (both exact as doubles) and the
  # offsets are taken from the parts; they are exact while below 2^53
  if (inherits(t, "integer64"))   {
    base                          <- 4294967296
    hi                            <- t %/% base
    # %% and not t - hi * base: the product can reach -2^63, bit64's NA
    lo                            <- t %% base
    hi                            <- as.numeric(hi)
    lo                            <- as.numeric(lo)
    offsets                       <- (hi - hi[1L]) * base + (lo - lo[1L])
    step                          <- if (is.null(time_step)) 1 else time_step
    # beyond 2^53 the offsets are rounded, so a whole step is checked on the
    # exact values: t is on the grid of t[1] when both leave the same residue
    # modulo the step (no subtraction, so no overflow); a step of 2^63 or
    # more is not an integer64 and is checked on the exact parts hi and lo
    offgrid                       <- if (step != round(step))
      off_grid(offsets, step)     else if (step < 2^63)                       {
      residue                     <- t %% bit64::as.integer64(step)
      any(residue != residue[1L])
    }                             else                                        {
      periods                     <- round(offsets / step)
      any(((hi - hi[1L]) * base - periods * step) + (lo - lo[1L]) != 0)
    }
    # a ts start only for moderate times (see moderate())
    ends                          <- suppressWarnings(as.numeric(t[c(1L,
                                                               length(t))]))
    return(list(index=grid_index(offsets / step, offgrid),
                offgrid=offgrid,
                start=if (moderate(ends) && step == 1 && frequency == 1)
                  ends[1L]))
  }
  # an explicit grid: one period every 'time_step' units of the time values
  if (!is.null(time_step))        {
    if (!is.numeric(t) && !inherits(t, c("Date", "POSIXt")))
      return(list(index=NULL, start=NULL))
    values                        <- as.numeric(t)
    whole                         <- is.numeric(t)                            &&
      all(abs(t - round(t)) <= 1e-8)
    offgrid                       <- off_grid(values, time_step,
                                              years=is.numeric(t)             &&
                                                frequency > 1                 &&
                                                frequency <= 366)
    return(list(index=grid_index((values - values[1L]) / time_step, offgrid),
                offgrid=offgrid,
                start=if (whole && moderate(values) && time_step == 1         &&
                          frequency == 1) t[1L]))
  }
  if (inherits(t, c("Date", "POSIXt"))) {
    lt                            <- as.POSIXlt(t)
    year                          <- lt$year + 1900
    calendar                      <- if (frequency == 12)
      list(index=year * 12 + lt$mon, start=c(year[1L], lt$mon[1L] + 1))
                                     else if (frequency == 4)
      list(index=year * 4 + lt$mon %/% 3,
           start=c(year[1L], lt$mon[1L] %/% 3 + 1))
                                     else if (frequency == 1)
      list(index=year, start=year[1L])
    # Dates use calendar periods; POSIXct times only while each period holds
    # one time, otherwise (e.g. times 1 ms apart) the step is inferred below
    if (!is.null(calendar)                                                    &&
        (inherits(t, "Date") || !anyDuplicated(calendar$index)))
      return(calendar)
    values                        <- as.numeric(t)
    start                         <- NULL
  } else if (is.numeric(t))       {
    fractional                    <- any(abs(t - round(t)) > 1e-8)
    if (frequency > 1 && fractional                                           &&
        all(abs(t * frequency - round(t * frequency)) < 1e-6))
      return(list(index=round(t * frequency),
                  start=if (moderate(t)) t[1L],
                  # within 1e-6 of a period is on the calendar for spacing,
                  # but filling needs times on it up to the rounding of
                  # t * frequency (2001 + 1/12 at 12 is, 2 + 2^-22 at 2 is
                  # not); t = year + k / frequency carries the rounding of
                  # its year, so -1 + 50/52 is off by an ulp of 1, not of t
                  inferred_decimal=any(abs(t * frequency -
                                           round(t * frequency)) >
                                       4 * .Machine$double.eps                *
                                       frequency * (abs(t) + 1))))
    # whole numbers at frequency 1 are calendar years: a step of one year
    if (frequency == 1 && !fractional)
      return(list(index=t - t[1L], start=if (moderate(t)) t[1L],
                  # within 1e-8 of whole is a year for spacing, but only
                  # exactly whole times are filled with an inferred step
                  inferred_decimal=any(t != round(t))))
    values                        <- t
    start                         <- NULL
  } else                          return(list(index=NULL, start=NULL))
  steps                           <- diff(values)
  step                            <- if (length(steps)) min(steps) else 1
  if (!is.finite(step) || step <= 0) return(list(index=NULL, start=NULL))
  # the smallest difference carries the rounding error of two times (POSIXct
  # seconds 1 ms apart differ by 0.0009998 to 0.0010002), which miscounts the
  # periods of a long series or a long gap. The step is estimated instead
  # from the runs of single steps, as their total length over their number
  # of steps: its error is that of the two ends of each run, divided by the
  # number of steps. It is then taken as the simplest decimal within that
  # error, so 1 ms when a short run cannot tell 1 ms from 1.0001 ms, and
  # 1.0001 ms when a long run can.
  if (length(steps))              {
    single                        <- abs(steps / step - 1) < 0.5
    runs                          <- sum(rle(single)$values)
    error                         <- 4 * .Machine$double.eps                  *
      max(abs(values)) * runs / sum(single)
    step                          <- snap_step(sum(steps[single]) /
                                                 sum(single), error, values)
  }
  offgrid                         <- off_grid(values, step)
  list(index=grid_index((values - values[1L]) / step, offgrid),
       offgrid=offgrid, inferred_decimal=any(values != round(values)),
       start=start)
}

# on the grid, positions are whole periods: rounding removes the error of
# doubles (times such as POSIXct seconds 0.1 apart), which would otherwise
# count as unequal spacing
grid_index <- function(index, offgrid) if (offgrid) index else round(index)

# whether time values are moderate enough to label a ts. This is a
# conservative cutoff of the package, not the precision limit of doubles:
# near 2^53 the start and end of a ts are no longer exact, so it can lose an
# observation and forecast times can coincide, and below 2^31 ts arithmetic
# (also times frequency, or a forecast horizon added) stays far from that;
# larger times use relative periods 1, 2, ...
moderate <- function(x) all(abs(x[is.finite(x)]) < 2^31)

# whether times leave the grid of the first time plus whole steps. The
# offset from the first time is taken exactly, as its rounded double plus
# the rounding error (Knuth's error-free subtraction), so -1 and 2^53 are one
# tick more than 2^53 apart. Whole times and steps must be exactly on the
# grid; other times up to the rounding error of the times themselves, a few
# units in the last place of the largest one (so a shift of 10 microseconds
# on a POSIXct grid is caught), or 1e-9 of a step (so grids accumulated in
# doubles, such as cumsum(rep(0.1, n)), pass)
off_grid <- function(values, step, years=FALSE) {
  origin                          <- values[1L]
  rounded                         <- values - origin
  virtual                         <- rounded - values
  error                           <- (values - (rounded - virtual))           +
    (-origin - virtual)
  periods                         <- round(rounded / step)
  largest                         <- max(abs(values), abs(step))
  if (all(values == round(values)) && step == round(step))                   {
    # near 2^53 the product periods * step rounds too; whole doubles below
    # 2^63 are exact integer64 values, compared by residue (see time_index)
    if (largest >= 2^52 && largest < 2^63                                     &&
        requireNamespace("bit64", quietly=TRUE))                              {
      residue                     <- bit64::as.integer64(values)              %%
        bit64::as.integer64(step)
      return(any(residue != residue[1L]))
    }
    return(any(rounded != periods * step | error != 0))
  }
  residual                        <- (rounded - periods * step) + error
  # rounding error of the times: a few ulps of the largest time, growing with
  # the length of the series, since grids accumulated in doubles (cumsum of
  # 0.01, 0.1 or 1/3) drift by up to about n / 14 ulps
  # but never more than 1% of a step, so that no displacement a reader would
  # see as off the grid (0.4 ms on a 1 ms grid) passes on a long series
  # and never less than the rounding error of a single time: the offset from
  # the first time is off by at most one ulp (half an ulp at each end) and
  # the product periods * step by half an ulp, so 1.5 ulps, which at a 2026
  # POSIXct exceeds 1% of a 10 microsecond step
  ulp                             <- .Machine$double.eps * largest
  # numeric times in years at a calendar frequency (2 to 366 per year) are
  # computed from their year, so a week of year -1, -1 + 50/52, carries the
  # rounding error of 1, not of 0.04; other times carry only their own, so
  # the check does not depend on their units (steps of 2^-50 or of 1)
  unit                            <- .Machine$double.eps                      *
    if (years) max(largest, 1) else largest
  tolerance                       <- max(1.5 * ulp,
                                         min(max(1.5 * unit,
                                                 max(8, length(values) / 4)   *
                                                   ulp),
                                             0.01 * step))
  any(abs(residual) > tolerance)
}

# an inferred step carries the rounding error of the times (POSIXct seconds
# 1 ms apart differ by 0.0009998 to 0.0010002), and over a long gap the
# number of periods is then miscounted; the simplest decimal within that
# error (1 to 6 significant digits) is taken as the step
snap_step <- function(step, error, values) {
  # candidates: decimals of 1 to 15 significant digits near the estimate,
  # also divided by 2 to 12 (1/3 s for a 3 Hz stream is no decimal), in
  # the order of their digits, so that the simplest comes first
  grid                            <- expand.grid(denominator=1:12,
                                                 digits=1:15)
  candidates                      <- unique(signif(step * grid$denominator,
                                                   grid$digits)               /
                                              grid$denominator)
  candidates                      <- candidates[abs(candidates - step)
                                                <= 3 * error & candidates > 0]
  if (length(candidates) <= 1L)   return(if (length(candidates)) candidates
                                         else step)
  # the whole series decides between them, gaps included: the step that
  # leaves every time closest to its grid point, and of steps within a
  # fraction of the rounding error of that, the one with the fewest digits
  offsets                         <- values - values[1L]
  worst                           <- vapply(candidates, function(s)
    max(abs(offsets - round(offsets / s) * s)), numeric(1L))
  slack                           <- 0.5 * .Machine$double.eps * max(abs(values))
  candidates[which(worst <= min(worst) + slack)[1L]]
}

# the row indices of every combination of the grouping variables, grouped by
# tuples of integer codes (not by pasted labels, which can collide: "a.b"+"c"
# and "a"+"b.c"), in the lexical order of the values
# integer codes of a key column, ranked in the sort order of its values and
# matched exactly on them; integer64 values (package 'bit64') are compared on
# their exact decimal form, not on their bits read as doubles
exact_codes <- function(v) {
  if (inherits(v, "integer64")) {
    if (!isNamespaceLoaded("bit64"))
      stop("integer64 dimensions need the 'bit64' package to be loaded.",
           call. = FALSE)
    s                             <- as.character(v)
    u                             <- unique(s[!is.na(s)])
    neg                           <- startsWith(u, "-")
    mag                           <- sub("^-", "", u)
    u                             <- u[order(!neg,
      ifelse(neg, -nchar(mag), nchar(mag)),
      ifelse(neg, chartr("0123456789", "9876543210", mag), mag),
      method="radix")]
    return(match(s, u))
  }
  match(v, sort(unique(v)))
}

group_rows <- function(data, group_dimensions) {
  if (length(group_dimensions) == 0L) return(list(seq_len(nrow(data))))
  # match() on the sorted distinct values themselves: exact, also for values
  # that print alike (subsecond times, numbers one eps apart)
  codes                           <- lapply(as.data.frame(data)[group_dimensions],
                                            function(v)
    exact_codes(v))
  unname(split(seq_len(nrow(data)),
               do.call(interaction, c(unname(codes),
                                      list(drop=TRUE, lex.order=TRUE))),
               drop=TRUE))
}

# the values of the grouping dimensions as columns; a name that collides with
# an output column gets the prefix "group_", repeated until the name is free
# (so p becomes group_group_p when a dimension group_p exists)
group_columns <- function(group, reserved) {
  out                             <- as.data.frame(group, stringsAsFactors=FALSE,
                                                   optional=TRUE)
  final                           <- names(out)
  for (i in which(final %in% reserved)) {
    candidate                     <- final[i]
    while (candidate %in% c(reserved, final[-i], names(out)))
      candidate                   <- paste0("group_", candidate)
    final[i]                      <- candidate
  }
  names(out)                      <- final
  out
}

# one row per model record: the orders, constant and information criteria
model_table <- function(x) {
  info                            <- attr(x, "panelauto")
  if (!is.null(info$summary))     return(info$summary)
  rows                            <- lapply(x$models, function(record) {
    row                           <- data.frame(
      variable=record$variable, model_summary(record$model),
      error=if (is.null(record$error)) NA_character_ else record$error,
      stringsAsFactors=FALSE)
    group                         <- if (length(info$group_dimensions))
      group_columns(record$group, names(row)) else NULL
    if (is.null(group)) row else cbind(row[1L], group, row[-1L])
  })
  if (length(rows) == 0L) {
    out                           <- data.frame(variable=character(),
                                                model_summary(NULL)[0L, ],
                                                error=character(),
                                                stringsAsFactors=FALSE)
    out[ets_columns]              <- NULL
    return(out)
  }
  out                             <- do.call(rbind, rows)
  rownames(out)                   <- names(x$models)
  # the components of exponential smoothing models, only if there are any
  if (all(is.na(out$error_type))) out[ets_columns] <- NULL
  out
}

# the columns of exponential smoothing (forecast::ets) models
ets_columns <- c("error_type", "trend", "damped", "season", "m", "alpha",
                 "beta", "gamma", "phi", "sigma2")

model_summary <- function(model) {
  value                           <- function(expr)
    tryCatch(as.numeric(expr)[1L], error=function(e) NA_real_,
             warning=function(w) NA_real_)
  arma                            <- if (is.list(model) &&
                                         is.numeric(model$arma) &&
                                         length(model$arma) == 7L)
    model$arma else rep(NA_real_, 7L)
  coefficients                    <- if (is.null(model)) NULL else
    tryCatch(stats::coef(model), error=function(e) NULL)
  # forecast::ets: components (error, trend, season, damped) and parameters
  ets                             <- inherits(model, "ets") &&
                                     length(model$components) == 4L
  component                       <- function(i)
    if (ets) as.character(model$components[i]) else NA_character_
  parameter                       <- function(name)
    if (ets && name %in% names(model$par)) value(model$par[[name]]) else
      NA_real_
  data.frame(
    class=if (is.null(model)) NA_character_ else class(model)[1L],
    p=arma[1L], d=arma[6L], q=arma[2L],
    P=arma[3L], D=arma[7L], Q=arma[4L], period=arma[5L],
    constant=if (anyNA(arma) || is.null(coefficients)) NA else
      any(names(coefficients) %in% c("intercept", "mean", "drift")),
    loglik=if (is.null(model)) NA_real_ else value(stats::logLik(model)),
    aic   =if (is.null(model)) NA_real_ else value(stats::AIC(model)),
    aicc  =if (is.list(model) && is.numeric(model$aicc)) value(model$aicc) else
      NA_real_,
    bic   =if (is.null(model)) NA_real_ else value(stats::BIC(model)),
    nobs  =if (is.null(model)) NA_real_ else value(stats::nobs(model)),
    ncoef =if (is.null(coefficients)) NA_real_ else length(coefficients),
    error_type=component(1L), trend=component(2L),
    damped=if (ets) as.logical(model$components[4L]) else NA,
    season=component(3L),
    m     =if (ets) value(model$m) else NA_real_,
    alpha =parameter("alpha"), beta=parameter("beta"),
    gamma =parameter("gamma"), phi=parameter("phi"),
    sigma2=if (ets) value(model$sigma2) else NA_real_,
    stringsAsFactors=FALSE)
}

#' Summaries of the Models Estimated by panelauto
#'
#' \code{as.data.frame} gives one row per model record: the variable, the
#' values of the grouping dimensions, the class of the model, the ARIMA orders
#' \code{p}, \code{d}, \code{q}, \code{P}, \code{D}, \code{Q} and the
#' \code{period} (from the \code{arma} component of \code{stats::arima} and
#' \code{forecast::Arima} fits, otherwise \code{NA}), whether the model has a
#' constant (intercept, mean or drift), the log-likelihood, AIC, AICc (of
#' \code{forecast} fits), BIC, number of observations and of coefficients,
#' and the error message of a failed estimation. If any model is a
#' \code{forecast::ets} fit, the columns \code{error_type}, \code{trend},
#' \code{damped}, \code{season}, \code{m}, \code{alpha}, \code{beta},
#' \code{gamma}, \code{phi} and \code{sigma2} follow. It is the equivalent
#' of Stata's \code{r(models)} of \code{xtarimau} and \code{xtetsu}. \code{summary} adds \code{\link{panelauto_heterogeneity}}.
#' A grouping dimension whose name is also an output column (e.g. \code{p} or
#' \code{error}) appears as \code{group_<name>}, with the prefix repeated
#' while that name is taken (\code{group_group_p} when a dimension
#' \code{group_p} also exists), so all column names are unique.
#'
#' @param x,object an object of class \code{"panelauto"}.
#' @param row.names,optional unused, for compatibility with the generic.
#' @param ... unused.
#'
#' @return \code{as.data.frame}: a data frame. \code{summary}: an object of
#'   class \code{"summary.panelauto"} with components \code{models} (that data
#'   frame) and \code{heterogeneity}.
#'
#' @examples
#'   data <- data.frame(
#'       country = rep(c("A", "B"), each = 20L),
#'       year    = rep(2001:2020, 2L),
#'       y       = c(stats::arima.sim(list(ar = 0.5), 20L),
#'                   stats::arima.sim(list(ar = 0.2), 20L))
#'   )
#'   result <- panelauto(data, "y", c("country", "year"),
#'                       estimate = function(series)
#'                           stats::arima(series, order = c(1L, 0L, 0L)))
#'   as.data.frame(result)
#'   summary(result)
#'
#' @name summary.panelauto
#' @export
as.data.frame.panelauto <- function(x, row.names=NULL, optional=FALSE, ...)
  model_table(x)

#' @rdname summary.panelauto
#' @export
summary.panelauto <- function(object, ...)
  structure(list(models=model_table(object),
                 heterogeneity=panelauto_heterogeneity(object)),
            class="summary.panelauto")

#' @export
print.summary.panelauto <- function(x, ...) {
  cat("Best models for each time series:\n")
  print(x$models, ...)
  if (nrow(x$heterogeneity)) {
    cat("\nDispersion of the orders across the panels:\n")
    print(x$heterogeneity, ...)
  }
  invisible(x)
}

#' @export
print.panelauto <- function(x, ...) {
  info                            <- attr(x, "panelauto")
  failed                          <- sum(vapply(x$models, function(record)
    !is.null(record$error), logical(1L)))
  cat("panelauto: ", length(x$models), " model(s) in ", info$groups,
      " group(s) along '", info$time_dimension, "'",
      if (info$reverse) " (in reverse time order)", "\n", sep="")
  if (failed) cat("  failed estimations: ", failed, "\n", sep="")
  cat("  use summary() for the best models and panelauto_forecast() ",
      "for forecasts\n", sep="")
  invisible(x)
}

#' Dispersion of the Selected Orders Across Panels
#'
#' For every modeled variable and every ARIMA order (\code{p}, \code{d},
#' \code{q}, \code{P}, \code{D}, \code{Q}) or exponential smoothing
#' component (\code{error_type} coded 1 A, 2 M; \code{trend} and
#' \code{season} coded 0 N, 1 A, 2 M; \code{damped} 0 or 1, as in Stata's
#' \code{xtetsu}), gives the number of series, the
#' number of distinct orders, the most frequent order and its share, and the
#' mean and standard deviation of the order across the panels. It replaces
#' the \code{sdtest} option of Stata's \code{xtarimau}.
#'
#' The selected orders are discrete. Under a specified data-generating process
#' they do have a sampling distribution, but an ordinary variance test with a
#' null standard deviation of 0 (Stata's \code{sdtesti}) is not a valid test
#' of it: any variation rejects that null. The statistics describe how
#' heterogeneous the selected models are, without a test.
#'
#' @param x an object of class \code{"panelauto"}.
#'
#' @return A data frame with columns \code{variable}, \code{order},
#'   \code{series}, \code{distinct}, \code{mode}, \code{modal_share},
#'   \code{mean} and \code{sd}. Orders and components that are \code{NA} for
#'   all series are left out.
#'
#' @examples
#'   data <- data.frame(
#'       country = rep(c("A", "B", "C"), each = 20L),
#'       year    = rep(2001:2020, 3L),
#'       y       = stats::rnorm(60L)
#'   )
#'   result <- panelauto(data, "y", c("country", "year"),
#'                       estimate = function(series)
#'                           stats::arima(series, order = c(1L, 0L, 0L)))
#'   panelauto_heterogeneity(result)
#'
#' @export
panelauto_heterogeneity <- function(x) {
  if (!inherits(x, "panelauto"))
    stop("'x' must be a result of panelauto().",                call. = FALSE)
  table                           <- model_table(x)
  out                             <- list()
  # ETS components are coded as in Stata's xtetsu: error_type 1 A, 2 M;
  # trend and season 0 N, 1 A, 2 M; damped 0 or 1
  if (!is.null(table$error_type)) {
    table$error_type              <- match(table$error_type, c("A", "M"))
    table$trend                   <- match(table$trend, c("N", "A", "M")) - 1
    table$season                  <- match(table$season, c("N", "A", "M")) - 1
    table$damped                  <- as.numeric(table$damped)
  }
  orders                          <- intersect(c("p", "d", "q", "P", "D", "Q",
                                                 "error_type", "trend",
                                                 "damped", "season"),
                                               names(table))
  for (variable in unique(table$variable))
    for (order in orders) {
      values                      <- table[[order]][table$variable == variable]
      values                      <- values[!is.na(values)]
      if (length(values) == 0L)   next
      counts                      <- table(values)
      out[[length(out) + 1L]]     <- data.frame(
        variable=variable, order=order, series=length(values),
        distinct=length(counts),
        mode=as.numeric(names(counts)[which.max(counts)]),
        modal_share=max(counts) / length(values),
        mean=mean(values),
        sd=if (length(values) > 1L) stats::sd(values) else NA_real_,
        stringsAsFactors=FALSE)
    }
  if (length(out) == 0L)
    return(data.frame(variable=character(), order=character(),
                      series=integer(), distinct=integer(), mode=numeric(),
                      modal_share=numeric(), mean=numeric(), sd=numeric(),
                      stringsAsFactors=FALSE))
  do.call(rbind, out)
}

#' Forecasts of All Models Estimated by panelauto
#'
#' Forecasts every model of a \code{panelauto} result \code{h} periods ahead
#' and returns them in one long data frame. Uses \code{forecast::forecast}
#' when the \pkg{forecast} package is installed and supports the model, and
#' \code{stats::predict(model, n.ahead = h)} otherwise. \code{predict} may
#' return a list with \code{pred} and \code{se} (as for \code{stats::arima}),
#' which gives intervals, or \code{h} numeric point forecasts (a vector or a
#' \code{ts}), whose \code{lower} and \code{upper} are \code{NA}. With
#' \code{reverse = TRUE} in \code{panelauto}, the forecasts are backcasts:
#' \code{step} counts the periods before the first observation, and
#' \code{time} is \code{NA}.
#'
#' @param x an object of class \code{"panelauto"} with its models
#'   (\code{keep_models = TRUE}).
#' @param h positive whole number, default = \code{1}: the forecast horizon.
#' @param level numeric scalar in (0, 100), default = \code{95}: the level of
#'   the prediction interval.
#'
#' @return A data frame with columns \code{variable}, the grouping dimensions,
#'   \code{step}, \code{time} (the time of the \code{ts} forecast, counted
#'   from the last observation if the series has gaps), \code{mean},
#'   \code{lower} and \code{upper} (a grouping dimension named
#'   like one of these appears as \code{group_<name>}, with the prefix
#'   repeated while that name is taken). Records without a
#'   model (failed estimations) are left out; without any model, the result
#'   has these columns and no rows.
#'
#' @examples
#'   data <- data.frame(
#'       country = rep(c("A", "B"), each = 20L),
#'       year    = rep(2001:2020, 2L),
#'       y       = stats::rnorm(40L)
#'   )
#'   result <- panelauto(data, "y", c("country", "year"),
#'                       estimate = function(series)
#'                           stats::arima(series, order = c(1L, 0L, 0L)))
#'   panelauto_forecast(result, h = 2)
#'
#' @export
panelauto_forecast <- function(x, h=1, level=95) {
  if (!inherits(x, "panelauto"))
    stop("'x' must be a result of panelauto().",                call. = FALSE)
  if (!is.numeric(h) || length(h) != 1L || is.na(h) || h < 1 || h != round(h))
    stop("'h' must be a positive whole number.",                call. = FALSE)
  if (!is.numeric(level) || length(level) != 1L || is.na(level)              ||
      level <= 0 || level >= 100)
    stop("'level' must be a number between 0 and 100.",         call. = FALSE)
  info                            <- attr(x, "panelauto")
  if (!is.null(info$summary))
    stop("The models were dropped (keep_models = FALSE).",      call. = FALSE)
  has_forecast                    <- requireNamespace("forecast", quietly=TRUE)
  out                             <- list()
  for (name in names(x$models))   {
    record                        <- x$models[[name]]
    if (is.null(record$model))    next
    fc                            <- if (has_forecast)
      tryCatch(forecast::forecast(record$model, h=h, level=level),
               error=function(e) NULL) else NULL
    if (!is.null(fc) && !is.null(fc$mean)) {
      mean                        <- as.numeric(fc$mean)
      lower                       <- as.numeric(fc$lower[, 1L])
      upper                       <- as.numeric(fc$upper[, 1L])
      time                        <- as.numeric(stats::time(fc$mean))
    } else                        {
      prediction                  <- tryCatch(
        stats::predict(record$model, n.ahead=h),
        error=function(e) stop("Forecasting failed for ", name, ": ",
                               conditionMessage(e),             call. = FALSE))
      # a list with 'pred' (and 'se'), or the point forecasts alone
      point                       <- if (is.list(prediction)) prediction$pred
                                     else prediction
      if (!is.numeric(point) || length(point) != h)
        stop("Forecasting failed for ", name, ": predict() returned ",
             "neither a list with 'pred' nor ", h, " numeric point ",
             "forecasts.",                                      call. = FALSE)
      mean                        <- as.numeric(point)
      se                          <- if (is.list(prediction) &&
                                         !is.null(prediction$se))
        as.numeric(prediction$se) else rep(NA_real_, h)
      z                           <- stats::qnorm(0.5 + level / 200)
      lower                       <- mean - z * se
      upper                       <- mean + z * se
      time                        <- if (stats::is.ts(point))
        as.numeric(stats::time(point)) else rep(NA_real_, h)
    }
    # after the last observation, also in a series with gaps (see panelauto())
    if (!is.null(record$skipped)) time <- time + record$skipped
    if (info$reverse) time        <- rep(NA_real_, h)
    out[[length(out) + 1L]]       <- forecast_rows(record$variable,
                                                   record$group, info,
                                                   seq_len(h), time, mean,
                                                   lower, upper)
  }
  if (length(out) == 0L)          {
    # a typed empty result with the documented columns
    template                      <- forecast_rows(character(), list(), info,
                                                   integer(), numeric(),
                                                   numeric(), numeric(),
                                                   numeric())
    if (length(info$group_dimensions))
      template                    <- cbind(
        template[1L], group_columns(
          as.list(x$data[0L, info$group_dimensions, drop=FALSE]),
          names(template)), template[-1L])
    return(template)
  }
  out                             <- do.call(rbind, out)
  rownames(out)                   <- NULL
  out
}

# the forecast rows of one model: variable, grouping dimensions, step, ...
forecast_rows <- function(variable, group, info, step, time, mean, lower,
                          upper) {
  row                             <- data.frame(variable=rep(variable,
                                                             length(step)),
                                                step=step, time=time,
                                                mean=mean, lower=lower,
                                                upper=upper,
                                                stringsAsFactors=FALSE)
  if (length(info$group_dimensions) && length(group))
    row                           <- cbind(
      row[1L], group_columns(group, names(row))[rep(1L, length(step)), ,
                                                 drop=FALSE], row[-1L])
  row
}
