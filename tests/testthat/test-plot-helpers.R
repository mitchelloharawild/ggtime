tsbl_co2 <- as_tsibble(co2)
tsbl_ped <- dplyr::filter(
  tsibble::pedestrian,
  Sensor == "Southern Cross Station",
  yearmonth(Date) == yearmonth("2015 Jan")
)

test_that("gg_season() plots", {
  skip_on_cran()
  p <- gg_season(tsbl_co2, value)

  expect_equal(
    ggplot2::layer_data(p)$y,
    tsbl_co2$value
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p)$colour)),
    rep(12, 39)
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "index", y = "value")
  )

  p <- gg_season(tsbl_ped, Count, "day")

  expect_equal(
    ggplot2::layer_data(p)$y,
    tsbl_ped$Count
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p)$colour)),
    rep(24, 31)
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "Date_Time", y = "Count")
  )
})


test_that("gg_season() plot labels", {
  p <- gg_season(tsbl_co2, value, labels = "both")

  expect_equal(
    ggplot2::layer_data(p)$y,
    tsbl_co2$value
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p)$colour)),
    rep(12, 39)
  )
  expect_equal(
    c(ggplot2::layer_data(p, 2)$label, ggplot2::layer_data(p, 3)$label),
    c(paste0(1959:1997, " "), paste0(" ", 1959:1997))
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "index", y = "value")
  )
})

test_that("gg_season() facets", {
  skip_on_cran()
  p <- gg_season(tsbl_co2, value, facet_period = "10 year", labels = "both")

  # expect_equal(
  #   ggplot2::layer_data(p)$y,
  #   tsbl_co2$value
  # )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p)$colour)),
    rep(12, 39)
  )
  expect_equal(
    c(ggplot2::layer_data(p, 2)$label, ggplot2::layer_data(p, 3)$label),
    c(paste0(1959:1997, " "), paste0(" ", 1959:1997))
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "index", y = "value")
  )
})

test_that("gg_season() loops time, drawing seasonal connections in the margins", {
  p <- gg_season(tsbl_co2, value)
  expect_s3_class(p$coordinates, "CoordLoop")

  # A single line per series, rather than one per season
  d <- ggplot2::layer_data(p)
  expect_length(unique(d$group), 1L)

  # The line between seasons (Dec -> Jan) is cut at the loop boundary, with
  # each half drawn in the panel's margins
  b <- ggplot2::ggplot_build(p)
  coord <- b@layout$coord
  panel_params <- b@layout$panel_params[[1]]
  coord$distance(d$x, d$y, panel_params)
  drawn <- coord$transform(d, panel_params)
  expect_equal(range(drawn$x), c(0, 1))
  # The observations themselves (transformed without `distance()`, so as
  # points rather than a connected line) are centred within their month
  points <- coord$transform(d, panel_params)
  expect_equal(range(points$x), c(1 / 24, 23 / 24), tolerance = 0.01)

  p <- gg_season(tsbl_co2, value, polar = TRUE)
  expect_s3_class(p$coordinates, "CoordRadial")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("gg_season() supports legacy Date and POSIXct indices", {
  skip_on_cran()
  daily <- tsibble::tsibble(
    date = as.Date("2020-01-06") + 0:27,
    y = rep(1:7, 4),
    index = date
  )
  d <- ggplot2::layer_data(gg_season(daily, y, "week"))
  expect_equal(d$y, daily$y)
  expect_equal(as.numeric(table(d$colour)), rep(7, 4))

  p <- gg_season(tsbl_ped, Count, "week")
  x <- ggplot2::ggplot_build(p)@layout$panel_params[[1]]$x
  expect_equal(
    x$get_labels()[!is.na(x$breaks)],
    c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  )
})

test_that("gg_season() breaks the time axis at observations", {
  p <- gg_season(tsbl_co2, value)
  built <- ggplot2::ggplot_build(p)
  x <- built@layout$panel_params[[1]]$x
  breaks <- x$breaks[!is.na(x$breaks)]
  expect_length(breaks, 12)
  expect_true(all(breaks %in% built@data[[1]]$x))
})

test_that("gg_season() loops weekly data over ISO week-years", {
  weekly <- tsibble::tsibble(
    week = tsibble::yearweek(as.Date("2019-01-07") + 7 * (0:155)),
    y = seq_len(156),
    index = week
  )
  p <- gg_season(weekly, y)
  expect_s3_class(p$coordinates$time_loops, "mixtime::tu_isoyear")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("gg_subseries() plots", {
  skip_on_cran()
  p <- gg_subseries(tsbl_co2, value)

  expect_equal(
    ggplot2::layer_data(p)$y,
    tsbl_co2$value[order((seq_along(tsbl_co2$value) - 1) %% 12)]
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p)$PANEL)),
    rep(39, 12)
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "index", y = "value")
  )

  p <- gg_subseries(tsbl_ped, Count, "day")

  expect_equal(
    ggplot2::layer_data(p)$y,
    tsbl_ped$Count[order((seq_along(tsbl_ped$Count) - 1) %% 24)]
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p)$PANEL)),
    rep(31, 24)
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "Date_Time", y = "Count")
  )
})

test_that("gg_lag() plots", {
  p <- gg_lag(tsbl_co2, value)

  expect_equal(
    ggplot2::layer_data(p, 2)$x,
    do.call(
      c,
      map(seq_len(9), function(i) {
        tsbl_co2$value[seq_len(length(tsbl_co2$value) - i)]
      })
    )
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p, 2)$PANEL)),
    length(tsbl_co2$value) - seq_len(9)
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "lag(value, n)", y = "value")
  )

  p <- gg_lag(tsbl_co2, value, lags = c(1, 4, 9))

  expect_equal(
    ggplot2::layer_data(p, 2)$x,
    do.call(
      c,
      map(c(1, 4, 9), function(i) {
        tsbl_co2$value[seq_len(length(tsbl_co2$value) - i)]
      })
    )
  )
  expect_equal(
    as.numeric(table(ggplot2::layer_data(p, 2)$PANEL)),
    length(tsbl_co2$value) - c(1, 4, 9)
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "lag(value, n)", y = "value")
  )
})

test_that("gg_tsdisplay() plots", {
  p <- gg_tsdisplay(tsbl_co2, value)

  expect_s3_class(
    p,
    "gg_tsensemble"
  )

  expect_equal(
    ggplot2::layer_data(p[[1]], 1)$y,
    tsbl_co2$value
  )

  p_built <- ggplot2::ggplot_build(p[[1]])

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "index", y = "value")
  )

  p <- p + ggplot2::labs(x = "x", y = "y", title = "title")

  p_built <- ggplot2::ggplot_build(p[[1]])

  expect_equal(
    p_built$plot$labels[c("x", "y", "title")],
    list(x = "x", y = "y", title = "title")
  )

  p_built <- ggplot2::ggplot_build(p[[2]])

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "lag [1M]", y = "acf")
  )

  p_built <- ggplot2::ggplot_build(p[[3]])

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "index", y = "value")
  )

  p <- gg_tsdisplay(tsbl_co2, value, plot_type = "histogram")

  p_built <- ggplot2::ggplot_build(p[[3]])

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "value", y = "count"),
    ignore_attr = TRUE
  )

  p <- gg_tsdisplay(tsbl_co2, value, plot_type = "scatter")

  expect_equal(
    ggplot2::layer_data(p[[3]], 1)$y,
    tsbl_co2$value
  )

  p_built <- ggplot2::ggplot_build(p[[3]])

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = expression(Y[t - 1]), y = expression(Y[t]))
  )

  p <- gg_tsdisplay(tsbl_co2, value, plot_type = "spectrum")

  p_built <- ggplot2::ggplot_build(p[[3]])

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "frequency", y = "spectrum")
  )
})

test_that("gg_arma() plots", {
  skip_on_cran()
  skip_if_not_installed("fable")
  mdl <- tsbl_co2 %>%
    fabletools::model(fable::ARIMA(value ~ 0 + pdq(1, 1, 1) + PDQ(1, 1, 2)))

  p <- gg_arma(mdl)
  smmry <- fabletools::glance(mdl)
  ar_roots <- smmry$ar_roots[[1]]
  ma_roots <- smmry$ma_roots[[1]]

  expect_equal(
    ggplot2::layer_data(p, 4)$y,
    c(Im(1 / ar_roots), Im(1 / ma_roots))
  )
  expect_equal(
    ggplot2::layer_data(p, 4)$x,
    c(Re(1 / ar_roots), Re(1 / ma_roots))
  )
  expect_equal(
    ggplot2::layer_data(p, 4)$PANEL,
    factor(c(rep_along(ar_roots, 1), rep_along(ma_roots, 2)))
  )

  p_built <- ggplot2::ggplot_build(p)

  expect_equal(
    p_built$plot$labels[c("x", "y")],
    list(x = "Re(1/root)", y = "Im(1/root)")
  )
})

test_that("as_period_granule() parses periods without lubridate", {
  cal <- mixtime::cal_gregorian
  expect_equal(as_period_granule("year", NULL), cal$year(1L))
  expect_equal(as_period_granule("2 weeks", NULL), mixtime::cal_isoweek$week(2L))
  expect_equal(as_period_granule("1y", NULL), cal$year(1L))
  expect_equal(as_period_granule("3m", NULL), cal$month(3L))
  expect_equal(as_period_granule("3M", NULL), cal$month(3L))
  expect_equal(as_period_granule("10min", NULL), cal$minute(10L))
  expect_equal(as_period_granule("10 mins", NULL), cal$minute(10L))
  expect_equal(as_period_granule("Quarter", NULL), cal$quarter(1L))
  expect_equal(as_period_granule("s", NULL), cal$second(1L))
  expect_equal(as_period_granule(12, cal$month(1L)), cal$month(12L))
  expect_equal(
    as_period_granule(mixtime::weeks(2L), NULL),
    mixtime::cal_isoweek$week(2L)
  )

  # lubridate periods are read from their slots
  expect_equal(as_period_granule(lubridate::years(1), NULL), cal$year(1L))
  expect_equal(
    as_period_granule(lubridate::weeks(2), NULL),
    mixtime::cal_isoweek$week(2L)
  )

  expect_error(as_period_granule("fortnight", NULL), "must be a number")
  expect_error(as_period_granule("1d 2h", NULL), "must be a number")
  expect_error(as_period_granule("1.5 hours", NULL), "must be a number")
})

mixtime_tsbl <- function(index) {
  tsibble::tsibble(t = index, y = seq_along(index), index = t)
}

# tsibble supports mixtime indices with either a granule interval or a
# `<mixtime_interval>` (an interval record computed from the mixtime index)
skip_if_no_mixtime_tsibble <- function() {
  interval <- tryCatch(
    tsibble::interval(
      mixtime_tsbl(mixtime::yearmonth(as.Date("2020-01-01") + c(0, 31)))
    ),
    error = function(e) NULL
  )
  skip_if_not(
    is_granule(interval) || inherits(interval, "mixtime_interval"),
    "tsibble doesn't support mixtime indices"
  )
}

test_that("gg_season() and gg_subseries() support mixtime indices", {
  skip_on_cran()
  skip_if_no_mixtime_tsibble()
  monthly <- mixtime_tsbl(
    mixtime::yearmonth(seq(as.Date("2018-01-01"), by = "month", length.out = 36))
  )

  p <- gg_season(monthly, y)
  d <- ggplot2::layer_data(p)
  expect_equal(d$y, monthly$y)
  expect_equal(as.numeric(table(d$colour)), rep(12, 3))
  expect_no_error(ggplot2::ggplot_build(gg_season(monthly, y, polar = TRUE)))
  expect_no_error(ggplot2::ggplot_build(gg_season(monthly, y, "2 years")))
  expect_no_error(ggplot2::ggplot_build(gg_season(monthly, y, 12)))
  expect_no_error(ggplot2::ggplot_build(
    gg_season(monthly, y, mixtime::years(1L))
  ))
  expect_error(gg_season(monthly, y, 1), "at least one observation")

  p <- gg_subseries(monthly, y)
  expect_equal(levels(p$data$id), month.abb)
  expect_no_error(ggplot2::ggplot_build(p))

  daily <- mixtime_tsbl(
    mixtime::date(seq(as.Date("2020-01-06"), by = "day", length.out = 28))
  )
  d <- ggplot2::layer_data(gg_season(daily, y, "week"))
  expect_equal(as.numeric(table(d$colour)), rep(7, 4))
  expect_no_error(ggplot2::ggplot_build(gg_subseries(daily, y, "week")))
})

test_that("autoplot.tbl_ts() labels the axis with the compact interval", {
  skip_if_no_mixtime_tsibble()
  monthly <- mixtime_tsbl(
    mixtime::yearmonth(seq(as.Date("2018-01-01"), by = "month", length.out = 24))
  )
  expect_equal(format_interval(tsibble::interval(monthly)), "1M")
  expect_equal(ggplot2::autoplot(monthly, y)$labels$x, "t [1M]")
})

test_that("gg_lag() supports mixtime indices", {
  skip_if_no_mixtime_tsibble()
  monthly <- mixtime_tsbl(
    mixtime::yearmonth(seq(as.Date("2018-01-01"), by = "month", length.out = 36))
  )
  p <- gg_lag(monthly, y)
  expect_equal(levels(p$data$season), month.abb)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_no_error(ggplot2::ggplot_build(gg_lag(monthly, y, "year")))

  daily <- mixtime_tsbl(
    mixtime::date(seq(as.Date("2020-01-06"), by = "day", length.out = 28))
  )
  expect_equal(
    levels(gg_lag(daily, y)$data$season),
    c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  )

  hourly <- mixtime_tsbl(
    mixtime::as_mixtime(as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:71)
  )
  expect_length(levels(gg_lag(hourly, y)$data$season), 24)
})

test_that("granule intervals have default seasonal periods", {
  skip_if_no_mixtime_tsibble()
  cal <- mixtime::cal_gregorian
  expect_equal(default_period_granule(cal$month(1L)), cal$year(1L))
  expect_equal(default_period_granule(cal$day(1L)), cal$year(1L))
  expect_equal(
    default_period_granule(cal$day(1L), "smallest"),
    mixtime::cal_isoweek$week(1L)
  )
  expect_equal(default_period_granule(cal$hour(1L), "smallest"), cal$day(1L))
  expect_null(default_period_granule(cal$year(1L)))
  expect_true(interval_is_seasonal(cal$month(1L)))
  expect_false(interval_is_seasonal(cal$year(1L)))
  expect_false(interval_is_seasonal(NULL))
  expect_equal(
    default_period_granule(cal$day(1L), "smallest", fixed = TRUE),
    mixtime::cal_isoweek$week(1L)
  )
  expect_null(
    default_period_granule(mixtime::cal_isoweek$week(1L), fixed = TRUE)
  )
})

test_that("observations_per_period() is NA for irregular cardinalities", {
  cal <- mixtime::cal_gregorian
  expect_equal(observations_per_period(cal$month(1L), cal$year(1L)), 12)
  expect_equal(observations_per_period(cal$hour(1L), cal$day(1L)), 24)
  expect_equal(observations_per_period(cal$minute(30L), cal$hour(1L)), 2)
  expect_identical(observations_per_period(cal$day(1L), cal$month(1L)), NA_real_)
  expect_identical(
    observations_per_period(mixtime::cal_isoweek$week(1L), cal$year(1L)),
    NA_real_
  )
  expect_identical(observations_per_period(NULL, cal$year(1L)), NA_real_)
})

test_that("interval_as_granule() converts tsibble intervals to a granule", {
  cal <- mixtime::cal_gregorian
  interval_of <- function(index, ...) {
    tsibble::interval(tsibble::tsibble(t = index, index = t, ...))
  }
  months <- seq(as.Date("2020-01-01"), by = "month", length.out = 3)
  expect_s3_class(
    interval_as_granule(interval_of(tsibble::yearmonth(months))),
    "mixtime::tu_month"
  )
  expect_s3_class(
    interval_as_granule(interval_of(as.POSIXct(months[1]) + c(0, 1800, 3600))),
    "mixtime::tu_minute"
  )
  expect_s3_class(interval_as_granule(cal$day(1L)), "mixtime::tu_day")
  expect_s3_class(
    interval_as_granule(list(cal$day(1L))),
    "mixtime::tu_day"
  )

  # Intervals without a single calendar unit
  expect_null(interval_as_granule(interval_of(1:3)))
  expect_null(interval_as_granule(
    interval_of(months[c(1, 3)], regular = FALSE)
  ))
  expect_null(interval_as_granule(list(cal$hour(1L), cal$minute(30L))))
})

test_that("lag_to_duration() converts lags to mixtime durations", {
  cal <- mixtime::cal_gregorian
  lag <- function(x, interval) {
    vctrs::new_vctr(x, interval = interval, class = "cf_lag")
  }

  expect_equal(
    lag_to_duration(lag(0:3, cal$month(1L))),
    mixtime::duration(c(0, 1, 2, 3), cal$month(1L))
  )
  # Lags are counts of the interval, whatever its size
  expect_equal(
    format(lag_to_duration(lag(2, cal$hour(3L)))),
    format(mixtime::duration(2, cal$hour(3L)))
  )
  expect_equal(
    lag_to_duration(lag(1:2, list(cal$day(1L)))),
    mixtime::duration(c(1, 2), cal$day(1L))
  )
  # Without a single regular unit, lags stay as counts
  expect_equal(lag_to_duration(lag(1:2, NULL)), c(1, 2))
  expect_equal(lag_to_duration(lag(1:2, list(cal$hour(1L), cal$minute(1L)))), c(1, 2))
})

test_that("autoplot.tbl_cf() plots lags as mixtime durations", {
  skip_if_no_mixtime_tsibble()
  # feasts <= 0.5.0 returned `cf_lag` lags and registered them as a valid
  # tsibble index; later feasts versions return mixtime durations instead.
  # Register those methods here so this test of the legacy class does not
  # depend on the installed feasts version.
  local_mocked_s3_method("index_valid", "cf_lag", function(x) TRUE)
  local_mocked_s3_method("interval_pull", "cf_lag", function(x) attr(x, "interval"))
  monthly <- mixtime_tsbl(mixtime::yearmonth(as.Date("2020-01-01") + c(0, 31)))
  cf <- tibble::tibble(
    lag = vctrs::new_vctr(
      0:12,
      interval = tsibble::interval(monthly),
      class = "cf_lag"
    ),
    acf = cos(0:12)
  )
  cf <- tsibble::new_tsibble(
    tsibble::as_tsibble(cf, index = "lag"),
    num_obs = tibble::tibble(.len = 100),
    class = "tbl_cf"
  )
  p <- ggplot2::autoplot(cf)
  expect_true(mixtime::is_mixtime(p$data$lag))
  expect_equal(p$labels$x, "lag [1M]")
  expect_no_error(ggplot2::ggplot_build(p))

  # Seasonal lags are broken at, labelled as counts since the axis title has
  # the unit (#37).
  labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  expect_equal(labels[!is.na(labels)], c("0", "3", "6", "9", "12"))
})

test_that("lag_to_duration() passes mixtime durations through", {
  d <- mixtime::duration(0:3, mixtime::cal_gregorian$month(1L))
  expect_identical(lag_to_duration(d), d)
  expect_equal(
    lag_to_duration(0:3, mixtime::cal_gregorian$month(1L)),
    mixtime::duration(0:3, mixtime::cal_gregorian$month(1L))
  )
})

test_that("autoplot.tbl_cf() accepts a mixtime duration lag index", {
  skip_if_no_mixtime_tsibble()
  cf <- tibble::tibble(
    lag = mixtime::duration(0:12, mixtime::cal_gregorian$month(1L)),
    acf = cos(0:12)
  )
  cf <- tryCatch(
    tsibble::new_tsibble(
      tsibble::as_tsibble(cf, index = "lag"),
      num_obs = tibble::tibble(.len = 100),
      class = "tbl_cf"
    ),
    error = function(e) skip("tsibble can't index by duration")
  )
  p <- ggplot2::autoplot(cf)
  expect_equal(p$labels$x, "lag [1M]")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("ACF-based plots support mixtime indices", {
  skip_on_cran()
  skip_if_no_mixtime_tsibble()
  skip_if_not_installed("feasts")
  skip_if_not_installed("fable")
  set.seed(1)
  indices <- list(
    monthly = list(
      index = mixtime::yearmonth(
        seq(as.Date("2015-01-01"), by = "month", length.out = 60)
      ),
      label = "lag [1M]"
    ),
    daily = list(
      index = mixtime::date(
        seq(as.Date("2020-01-06"), by = "day", length.out = 120)
      ),
      label = "lag [1D]"
    ),
    hourly = list(
      index = mixtime::as_mixtime(
        as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:119
      ),
      label = "lag [1h]"
    )
  )
  for (x in indices) {
    data <- mixtime_tsbl(x$index)
    data$y <- rnorm(nrow(data))
    acf <- tryCatch(
      feasts::ACF(data, y),
      error = function(e) skip("feasts doesn't support mixtime intervals")
    )
    p <- ggplot2::autoplot(acf)
    expect_equal(p$labels$x, x$label)
    expect_no_error(ggplot2::ggplot_build(p))

    expect_no_error(ggplot2::ggplot_build(gg_lag(data, y)))
    expect_no_error(gg_tsdisplay(data, y))

    mbl <- fabletools::model(data, fable::NAIVE(y))
    expect_no_error(gg_tsresiduals(mbl))
  }
})

test_that("gg_season() errors clearly on zero-row data", {
  empty <- dplyr::filter(tsbl_co2, index > max(index))
  expect_error(
    gg_season(empty, value),
    "at least one observation"
  )
})

cf_with_dist <- function(cf, sd_scale = 1) {
  n <- attr(cf, "num_obs")$.len[1]
  nm <- intersect(c("acf", "pacf", "ccf"), names(cf))
  est <- cf[[nm]]
  # Modify columns directly to retain the tbl_cf class and attributes
  cf[[".estimate"]] <- est
  cf[[nm]] <- distributional::dist_normal(est, sd_scale / sqrt(n))
  cf
}

test_that("autoplot.tbl_cf() draws intervals for distribution columns", {
  skip_if_not_installed("feasts")
  skip_if_no_mixtime_tsibble()
  set.seed(1)
  data <- mixtime_tsbl(mixtime::yearmonth(
    seq(as.Date("2015-01-01"), by = "month", length.out = 60)
  ))
  data$y <- rnorm(60)
  data$x <- rnorm(60)
  acf <- tryCatch(feasts::ACF(data, y), error = function(e) skip("feasts ACF failed"))
  acf <- cf_with_dist(acf)
  expect_s3_class(acf, "tbl_cf")

  p <- ggplot2::autoplot(acf)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomLinerange" %in% geoms)
  expect_true("GeomPoint" %in% geoms)
  # White-noise bands are dropped by default for distributions
  expect_equal(sum(geoms == "GeomHline"), 1) # only the zero line
  pw <- ggplot2::autoplot(acf, bands = "white_noise")
  geomsw <- vapply(pw$layers, function(l) class(l$geom)[1], character(1))
  expect_equal(sum(geomsw == "GeomHline"), 2) # zero line and reference bands
  expect_equal(
    sum(vapply(ggplot2::autoplot(acf, bands = "none")$layers, function(l) class(l$geom)[1], character(1)) == "GeomHline"),
    1
  )
  expect_error(ggplot2::autoplot(acf, bands = "bartlett"), "bands")
  b <- ggplot2::ggplot_build(p)
  expect_equal(b$data[[1]]$ymin, b$data[[1]]$y - qnorm(0.975) / sqrt(60), tolerance = 1e-6)

  # Estimates come from .estimate, not the distribution mean
  acf2 <- acf
  acf2[[".estimate"]] <- acf2[[".estimate"]] + 0.01
  b2 <- ggplot2::ggplot_build(ggplot2::autoplot(acf2))
  expect_equal(b2$data[[1]]$y, acf[[".estimate"]] + 0.01)

  # No intervals when level is NULL
  p0 <- ggplot2::autoplot(acf, level = NULL)
  geoms0 <- vapply(p0$layers, function(l) class(l$geom)[1], character(1))
  expect_false("GeomLinerange" %in% geoms0)
  expect_equal(sum(geoms0 == "GeomHline"), 1) # only the zero line
  expect_no_error(ggplot2::ggplot_build(p0))

  # Numeric path is unchanged
  pn <- ggplot2::autoplot(feasts::ACF(data, y))
  geomsn <- vapply(pn$layers, function(l) class(l$geom)[1], character(1))
  expect_false("GeomLinerange" %in% geomsn)
  expect_equal(sum(geomsn == "GeomHline"), 2) # white-noise bands by default
  pn0 <- ggplot2::autoplot(feasts::ACF(data, y), bands = "none")
  expect_equal(sum(vapply(pn0$layers, function(l) class(l$geom)[1], character(1)) == "GeomHline"), 1)

  # CCF with negative lags
  ccf <- cf_with_dist(feasts::CCF(data, y, x))
  pc <- ggplot2::autoplot(ccf, level = 90)
  bc <- ggplot2::ggplot_build(pc)
  expect_true(min(bc$data[[1]]$x) < 0)
  expect_true("GeomLinerange" %in% vapply(pc$layers, function(l) class(l$geom)[1], character(1)))
})

test_that("autoplot.tbl_cf() facets distribution columns by key", {
  skip_if_not_installed("feasts")
  skip_if_no_mixtime_tsibble()
  set.seed(2)
  data <- mixtime_tsbl(mixtime::yearmonth(
    seq(as.Date("2015-01-01"), by = "month", length.out = 60)
  ))
  idx <- names(data)[1]
  data <- tibble::as_tibble(data)
  data <- vctrs::vec_rbind(
    dplyr::mutate(data, k = "a", y = rnorm(60)),
    dplyr::mutate(data, k = "b", y = rnorm(60))
  )
  data <- tsibble::as_tsibble(data, index = tidyselect::all_of(idx), key = k)
  acf <- tryCatch(feasts::ACF(data, y), error = function(e) skip("feasts ACF failed"))
  p <- ggplot2::autoplot(cf_with_dist(acf))
  expect_s3_class(p$facet, "FacetGrid")
  expect_no_error(ggplot2::ggplot_build(p))
})
