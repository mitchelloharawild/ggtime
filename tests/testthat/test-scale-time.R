scale_labels <- function(p, aes = "x") {
  params <- ggplot_build(p)$layout$panel_params[[1]][[aes]]
  labels <- params$get_labels()
  labels[!is.na(labels)]
}

test_that("durations are labelled as durations", {
  df <- data.frame(x = mixtime::days(1:10), y = 1:10)
  p <- ggplot(df, aes(x, y)) + geom_line()

  # Not "1970-01-03", which measures the duration from the epoch as if it were
  # a time point.
  expect_match(scale_labels(p), "days$")
})

test_that("time_breaks on durations are labelled as durations", {
  df <- data.frame(x = mixtime::quarters(0:20), y = 1)
  p <- ggplot(df, aes(x, y)) +
    geom_point() +
    scale_x_mixtime(time_breaks = mixtime::quarters(4L))

  # Not "1970 Q1", "1971 Q1", ... measured from the epoch (#38).
  expect_equal(scale_labels(p), paste(seq(0, 20, by = 4), "quarters"))
  # Durations aren't aligned within a granule, so neither are their breaks.
  breaks <- ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks()
  expect_equal(breaks[!is.na(breaks)], seq(0, 20, by = 4))
})

test_that("default breaks step by how the chronon nests in coarser granules", {
  skip_on_cran()
  breaks_of <- function(x) {
    p <- ggplot(data.frame(x = x, y = 1), aes(x, y)) + geom_point()
    scale_labels(p)
  }

  # Four quarters to a year, not round numbers of quarters (#37).
  expect_equal(
    breaks_of(mixtime::quarters(0:20)),
    paste(seq(0, 20, by = 4), "quarters")
  )
  # Seven days to a week.
  expect_equal(
    breaks_of(mixtime::days(0:28)),
    paste(seq(0, 28, by = 7), "days")
  )
  # Time points are aligned to the coarser granule: every second January
  # rather than every 20th month, labelled by the years they start.
  expect_equal(
    breaks_of(mixtime::yearmonth(600:720)),
    as.character(seq(2020, 2030, by = 2))
  )
  # Weeks start on a Monday.
  expect_equal(
    breaks_of(mixtime::date("2021-01-01") + 0:27),
    c("2021-01-04", "2021-01-11", "2021-01-18", "2021-01-25")
  )
  # And days at midnight in the chronon's own time zone.
  expect_match(
    breaks_of(
      mixtime::datetime("2021-01-01 05:00:00", tz = "Australia/Melbourne") +
        mixtime::hours(0:72)
    ),
    "(00|12):00$"
  )
})

test_that("mixed granularity durations share the finest chronon", {
  df <- data.frame(
    x = c(mixtime::days(1:5), mixtime::hours(c(140, 160))),
    y = 1:7
  )
  p <- ggplot(df, aes(x, y)) + geom_point()

  expect_match(scale_labels(p), "hours$")
})

test_that("durations can't be scaled alongside other modes of time", {
  df <- data.frame(
    x = c(mixtime::days(1:3), mixtime::date("2021-01-01")),
    y = 1:4
  )
  p <- ggplot(df, aes(x, y)) + geom_point()

  expect_error(ggplot_build(p), "alongside other modes of time")
})

test_that("time points are unaffected by duration handling", {
  df <- data.frame(x = mixtime::yearmonth(600:611), y = 1:12)
  p <- ggplot(df, aes(x, y)) + geom_line()

  expect_match(scale_labels(p), "^20[0-9]{2} [A-Z][a-z]{2}")
})

test_that("break widths must be a single duration", {
  # `fullseq()` steps by the width, and `seq()` would silently use only the
  # first of several.
  expect_error(
    scale_x_mixtime(time_breaks = c(mixtime::months(1L), mixtime::years(1L))),
    "`time_breaks` must be a single duration"
  )
  expect_error(
    scale_x_mixtime(time_minor_breaks = mixtime::months(1:2)),
    "`time_minor_breaks` must be a single duration"
  )
  expect_no_error(scale_x_mixtime(time_breaks = mixtime::months(1L)))

  # A time point says when, not how long.
  expect_error(
    scale_x_mixtime(time_breaks = mixtime::yearmonth(600L)),
    "`time_breaks` must be a duration, not a time point"
  )
})

test_that("break widths reject strings", {
  # Parsing a string like "1 year" into a duration would need mixtime's own
  # (unexported) parser. For now, only durations and granules are accepted.
  expect_error(
    scale_x_mixtime(time_breaks = "1 year"),
    "`time_breaks` must be a duration or a granule"
  )
})

test_that("break widths can be given as a granule directly", {
  df <- data.frame(x = mixtime::yearmonth(600:635), y = 1:36)
  p <- ggplot(df, aes(x, y)) + geom_line()

  # `mixtime::years()` and friends keep the duration inside a vecvec wrapper,
  # which `seq()` won't step by. Reducing it to the granule it steps by gives
  # the same breaks as passing that granule directly.
  expect_equal(
    scale_labels(p + scale_x_mixtime(time_breaks = mixtime::years(1L))),
    scale_labels(
      p + scale_x_mixtime(time_breaks = mixtime::cal_gregorian$year(1L))
    )
  )
  # A duration of more than one unit steps by all of it, rather than by one.
  expect_equal(
    scale_labels(p + scale_x_mixtime(time_breaks = mixtime::years(2L))),
    scale_labels(
      p + scale_x_mixtime(time_breaks = mixtime::cal_gregorian$year(2L))
    )
  )
})

test_that("time_breaks steps through the limits by a duration", {
  # `breaks_time_seq()` walks the limits with mixtime's calendrical arithmetic,
  # since `scales::fullseq()` has no method for the `<mt_time>` that a mixtime
  # scale's limits arrive as.
  df <- data.frame(x = mixtime::date("2020-01-06") + 0:60, y = 1:61)
  p <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(time_breaks = mixtime::weeks(1L))

  breaks <- ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks()
  breaks <- breaks[!is.na(breaks)]
  expect_gt(length(breaks), 1L)

  # Weekly breaks land on the middle of each ISO week (Thursday noon), where
  # the scale centres weekly data, rather than at a fixed stride from the
  # limits.
  expect_equal(unique(diff(breaks)), 7)
  expect_equal(
    unique(weekdays(as.Date(breaks, origin = "1970-01-01"))),
    weekdays(as.Date("2020-01-09"))
  )
})

test_that("coarser discrete breaks are placed at the start of each time point", {
  # mixtime refuses to convert a discrete month to days (which day?), so the
  # breaks must be read as the continuous start of each month.
  df <- data.frame(x = mixtime::date("2021-01-01") + 0:89, y = 1:90)
  p <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(breaks = mixtime::yearmonth("2021 Jan") + 0:2)

  breaks <- ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks()
  expect_equal(
    as.Date(breaks[!is.na(breaks)], origin = "1970-01-01"),
    as.Date(c("2021-01-01", "2021-02-01", "2021-03-01"))
  )
})

test_that("time_labels formats breaks with a mixtime format string", {
  # The weekday of a Gregorian date is a day within an ISO week, so labelling it
  # crosses calendars -- which is the point of mixtime's format strings.
  weekday <- "{cyc(day, cal_isoweek$week, label = TRUE, abbreviate = TRUE)}"
  df <- data.frame(x = mixtime::date("2020-01-06") + 0:6, y = 1:7)
  p <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(
      time_breaks = mixtime::days(1L),
      time_labels = weekday,
      align_discrete = 0
    )

  expect_setequal(
    setdiff(scale_labels(p), "NA"),
    weekdays(as.Date("2020-01-06") + 0:6, TRUE)
  )
})

test_that("default labels drop the within-chronon position when breaks are whole", {
  # Daily breaks land at midnight, so every break's within-day position is
  # 0.0% -- format that as a plain date rather than "2024-01-08 0.0%".
  df <- data.frame(x = mixtime::date("2024-01-01") + 0:20, y = 1:21)
  p <- ggplot(df, aes(x, y)) + geom_line() + scale_x_mixtime()

  labels <- setdiff(scale_labels(p), "NA")
  expect_true(length(labels) > 0)
  expect_false(any(grepl("%", labels, fixed = TRUE)))
  expect_match(labels, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
})

test_that("fractional within-chronon positions are still shown", {
  # A warp can place breaks partway through a chronon; that fractional
  # position should still be reported rather than always dropped.
  month_starts <- mixtime::yearmonth("2020 Dec") + 0:5
  df <- data.frame(x = mixtime::date("2021-01-01") + 0:89, y = 1:90)
  p <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(
      breaks = mixtime::date("2021-01-15") + c(0, 30, 60),
      transform = transform_warp(month_starts + 0)
    )

  labels <- setdiff(scale_labels(p), "NA")
  expect_true(length(labels) > 0)
  expect_true(all(grepl("%", labels, fixed = TRUE)))
})

test_that("time_labels formats timezone-aware breaks", {
  tz <- "Australia/Melbourne"
  df <- data.frame(
    x = mixtime::datetime(seq(
      as.POSIXct("2020-01-06 00:00:00", tz = tz),
      by = "1 day",
      length.out = 7
    )),
    y = 1:7
  )
  p <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(
      time_breaks = mixtime::days(1L),
      time_labels = "{cyc(day, month)}",
      align_discrete = 0
    )

  expect_setequal(setdiff(scale_labels(p), "NA"), sprintf("%02d", 6:12))
})

test_that("default labels leave the axis's timezone out", {
  skip_on_cran()
  # Every break of an axis shares its timezone, so naming it on each label
  # repeats what the axis as a whole says once.
  tz <- "Australia/Melbourne"
  df <- data.frame(
    x = mixtime::datetime(seq(
      as.POSIXct("2020-01-06 00:00:00", tz = tz),
      by = "1 hour",
      length.out = 72
    )),
    y = 1:72
  )
  p <- ggplot(df, aes(x, y)) + geom_line()

  # Breaks of seconds labelled by the minutes they start, ...
  expect_match(
    scale_labels(p),
    "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}$"
  )
  # ... and breaks labelled at the granule they step by.
  expect_match(
    scale_labels(p + scale_x_mixtime(time_breaks = mixtime::days(1L))),
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
  )

  # `time_labels` can still ask for it.
  expect_match(
    setdiff(
      scale_labels(
        p + scale_x_mixtime(time_labels = "{cyc(day, month)} {tz(.time)}")
      ),
      "NA"
    ),
    "^[0-9]{2} AEDT$"
  )
})

test_that("time_breaks labels name the granule the breaks step by", {
  df <- data.frame(
    x = mixtime::datetime("2015-01-01 00:00:00") + 3600 * (0:200),
    y = 1:201
  )
  p <- ggplot(df, aes(x, y)) + geom_line()

  # A break stepped by a granule lands within one of that granule's
  # instances, so the label names the instance ("2015-01-01") rather than the
  # instant it sits at in the scale's own chronon ("2015-01-01 12:00:00").
  expect_match(
    scale_labels(p + scale_x_mixtime(time_breaks = mixtime::days(1L))),
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
  )
  # Months are broken at their middles, so this needs more than a fortnight.
  df_months <- data.frame(
    x = mixtime::datetime("2015-01-01 00:00:00") + 3600 * (0:2000),
    y = 1:2001
  )
  expect_match(
    scale_labels(
      ggplot(df_months, aes(x, y)) +
        geom_line() +
        scale_x_mixtime(time_breaks = mixtime::months(1L))
    ),
    "^[0-9]{4} [A-Z][a-z]{2}$"
  )
  # Breaks the scale did not step by a granule are labelled as before.
  expect_match(scale_labels(p), "^[0-9]{4}-[0-9]{2}-[0-9]{2} ")

  # Labels the user asked for are not overridden.
  expect_equal(
    setdiff(
      scale_labels(
        p +
          scale_x_mixtime(
            time_breaks = mixtime::days(1L),
            time_labels = "{cyc(day, month)}"
          )
      ),
      "NA"
    ),
    sprintf("%02d", 1:9)
  )
})

test_that("break granules finer than the chronon fall within it", {
  # Daily breaks on monthly data ask for breaks the data's own chronon cannot
  # land on: casting them onto it would put every break within a month at that
  # month, giving a year's worth of breaks but only twelve positions to draw
  # them at, each labelled with the same month over and over. Placing them
  # continuously puts each break at its position *within* the month instead.
  df <- data.frame(x = mixtime::yearmonth(600:611), y = 1:12)
  p <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(time_breaks = mixtime::days(1L))

  labels <- scale_labels(p)
  expect_match(labels, "^20[0-9]{2}-[0-9]{2}-[0-9]{2}$")
  expect_equal(anyDuplicated(labels), 0L)
  # A year of monthly points, broken a day apart: as many labels as the panel
  # has days, rather than as many as it has months.
  expect_gt(length(labels), 300)

  # The breaks are a day apart on a scale still counted in months: the first
  # day of a 31 day January is a thirty-first of the way through it.
  breaks <- ggplot_build(p)$layout$panel_params[[1]]$x$get_breaks()
  breaks <- breaks[!is.na(breaks)]
  expect_equal(min(diff(breaks)), 1 / 31)

  # Which is the point of placing them this way: the data does not move for
  # them, so the months stay evenly spaced however the axis is broken.
  positions <- function(p) ggplot_build(p)$data[[1]]$x
  expect_equal(positions(p), positions(ggplot(df, aes(x, y)) + geom_line()))
  expect_equal(unique(diff(positions(p))), 1)

  # `time_minor_breaks` places its breaks the same way.
  p_minor <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(time_minor_breaks = mixtime::days(1L))
  minor <- ggplot_build(p_minor)$layout$panel_params[[1]]$x$get_breaks_minor()
  expect_equal(anyDuplicated(minor), 0L)

  # A coarser granule than the data's lands on whole months: the middle of
  # 2020 is the start of 2020 Jul (600 is 2020 Jan).
  p_coarse <- ggplot(df, aes(x, y)) +
    geom_line() +
    scale_x_mixtime(time_breaks = mixtime::years(1L))
  breaks <- ggplot_build(p_coarse)$layout$panel_params[[1]]$x$get_breaks()
  expect_equal(breaks[!is.na(breaks)], 606)
  expect_equal(scale_labels(p_coarse), "2020")
})

test_that("chronons measured from a non-zero epoch keep their own time", {
  # `mixtime::mixtime()` reads a bare `<mt_time>` as raw numbers to be measured
  # from the target chronon's epoch rather than as time to convert onto it, and
  # a year chronon's epoch is 1970 -- so year 2020 (stored as 50) was drawn at
  # -1920 and labelled 51. Chronons whose epoch is zero (day, month, second)
  # were unharmed, which is why only yearly axes showed it.
  df <- data.frame(x = mixtime::year(2020:2025), y = 1:6)
  p <- ggplot(df, aes(x, y)) + geom_line()

  # 2020 is 50 years after the epoch, drawn mid-year by `align_discrete`.
  expect_equal(ggplot_build(p)$data[[1]]$x, 50:55 + 0.5)
  expect_match(scale_labels(p), "^20[0-9]{2}$")

  # Quarters are measured from a zero epoch, and were right all along.
  df <- data.frame(x = mixtime::yearquarter(200:207), y = 1:8)
  p <- ggplot(df, aes(x, y)) + geom_line()
  expect_equal(ggplot_build(p)$data[[1]]$x, 200:207 + 0.5)
})

test_that("time_chronon units are found in the calendar of the data", {
  skip_on_cran()
  df <- data.frame(
    time = as.POSIXct("2023-04-01", tz = "Australia/Melbourne") + 0:47 * 3600,
    y = 1:48
  )
  built <- function(scale) {
    b <- ggplot_build(ggplot(df, aes(time, y)) + geom_time_line() + scale)
    list(
      data = b$data[[1]],
      chronon = b$layout$panel_scales_x[[1]]$time_chronon,
      labels = b$layout$panel_params[[1]]$x$get_labels()
    )
  }
  cal <- mixtime::cal_gregorian

  expect_equal(
    built(scale_x_mixtime(time_chronon = hour(1L, tz = NA))),
    built(scale_x_mixtime(time_chronon = cal$hour(1L, tz = NA)))
  )
  brisbane <- "Australia/Brisbane"
  expect_equal(
    built(scale_x_mixtime(time_chronon = hour(1L, tz = brisbane))),
    built(scale_x_mixtime(time_chronon = cal$hour(1L, tz = brisbane)))
  )
})

test_that("time_chronon units are found for y scales", {
  df <- data.frame(x = 1:3, y = mixtime::yearmonth(600:602))
  built <- function(scale) {
    ggplot_build(ggplot(df, aes(x, y)) + geom_point() + scale)$data[[1]]
  }
  expect_equal(
    built(scale_y_mixtime(time_chronon = day(1L))),
    built(scale_y_mixtime(time_chronon = mixtime::cal_gregorian$day(1L)))
  )
})

scale_chronon <- function(x, scale) {
  p <- ggplot(data.frame(x = x, y = seq_along(x)), aes(x, y)) + geom_point()
  layer_scales(p + scale)$x$time_chronon
}

test_that("time_chronon uses the units of non-Gregorian calendars", {
  week <- mixtime::yearweek(as.Date("2024-01-01") + 7 * 0:9)
  iso <- mixtime::cal_isoweek
  expect_equal(
    scale_chronon(week, scale_x_mixtime(time_chronon = week(1L))),
    iso$week(1L)
  )
  expect_equal(
    scale_chronon(week, scale_x_mixtime(time_chronon = day(1L))),
    iso$day(1L)
  )
})

test_that("time_chronon can be given by variables and wrappers", {
  skip_on_cran()
  x <- as.Date("2024-01-01") + 0:9
  chronon <- mixtime::cal_gregorian$month(1L)
  make_chronon <- function() chronon
  default <- scale_chronon(x, scale_x_mixtime())

  expect_equal(scale_chronon(x, scale_x_mixtime(time_chronon = chronon)), chronon)
  expect_equal(
    scale_chronon(x, scale_x_mixtime(time_chronon = make_chronon())),
    chronon
  )
  expect_equal(
    scale_chronon(x, scale_x_mixtime(time_chronon = mixtime::months(1L))),
    chronon
  )
  expect_equal(scale_chronon(x, scale_x_mixtime(time_chronon = waiver())), default)
  expect_equal(scale_chronon(x, scale_x_mixtime(time_chronon = NULL)), default)

  wrap_variable <- function(time_chronon) {
    scale_x_mixtime(time_chronon = time_chronon)
  }
  wrap_embrace <- function(arg) scale_x_mixtime(time_chronon = {{ arg }})
  wrap_dots <- function(...) scale_x_mixtime(...)
  expect_equal(scale_chronon(x, wrap_variable(chronon)), chronon)
  expect_equal(
    scale_chronon(x, do.call(scale_x_mixtime, list(time_chronon = chronon))),
    chronon
  )
  expect_equal(scale_chronon(x, wrap_embrace(month(1L))), chronon)
  expect_equal(scale_chronon(x, wrap_dots(time_chronon = month(1L))), chronon)
})

test_that("calendar units take precedence over functions for time_chronon", {
  day <- function(...) stop("not a unit")
  expect_equal(
    scale_chronon(as.Date("2024-01-01") + 0:9, scale_x_mixtime(time_chronon = day(7L))),
    mixtime::cal_gregorian$day(7L)
  )
})

test_that("scales resolve time_chronon separately in each plot", {
  skip_on_cran()
  month <- mixtime::yearmonth(600:609)
  week <- mixtime::yearweek(as.Date("2024-01-01") + 7 * 0:9)
  built <- function(x, scale) {
    p <- ggplot(data.frame(x = x, y = seq_along(x)), aes(x, y)) + geom_point()
    b <- ggplot_build(p + scale)
    list(b$data[[1]], b$layout$panel_params[[1]]$x$get_labels())
  }

  for (new_scale in list(
    function() scale_x_mixtime(),
    function() scale_x_mixtime(time_chronon = year(1L))
  )) {
    scale <- new_scale()
    for (x in list(month, week, month)) {
      expect_equal(built(x, scale), built(x, new_scale()))
    }
    expect_s3_class(scale$time_chronon, "waiver")
  }
})

test_that("unresolved time_chronon are waivers", {
  scale <- scale_x_mixtime(
    time_chronon = day(1L),
    limits = mixtime::yearmonth(c(600, 610))
  )
  expect_s3_class(scale$time_chronon, "waiver")
  expect_no_error(ggplot_build(ggplot() + scale))

  empty <- data.frame(x = mixtime::yearmonth(integer()), y = integer())
  p <- ggplot(empty, aes(x, y)) + geom_point()
  expect_no_error(ggplot_build(p + scale_x_mixtime(time_chronon = day(1L))))
})

test_that("invalid time_chronon are informative errors", {
  x <- as.Date("2024-01-01") + 0:9
  expect_error(
    scale_chronon(x, scale_x_mixtime(time_chronon = "1 day")),
    "must be a duration or a granule"
  )
  expect_error(
    scale_chronon(x, scale_x_mixtime(time_chronon = not_found)),
    "not_found"
  )
  expect_error(
    scale_chronon(x, scale_x_mixtime(time_chronon = week(1L))),
    "no \"week\" granule"
  )
  expect_error(
    scale_chronon(x, scale_x_mixtime(time_chronon = c(1L))),
    "must be a duration or a granule"
  )
  expect_error(
    scale_chronon(1:3, scale_x_mixtime(time_chronon = day(1L))),
    "value was passed to a"
  )
})

test_that("discrete time with a break for every time point has no minor breaks", {
  minor_breaks <- function(...) {
    df <- data.frame(x = mixtime::yearquarter(200:207), y = 1:8)
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
      ggplot2::geom_line() +
      scale_x_mixtime(...)
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$minor_breaks
  }
  quarters <- mixtime::yearquarter(200:207)

  expect_length(minor_breaks(breaks = quarters), 0)
  # Breaks which skip time points keep their minor breaks
  expect_gt(length(minor_breaks(breaks = quarters[c(1, 3, 5, 7)])), 0)
  # As do those which are asked for
  expect_gt(length(minor_breaks(breaks = quarters, minor_breaks = quarters)), 0)
})

test_that("gg_season() has no minor breaks between consecutive time points", {
  data <- tsibble::as_tsibble(AirPassengers)
  p <- gg_season(data, value)
  params <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  expect_length(params$x$minor_breaks, 0)

  for (p in list(
    p + ggplot2::guides(x = guide_axis_mixtime(minor.ticks = TRUE)),
    gg_season(data, value, polar = TRUE)
  )) {
    expect_no_error(ggplot2::ggplotGrob(p))
  }
})
