# `day()`/`week()`/`month()`/`quarter()` name granules in quosures, resolved per-panel
# by `calendar_resolve_granules()`. Declared to satisfy `R CMD check`.
utils::globalVariables(c("day", "week", "month", "quarter"))

#' Calendar coordinates
#'
#' Arranges time series data into a calendar-like layout of rows and columns.
#' Data is cut into loops as in [coord_loop()], with each loop becoming its
#' own row and column of a grid rather than being overlaid.
#'
#' @inheritParams coord_loop
#'
#' @param cells Size of a calendar cell (see the Granule hierarchy section);
#'   governs the cell labels and the only gridline drawn along the time axis.
#'   * `NULL`: no cells, no gridlines, no cell labels
#'   * a granule or duration, e.g. `mixtime::days(1L)`
#'
#'   Defaults to `day(1L)`. Shorthand for `decorative$cell`.
#' @param rows Size of a calendar row: `coord_loop()`'s `time_loops` under a
#'   calendar-specific name.
#'   * `NULL`: a single row spanning the whole column
#'   * a granule or duration, e.g. `mixtime::days(7L)`
#'
#'   Defaults to `week(1L)`: the calendar's own `week` if it has one, and the
#'   ISO week (Monday to Sunday) for Gregorian and civil time, typed or
#'   defaulted. Other calendars without a `week` have no rows by default, so
#'   each pane is a single row. Shorthand for `layout$row`.
#' @param blocks Size of a calendar block: each block is outlined by a heavier
#'   rule stepping through the rows where one block ends and the next begins,
#'   as months are outlined on a contribution graph. Blocks are decoration
#'   only, and never cut a row.
#'   * `NULL` (default): no blocks
#'   * a granule or duration, e.g. `mixtime::months(1L)`
#'
#'   Shorthand for `decorative$block`.
#' @param panes Size of a calendar pane: rows are grouped and set apart by a
#'   gap rather than a rule. Must be coarser than `rows`, no coarser than
#'   `cols`.
#'   * `NULL`: no panes
#'   * a granule or duration, e.g. `mixtime::months(1L)`
#'
#'   Defaults to `month(1L)`, silently dropped if it doesn't fit. Shorthand
#'   for `layout$pane`.
#' @param cols Size of a calendar column, arranged left to right with no
#'   wrapping.
#'   * `NULL`: a single column spanning the whole time range
#'   * a granule or duration, e.g. `mixtime::quarters(1L)`
#'
#'   Defaults to `quarter(1L)`, or `month(3L)` if the calendar has no
#'   `quarter`. Shorthand for `layout$col`.
#' @param decorative A named list of the granules that mark out the calendar
#'   without changing its layout (see the Granule hierarchy section):
#'   * `cell`: as `cells`
#'   * `block`: as `blocks`
#'
#'   Each name may be given at most once, and a `NULL` entry is dropped.
#'   Built from `cells` and `blocks` by default; supplying both
#'   `decorative` and either of those is an error.
#' @param layout A named list of the granules that build the calendar's grid,
#'   ordered from finest to coarsest (see the Granule hierarchy section). Each
#'   entry is named by the role it plays, and a role may be used more than
#'   once:
#'   * `row`: stacked across time (down the panel when `time = "x"`), ruled
#'     apart by `ggtime.calendar.row.line`
#'   * `pane`: stacked across time, set apart by a `pane_spacing` gap
#'   * `col`: stacked along time (left to right when `time = "x"`), set apart
#'     by a `col_spacing` gap
#'
#'   A `NULL` entry is dropped, and an empty list draws the whole time range
#'   in a single tile. Built from `rows`, `panes` and `cols` by default;
#'   supplying both `layout` and any of those is an error.
#' @param pane_spacing,col_spacing Gap between panes of rows / between
#'   columns, as a fraction of one row's height / one column's width.
#' @param cell_ratio Aspect ratio of a calendar cell, as its height divided
#'   by its width, in the manner of [ggplot2::coord_fixed()] but applied to a
#'   cell rather than to the data units of the axes.
#'   * `NULL` (default): the panel takes whatever shape it is given
#'   * a number, e.g. `1` for the square cells of a printed calendar
#'
#'   Fixing a cell fixes the panel's own aspect ratio, so this cannot be
#'   combined with a `coord` that sets its own `ratio`, and
#'   `theme(aspect.ratio = )` overrides it. Applies to a whole row's tile
#'   when there are no cells to divide it.
#' @param label_cells,label_rows,label_blocks,label_panes,label_cols How to
#'   label each instance of a granule:
#'   * a `mixtime` format string, as `time_labels` of [scale_x_mixtime()],
#'     e.g. `"{cyc(day, month)}"` (a bare `"{day}"` is not valid)
#'   * a function of the granule's times, returning a character vector
#'   * `NULL` (default except for `label_cells`/`label_panes`): no labels
#'
#'   `label_rows`, `label_panes` and `label_cols` label every level of
#'   `layout` in that role. The finest level of the layout (and each cell) is
#'   named by the time each instance starts; a coarser level or a block,
#'   which spans several rows, is named by the time in the middle of it.
#'
#' @details
#' Useful for visualizing long time spans with events over short intervals,
#' such as holidays. Cuts the time axis at every calendar boundary at once,
#' folds each piece into its row's window, and offsets it into its cell of
#' the grid. As with [coord_loop()], geometries crossing a boundary are cut,
#' justified per `align_discrete` (see [scale_x_mixtime()]).
#'
#' @section Granule arguments:
#'
#' Every granule, whether given to `cells`/`rows`/`blocks`/`panes`/`cols` or
#' as an entry of `decorative`/`layout`, accepts:
#' * `NULL`
#' * a duration, e.g. `mixtime::days(1L)`
#' * a time granule, e.g. `mixtime::cal_gregorian$month(1L)`
#' * a bare expression, e.g. `day(1L)` or `month(1L)`, naming a granule of
#'   whichever calendar the time axis resolves to (from the scale's common
#'   chronon, or the Gregorian calendar for a plain `Date`/`POSIXct` axis)
#'
#' `decorative`/`layout` are usually written as a `list()`, each entry
#' resolved as above. A list held in a variable is resolved as a whole
#' instead, so bare granule names may be used inside it too.
#'
#' @section Granule hierarchy:
#'
#' A calendar's granules come in two kinds.
#'
#' The `layout` granules build the grid. Each level must be strictly coarser
#' than the one before it, and its instances are cut wherever the boundary of
#' a coarser level falls, so a granule never straddles a boundary of anything
#' coarser: a row cut short by a coarser boundary is left blank for the rest
#' of its width, as on a printed calendar. The finest level sets the window
#' each tile spans along the time axis; the coarsest sets how far the
#' calendar extends. Levels line up across the whole grid (and across facets):
#' every second pane starts at the same row, however many rows the first pane
#' of each column needed. A level given to `layout` that does not fit
#' this hierarchy is an error, while one left at a default of `rows`, `panes`
#' or `cols` is dropped instead.
#'
#' The defaults give the layout `list(row = week(1L), pane = month(1L), col =
#' quarter(1L))`: weeks stacked into a month, months into a quarter, and
#' quarters side by side. Some other arrangements:
#' * a 3 x 4 wall calendar, months running left to right and wrapping every
#'   quarter: `list(row = cal_isoweek$week(1L), col = month(1L), pane =
#'   quarter(1L))`
#' * weeks ruled into months with no gap between them: `list(row = week(1L),
#'   row = month(1L), col = quarter(1L))`
#' * a year planner, one row per month: `list(row = month(1L))`
#'
#' The `decorative` granules mark the calendar out without changing its
#' layout: `cell` divides each row, and `block` outlines groups of cells with
#' a rule stepping between rows.
#'
#' @section Breaks and labels:
#'
#' The time axis is broken at every `cells` boundary and labelled as a
#' position within the cycle of the finest `layout` level (e.g. "Mon", "Tue",
#' ...), unless `breaks`/`labels`/`time_breaks`/`time_labels` are set
#' explicitly (see [scale_x_mixtime()]). Falls back to the scale's own breaks
#' when there are no cells or no layout, `cells` can't cut the axis, or a row
#' holds too many cells to name individually.
#'
#' @section Theming:
#'
#' Each granule has its own theme elements, `ggtime.calendar.<granule>.line`,
#' `.background` and `.text` (`<granule>` = `cell`, `row`, `block`, `pane` or
#' `col`), inheriting from `panel.grid`, `panel.background` and `text`. Every
#' `layout` level is styled by the elements of its role. The panel's own grid
#' is not drawn; the `cell` granule rules the time axis instead.
#'
#' ```r
#' + theme(
#'   ggtime.calendar.block.line = element_line(linewidth = 1, linetype = "22"),
#'   ggtime.calendar.cell.line = element_blank()
#' )
#' ```
#'
#' A granule's labels are justified within the granule they belong to, each
#' in a different default corner so several can be labelled at once without
#' colliding.
#'
#' @examples
#' library(ggplot2)
#' library(mixtime)
#'
#' # Hourly pedestrian counts in Melbourne, as mixtime time points.
#' pedestrian <- dplyr::mutate(tsibble::pedestrian, Time = datetime(Date_Time))
#'
#' # A monthly calendar arrangement of pedestrian counts, showing the high
#' # activity at Birrarung Marr during the Australian Open in late January.
#' pedestrian_2015 <- dplyr::filter(
#'   pedestrian,
#'   mixtime::year(Time) == mixtime::year(2015L),
#'   Sensor == "Birrarung Marr"
#' )
#' \donttest{
#' ggplot(pedestrian_2015, aes(x = Time, y = Count, color = Sensor)) +
#'   geom_line() +
#'   coord_calendar(rows = month(1L), cols = NULL) +
#'   scale_x_mixtime(
#'     time_breaks = mixtime::days(1L),
#'     time_labels = "{cyc(day, cal_isoweek$week, label = TRUE, abbreviate = TRUE)}"
#'   ) +
#'   theme(
#'     legend.position = "bottom",
#'     axis.text.y = element_blank(), axis.ticks.y = element_blank()
#'   )
#'
#' # A wall calendar: ISO weeks within months, three months to a row of the
#' # page and a quarter per row.
#' ggplot(pedestrian_2015, aes(x = Time, y = Count)) +
#'   geom_line() +
#'   coord_calendar(
#'     layout = list(
#'       row = cal_isoweek$week(1L),
#'       col = month(1L),
#'       pane = quarter(1L)
#'     ),
#'     label_panes = NULL,
#'     label_cols = "{cyc(month, year, label = TRUE)}"
#'   ) +
#'   theme(axis.text = element_blank(), axis.ticks = element_blank())
#' }
#'
#' @importFrom gtable gtable_col gtable_row
#' @export
coord_calendar <- function(
  cells = day(1L),
  rows = week(1L),
  blocks = NULL,
  panes = month(1L),
  cols = quarter(1L),
  decorative = list(cell = cells, block = blocks),
  layout = list(row = rows, pane = panes, col = cols),
  pane_spacing = 0.25,
  col_spacing = 0.1,
  cell_ratio = NULL,
  label_cells = "{cyc(day, month)}",
  label_rows = NULL,
  label_blocks = NULL,
  label_panes = "{cyc(month, year, label = TRUE, abbreviate = TRUE)}",
  label_cols = NULL,
  time = "x",
  xlim = NULL,
  ylim = NULL,
  expand = FALSE,
  default = FALSE,
  clip = "on",
  coord = coord_cartesian()
) {
  # Granule args may be bare expressions (like the defaults above), resolved
  # once per panel against the axis's calendar (see `eval_granule()`). None is
  # evaluated here: `decorative`/`layout` are the one pathway, and when left
  # missing they are built from the simple arguments' own quosures, carrying
  # the `missing()` sentinels that decide how a default is treated (see
  # `calendar_layout_specs()`).
  if (!missing(layout)) {
    simple <- c(rows = !missing(rows), panes = !missing(panes), cols = !missing(cols))
    check_exclusive_granules("layout", names(simple)[simple])
    layout_specs <- calendar_list_specs(
      enquo(layout),
      arg = "layout",
      allowed = calendar_layout_roles,
      repeats = TRUE
    )
  } else {
    layout_specs <- calendar_layout_specs(
      rows = enquo(rows),
      rows_missing = missing(rows),
      panes = enquo(panes),
      cols = enquo(cols),
      cols_missing = missing(cols)
    )
  }
  if (!missing(decorative)) {
    simple <- c(cells = !missing(cells), blocks = !missing(blocks))
    check_exclusive_granules("decorative", names(simple)[simple])
    decorative_specs <- calendar_list_specs(
      enquo(decorative),
      arg = "decorative",
      allowed = c("cell", "block"),
      repeats = FALSE
    )
  } else {
    decorative_specs <- list(
      cell = list(quo = enquo(cells), name = "cells"),
      block = list(quo = enquo(blocks), name = "blocks")
    )
  }

  pane_spacing <- check_spacing(pane_spacing)
  col_spacing <- check_spacing(col_spacing)
  cell_ratio <- check_ratio(cell_ratio)
  label_formats <- list(
    cell = check_labels(label_cells),
    row = check_labels(label_rows),
    block = check_labels(label_blocks),
    pane = check_labels(label_panes),
    col = check_labels(label_cols)
  )

  # Shared `coord_loop()` machinery that `CoordCalendar` plugs its own
  # row/column cutting into via `CoordLoop`'s hooks.
  loop_coord <- specialize_coord_loop(ggplot2::ggproto(
    NULL,
    CoordLoop(coord),
    time = time,
    is_flipped = isTRUE(time == "y"),
    limits = list(x = xlim, y = ylim),
    expand = expand,
    default = default,
    clip = clip
  ))

  # Only a cartesian base coord supports the npc-space row/column grid.
  if (!inherits(loop_coord, "CoordCartesian")) {
    cls <- setdiff(class(loop_coord), "CoordLoop")[1L]
    cli::cli_abort("{.fn coord_calendar} does not support {.cls {cls}}.")
  }

  # A `coord` with its own `ratio` (`coord_fixed()`) fixes the panel's shape
  # from the data units of one row's window, `cell_ratio` from a cell; the
  # panel has only the one shape to give (see `CoordCalendar$aspect()`).
  if (!is.null(cell_ratio) && !is.null(loop_coord$ratio)) {
    cli::cli_abort(c(
      "{.arg cell_ratio} and {.arg coord}'s own {.arg ratio} cannot both be
       set.",
      i = "Each fixes the panel's aspect ratio."
    ))
  }

  ggplot2::ggproto(
    NULL,
    CoordCalendar(loop_coord),
    layout_specs = layout_specs,
    decorative_specs = decorative_specs,
    pane_spacing = pane_spacing,
    col_spacing = col_spacing,
    cell_ratio = cell_ratio,
    label_formats = label_formats,
    # Captured now: needed by `calendar_fit_levels()` deep inside
    # `ggplot_build()`, once this call's own frame is gone.
    call = current_call()
  )
}

#' The roles a `layout` level can play, and how each is laid out
#'
#' `dir` is the direction a level's instances stack in: `"across"` the time
#' axis (as rows do) or `"along"` it (as columns do). `spacing` names the
#' coord field holding the gap between them, or `NULL` for none.
#' @noRd
calendar_layout_roles <- c("row", "pane", "col")

#' How each layout role stacks its instances
#' @param role One of `calendar_layout_roles`.
#' @noRd
calendar_role_dir <- function(role) {
  ifelse(role == "col", "along", "across")
}

#' Error if a list granule argument is given with its shorthands
#' @param arg `"layout"` or `"decorative"`.
#' @param given The shorthand arguments supplied alongside it.
#' @noRd
check_exclusive_granules <- function(arg, given, call = caller_env()) {
  if (length(given) == 0L) {
    return(invisible())
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} can't be supplied together with {.arg {given}}.",
      i = "{.arg {given}} {?is a shorthand/are shorthands} for an entry of
           {.arg {arg}}; use one form or the other."
    ),
    call = call
  )
}

#' The layout specs the shorthand arguments stand for
#'
#' `layout = list(row = rows, pane = panes, col = cols)`, carrying each
#' argument's defaulting policy (see `calendar_resolve_level()`):
#' * `rows`/`cols`: a defaulted value falls back (to no rows, or a duration)
#'   rather than erroring when the calendar lacks the granule it names, and is
#'   dropped rather than erroring when it does not fit the hierarchy.
#' * `panes`: is "the default" when it resolves to the same granule as its
#'   default does (so a wrapper forwarding the default value behaves the
#'   same), and is then dropped rather than erroring when it does not fit,
#'   including when there is no finer level for it to group.
#' @param rows,panes,cols Quosures of the shorthand arguments.
#' @param rows_missing,cols_missing Were `rows`/`cols` left at their default?
#' @noRd
calendar_layout_specs <- function(
  rows,
  rows_missing,
  panes,
  cols,
  cols_missing
) {
  list(
    list(
      role = "row",
      quo = rows,
      name = "rows",
      is_default = rows_missing,
      unit = "week",
      fallback = quo(NULL),
      extent = FALSE
    ),
    list(
      role = "pane",
      quo = panes,
      name = "panes",
      default = quo(month(1L)),
      needs_finer = TRUE,
      extent = FALSE
    ),
    list(
      role = "col",
      quo = cols,
      name = "cols",
      is_default = cols_missing,
      unit = "quarter",
      fallback = quo(month(3L))
    )
  )
}

#' Split a list granule argument into one spec per entry
#'
#' A literal `list(...)`/`c(...)` call is split into one quosure per entry
#' (each keeping the caller's environment), so a bare granule name in an entry
#' resolves against the axis's calendar like any other granule argument, and
#' the names can be checked now. Anything else (say, a variable holding a
#' list) can only be read once evaluated, so it is kept whole and resolved
#' per panel (see `calendar_resolve_list()`).
#' @param quo A quosure of the argument.
#' @param arg `"layout"` or `"decorative"`.
#' @param allowed The names an entry may have.
#' @param repeats May a name be used more than once?
#' @returns For a literal list, a list of specs (for `layout`, an unnamed list
#'   of `role`/`quo`/`name`; for `decorative`, a list named by entry). For
#'   anything else, a single spec with `quo`, `arg`, `allowed` and `repeats`
#'   and class `calendar_dynamic_specs`.
#' @noRd
calendar_list_specs <- function(
  quo,
  arg,
  allowed,
  repeats,
  call = caller_env()
) {
  expr <- quo_get_expr(quo)
  env <- quo_get_env(quo)
  if (is.null(expr)) {
    return(if (arg == "layout") list() else list())
  }
  is_list_call <- is_call(expr, c("list", "c")) ||
    is_call(expr, "list", ns = "base") ||
    is_call(expr, "c", ns = "base")
  if (!is_list_call) {
    return(structure(
      list(quo = quo, arg = arg, allowed = allowed, repeats = repeats),
      class = "calendar_dynamic_specs"
    ))
  }

  entries <- as.list(expr)[-1L]
  entry_names <- names(entries) %||% rep("", length(entries))
  check_granule_names(entry_names, arg, allowed, repeats, call = call)
  # A literal `NULL` entry is no level at all.
  keep <- !vapply(entries, is.null, logical(1))
  entries <- entries[keep]
  entry_names <- entry_names[keep]

  specs <- Map(
    function(entry, name, i) {
      list(
        role = name,
        quo = new_quosure(entry, env),
        name = calendar_entry_name(arg, name, i, entry_names)
      )
    },
    entries,
    entry_names,
    seq_along(entries)
  )
  names(specs) <- NULL
  if (arg == "decorative") {
    names(specs) <- entry_names
  }
  specs
}

#' Name one entry of a list granule argument, for an error message
#'
#' `layout$pane` where the name is unique, and by position otherwise.
#' @noRd
calendar_entry_name <- function(arg, name, i, names) {
  if (sum(names == name) == 1L) {
    paste0(arg, "$", name)
  } else {
    paste0(arg, "[[", i, "]]")
  }
}

#' Check the names of a list granule argument
#' @param names The entries' names, `""` where unnamed.
#' @inheritParams calendar_list_specs
#' @noRd
check_granule_names <- function(
  names,
  arg,
  allowed,
  repeats,
  call = caller_env()
) {
  if (length(names) == 0L) {
    return(invisible())
  }
  if (any(is.na(names) | names == "")) {
    cli::cli_abort(
      c(
        "Every entry of {.arg {arg}} must be named.",
        i = "Name each entry by its role: {.or {.val {allowed}}}."
      ),
      call = call
    )
  }
  unknown <- setdiff(names, allowed)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} can't have {cli::qty(length(unknown))} entr{?y/ies}
         named {.val {unknown}}.",
        i = "Entries must be named {.or {.val {allowed}}}."
      ),
      call = call
    )
  }
  if (!repeats && anyDuplicated(names)) {
    dup <- unique(names[duplicated(names)])
    cli::cli_abort(
      "{.arg {arg}} can't have more than one {.val {dup}} entry.",
      call = call
    )
  }
  invisible()
}


#' Check a granule's label format
#' @param x The user's label argument.
#' @returns `x` unchanged, or `NULL` for no labels.
#' @noRd
check_labels <- function(x, arg = caller_arg(x), call = caller_env()) {
  if (is.null(x) || is_waiver(x)) {
    return(NULL)
  }
  if (is.function(x) || (is.character(x) && length(x) == 1L && !is.na(x))) {
    return(x)
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} must be a single format string or a function.",
      i = "A format string names a granule within a cycle, such as
           {.str {'{cyc(day, month)}'}}."
    ),
    call = call
  )
}

#' Check a spacing fraction
#' @param x The user's spacing argument.
#' @returns `x` as a plain number.
#' @noRd
check_spacing <- function(x, arg = caller_arg(x), call = caller_env()) {
  # `rel()` also reads naturally for a fraction of a tile.
  x <- unclass(x)
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || !is.finite(x)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a single non-negative number.",
        i = "It gives a gap as a fraction of one row's height or column's
             width, such as {.code 0.25}."
      ),
      call = call
    )
  }
  x
}

#' Check a cell aspect ratio
#' @param x The user's `cell_ratio` argument.
#' @returns `x` as a plain number, or `NULL` for a free panel.
#' @noRd
check_ratio <- function(x, arg = caller_arg(x), call = caller_env()) {
  # Named before `x` is touched, since `caller_arg()` reads its promise.
  force(arg)
  if (is.null(x)) {
    return(NULL)
  }
  x <- unclass(x)
  if (
    !is.numeric(x) || length(x) != 1L || is.na(x) || x <= 0 || !is.finite(x)
  ) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a single positive number, or {.code NULL}.",
        i = "It gives a cell's height as a multiple of its width, such as
             {.code 1} for square cells."
      ),
      call = call
    )
  }
  x
}

#' The most cells a row may hold and still be broken at every one of them
#'
#' The days of a month: the coarsest cycle a calendar plausibly divides into
#' cells. See `CoordCalendar$break_granule()`.
#' @noRd
calendar_max_cell_breaks <- 31L

#' @noRd
CoordCalendar <- function(coord) {
  force(coord)
  ggplot2::ggproto(
    "CoordCalendar",
    coord,

    # Granule specs from `coord_calendar()`, holding unresolved quosures (see
    # `eval_granule()`): `layout_specs` one per level, finest first;
    # `decorative_specs` named `cell`/`block`. Either may instead be a single
    # `calendar_dynamic_specs`, resolved as a whole (see
    # `calendar_list_specs()`).
    layout_specs = list(),
    decorative_specs = list(),

    # Gaps set by `coord_calendar()`.
    pane_spacing = 0,
    col_spacing = 0,

    # Cell aspect ratio set by `coord_calendar()`; `NULL` for a free panel.
    cell_ratio = NULL,

    # Label format per granule; `NULL` means no label.
    label_formats = list(),

    # Grid shape, derived across panels. Storage is a fresh environment made
    # by `setup_params()` per build; panel params keep a reference to it.
    #
    # `counts`: the slot sizes of the layout, the most children any item of
    # a level holds in each ordinal position, across every panel (see
    # `calendar_piece_counts()`). `geometry` (with `n_row`/`n_col`) is
    # derived from it by `calendar_grid_geometry()`, and `version` changes
    # whenever it is, invalidating anything cached from it.
    .grid = NULL,

    # Fresh `.grid` per build, since a coord can be reused across builds.
    # Panel params keep a reference to it, so draw-time code always reads
    # this build's own grid.
    setup_params = function(self, data) {
      self$.grid <- calendar_new_grid(list(
        pane = self$pane_spacing,
        col = self$col_spacing
      ))
      ggproto_parent(coord, self)$setup_params(data)
    },

    # Hook: cuts every layout level and block at once instead of one
    # dimension. Returns a list of cuts (see `calendar_compute_cuts()`),
    # carrying the resolved granules for `loop_granule()`, `window()` and
    # `panel_cuts()` below.
    compute_cuts = function(self, uncut_params, trans, scale_x, scale_y) {
      scale <- if (identical(self$time, "x")) scale_x else scale_y
      calendar_compute_cuts(
        # Uses the scale's own (possibly `xlim`/`ylim`-limited) limits for
        # the full time range.
        time_range = trans$inverse(uncut_params[[self$time_scale]]$limits),
        granules = calendar_resolve_granules(
          self$granule_specs(),
          time_scale_calendar(scale),
          call = self$call
        ),
        call = self$call
      )
    },

    # Granule specs for `calendar_resolve_granules()`.
    granule_specs = function(self) {
      list(layout = self$layout_specs, decorative = self$decorative_specs)
    },

    # Hook: labels the time axis as a position within the cycle of the
    # finest layout level, read from `cuts` for this panel's own granules.
    loop_granule = function(self, cuts) cuts$row_granule,

    # Hook: breaks the axis at every `cell` boundary, matching the `cell`
    # gridlines (`calendar_cell_grid()`). Returns `NULL` (scale's own
    # breaks) when `cells` can't cut the axis or a row holds more cells
    # than `calendar_max_cell_breaks`.
    break_granule = function(self, cuts, scale) {
      cell <- cuts$granules$cell
      if (is.null(cell)) {
        return(NULL)
      }
      # `calendar_axis_cuts()` already warns about an uncuttable `cells`.
      breaks <- tryCatch(
        loop_cuts_by_duration(cuts$row_window, cell),
        error = function(cnd) NULL
      )
      if (is.null(breaks)) {
        return(NULL)
      }
      # `loop_cuts_by_duration()` closes with a cut at or past the window's
      # end. The cells of the row are the ones opening within it.
      at <- as.numeric(breaks)
      end <- as.numeric(cuts$row_window[2])
      n_cells <- sum(at < end - time_tol(c(at, end), diff(at)))
      if (n_cells > calendar_max_cell_breaks) {
        return(NULL)
      }
      cell
    },

    # Cell breaks stay on the cell gridlines, at the start of each cell.
    align_breaks = FALSE,

    # Hook: zooms `self$limits[[self$time_scale]]` into one row's own
    # window, so expansion, breaks and user limits are all applied to the
    # window that is actually drawn.
    window = function(self, cuts, trans, limits) cuts$row_window,

    # Hook: attaches the cut-specific fields to the panel params. The work
    # is done by `calendar_panel_cuts()`; this supplies the coord's own
    # input and this build's grid environment for it to grow.
    panel_cuts = function(self, cut_params, cuts, trans) {
      calendar_panel_cuts(
        cut_params,
        cuts,
        trans,
        time_scale = self$time_scale,
        label_formats = self$label_formats,
        grid = self$.grid
      )
    },

    # The row and column track each of a panel's pieces is drawn in.
    # Resolved here rather than at setup, since a piece's place depends on
    # how large the slots ahead of it ended up, known only once every panel
    # is set up. Cached on `panel_params$piece_track_cache`, stamped with
    # the grid's `version`.
    piece_tracks = function(self, panel_params) {
      cache <- panel_params$piece_track_cache
      grid <- panel_params$grid
      if (is.null(cache$tracks) || !identical(cache$version, grid$version)) {
        cache$tracks <- calendar_piece_tracks(
          panel_params$pieces,
          grid$geometry
        )
        cache$version <- grid$version
      }
      cache$tracks
    },

    # Hook: cuts and folds the time axis at every layout boundary at once
    # (see `calendar_pieces()`). The piece a value lands in gives its column
    # and row of the grid; `CoordLoop$transform()` then rescales it into
    # `[0, 1]`, and `arrange_loops()` places it into its tile.
    cut_data = function(self, data, panel_params, connected) {
      cut <- if (connected) cut_connected else cut_pointwise
      pieces <- panel_params$pieces
      data <- cut(data, self$time, pieces$cuts, pieces$origins)
      piece <- data$.loop
      tracks <- self$piece_tracks(panel_params)
      data$.col <- tracks$col[piece]
      data$.loop <- tracks$row[piece]
      data
    },

    # The tile geometry of the calendar grid; see `calendar_grid_geometry()`.
    # Data placement, decoration and the repeated axes all read it.
    grid_layout = function(self, panel_params) {
      panel_params$grid$geometry$layout
    },

    # A cell is a fraction of the panel in each direction, so the ratio
    # asked of a cell scales into one for the panel as a whole, which is
    # what ggplot2 fixes (`theme(aspect.ratio = )` still overrides it).
    #
    # A base coord with its own `ratio` (`coord_fixed()`) asks for the same
    # thing in data units, and for a tile rather than a cell: the parent's
    # aspect is what one row's window should be shaped like, since the panel
    # params it reads are that window's own ranges. Both cases are the same
    # scaling, over a different fraction of the panel.
    aspect = function(self, ranges) {
      ratio <- self$cell_ratio %||% ggproto_parent(coord, self)$aspect(ranges)
      if (is.null(ratio)) {
        return(NULL)
      }
      layout <- self$grid_layout(ranges)
      # One column, as a fraction of the time axis, and one row, as a
      # fraction of the axis across it.
      along <- layout$col$width[1L]
      across <- layout$row$height[1L]
      if (!is.null(self$cell_ratio)) {
        along <- along * calendar_cell_frac(ranges$cell_breaks)
      }
      # The panel is `ratio` times as tall (in units of the cell's height)
      # as it is wide (in units of the cell's width).
      if (self$is_flipped) {
        ratio * across / along
      } else {
        ratio * along / across
      }
    },

    # `x`/`y` are `[0, 1]` positions within the row's window by this point.
    # Placing a piece is an affine squeeze into its tile: the column index
    # scales and offsets the time aes, the row index the perpendicular aes.
    # `calendar_transposition()` maps the layout onto the physical axes.
    arrange_loops = function(self, data, panel_params) {
      col <- data$.col
      row <- data$.loop
      data$.col <- NULL
      data$.loop <- NULL
      n_row <- panel_params$grid$n_row
      n_col <- panel_params$grid$n_col
      if (n_row == 1L && n_col == 1L) {
        return(data)
      }
      layout <- self$grid_layout(panel_params)
      transpose <- calendar_transposition(self$is_flipped)

      if (n_col > 1L && !is.null(col)) {
        track <- transpose$track(layout$col)
        for (time_aes in intersect(loop_position_aes(self$time), names(data))) {
          data[[time_aes]] <- data[[time_aes]] *
            track$extent[col] +
            track$pos[col]
        }
      }
      if (n_row > 1L && !is.null(row)) {
        track <- transpose$track(layout$row)
        for (value_aes in intersect(transpose$across_aes, names(data))) {
          data[[value_aes]] <- data[[value_aes]] *
            track$extent[row] +
            track$pos[row]
        }
      }
      data
    },

    # Tiles `CoordLoop`'s single-row decoration across the grid. Granule
    # labels are placed individually instead, since each instance shows a
    # different time; drawn in the foreground so they stay readable.
    render_fg = function(self, panel_params, theme) {
      fg <- ggproto_parent(coord, self)$render_fg(panel_params, theme)
      ctx <- calendar_render_context(self, panel_params, theme)
      grid <- tile_grob_in_grid(fg, ctx)
      labels <- calendar_label_grobs(
        panel_params$granule_instances,
        self$label_formats,
        ctx
      )
      if (length(labels) == 0L) {
        return(grid)
      }
      inject(grobTree(grid, !!!labels))
    },

    # Layered outwards: panel background, granule fills, `cell` rules,
    # row/column rules, block outlines. Puts a granule fill over the
    # background but under the cell rules it divides.
    render_bg = function(self, panel_params, theme) {
      bg <- ggproto_parent(coord, self)$render_bg(
        panel_params,
        calendar_panel_grid_theme(theme)
      )
      ctx <- calendar_render_context(self, panel_params, theme)
      cells <- calendar_cell_grid(panel_params$cell_breaks, ctx)
      layers <- c(
        list(tile_grob_in_grid(bg, ctx)),
        calendar_granule_backgrounds(panel_params, ctx),
        if (!is.null(cells)) list(tile_grob_in_grid(cells, ctx))
      )
      grid <- if (length(layers) == 1L) {
        layers[[1L]]
      } else {
        inject(grobTree(!!!layers))
      }
      calendar_add_rules(grid, panel_params, ctx)
    },

    # Axes repeat along whichever dimension runs across them: the value
    # axis per row and the time axis per column, or the reverse when
    # flipped. See `calendar_transposition()`.
    render_axis_v = function(self, panel_params, theme) {
      axis_grobs <- ggproto_parent(coord, self)$render_axis_v(
        panel_params,
        theme
      )
      ctx <- calendar_render_context(self, panel_params, theme)
      calendar_axis_gtable(axis_grobs, ctx, ctx$transpose$axis_v, TRUE)
    },

    render_axis_h = function(self, panel_params, theme) {
      axis_grobs <- ggproto_parent(coord, self)$render_axis_h(
        panel_params,
        theme
      )
      ctx <- calendar_render_context(self, panel_params, theme)
      calendar_axis_gtable(axis_grobs, ctx, ctx$transpose$axis_h, FALSE)
    }
  )
}

# panel setup -----------------------------------------------------------

#' The calendar a time scale's granule expressions resolve against
#'
#' From the mixtime scale's `time_chronon`, mapped to a calendar by
#' `mixtime::time_calendar()`; the Gregorian calendar for a plain
#' `Date`/`POSIXct` axis.
#' @param scale The panel's time scale.
#' @returns An `mt_calendar`.
#' @noRd
time_scale_calendar <- function(scale) {
  chronon <- if (inherits(scale, "ScaleContinuousMixtime")) {
    scale$time_chronon
  } else {
    NULL
  }
  if (!is.null(chronon) && !is_waiver(chronon)) {
    mixtime::time_calendar(chronon)
  } else {
    mixtime::cal_gregorian
  }
}

#' The granules a calendar's bare names resolve to
#'
#' Gregorian and civil time define no `week`, but are conventionally laid out
#' in ISO weeks, so `week` names that granule for them. Other calendars opt in
#' by defining their own `week`.
#' @param calendar An `mt_calendar`.
#' @returns `calendar`, or a list of its time units with `week` added.
#' @noRd
calendar_add_week <- function(calendar) {
  iso <- identical(calendar, mixtime::cal_gregorian) ||
    identical(calendar, mixtime::cal_time_civil)
  if (!iso) {
    return(calendar)
  }
  units <- lapply(rlang::set_names(names(calendar)), function(x) calendar[[x]])
  units$week <- mixtime::cal_isoweek$week
  units
}

#' Resolve a calendar's granule arguments against one calendar
#' @param specs From `CoordCalendar$granule_specs()`: `layout`, one spec per
#'   level (see `calendar_layout_specs()`/`calendar_list_specs()`), and
#'   `decorative`, named specs for `cell`/`block`.
#' @param calendar The `mt_calendar` to resolve against, from
#'   `time_scale_calendar()`.
#' @param call The call to report an unresolvable granule against.
#' @returns A list of:
#'   * `cell`, `block`: the resolved decorative granules, `NULL` for none.
#'   * `layout`: one entry per level, finest first, each a list of `role`,
#'     `granule` (`NULL` if it resolved to nothing), `name` (to report it by),
#'     `is_default` (may it be dropped rather than error when it does not
#'     fit?) and `needs_finer` (is it dropped, when defaulted, if no finer
#'     level is left for it to group?).
#' @noRd
calendar_resolve_granules <- function(specs, calendar, call = caller_env()) {
  calendar <- calendar_add_week(calendar)
  decorative <- calendar_resolve_list(specs$decorative, calendar, call = call)
  layout <- calendar_resolve_list(specs$layout, calendar, call = call)
  # A calendar without weeks has no default rows, so its panes form them: they
  # are no longer dropped for want of a finer level to group.
  no_week_rows <- any(vapply(
    specs$layout,
    function(spec) {
      is.list(spec) && identical(spec$unit, "week") && isTRUE(spec$is_default)
    },
    logical(1)
  )) && !("week" %in% names(calendar))
  if (no_week_rows) {
    layout <- lapply(layout, function(level) {
      level$needs_finer <- FALSE
      level
    })
  }
  list(
    cell = decorative$cell$granule,
    block = decorative$block$granule,
    layout = unname(layout)
  )
}

#' Resolve every spec of one list granule argument
#' @param specs A list of specs, or a `calendar_dynamic_specs` to evaluate
#'   whole.
#' @inheritParams calendar_resolve_granules
#' @returns A list of resolved levels (see `calendar_resolve_level()`), named
#'   as `specs` is.
#' @noRd
calendar_resolve_list <- function(specs, calendar, call = caller_env()) {
  if (inherits(specs, "calendar_dynamic_specs")) {
    return(calendar_resolve_dynamic(specs, calendar, call = call))
  }
  lapply(specs, calendar_resolve_level, calendar = calendar, call = call)
}

#' Resolve one granule spec against a calendar
#' @param spec A spec with `quo`, `name` and optionally a defaulting policy:
#'   `is_default`/`unit`/`fallback` (see `eval_granule_default()`) or
#'   `default` (is the resolved granule the same as this default's?).
#' @inheritParams calendar_resolve_granules
#' @noRd
calendar_resolve_level <- function(spec, calendar, call = caller_env()) {
  granule <- if (is.null(spec$unit)) {
    eval_granule(spec$quo, calendar, arg = spec$name, call = call)
  } else {
    eval_granule_default(
      spec$quo,
      spec$is_default,
      spec$unit,
      spec$fallback,
      calendar,
      arg = spec$name,
      call = call
    )
  }
  is_default <- isTRUE(spec$is_default)
  if (!is.null(spec$default)) {
    is_default <- identical(
      granule,
      eval_granule(spec$default, calendar, arg = spec$name, call = call)
    )
  }
  list(
    role = spec$role,
    granule = granule,
    name = spec$name,
    is_default = is_default,
    needs_finer = isTRUE(spec$needs_finer),
    extent = spec$extent %||% TRUE
  )
}

#' Resolve a list granule argument that was not written as a literal list
#'
#' Evaluated whole against the calendar mask, then reduced entry by entry.
#' @param specs A `calendar_dynamic_specs`, from `calendar_list_specs()`.
#' @inheritParams calendar_resolve_granules
#' @noRd
calendar_resolve_dynamic <- function(specs, calendar, call = caller_env()) {
  arg <- specs$arg
  value <- eval_tidy(specs$quo, data = calendar)
  if (is.null(value)) {
    return(list())
  }
  if (!is.list(value) || is.object(value)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a list of granules, not
         {.obj_type_friendly {value}}.",
        i = "Name each entry by its role, such as
             {.code list(row = week(1L))}."
      ),
      call = call
    )
  }
  entry_names <- names(value) %||% rep("", length(value))
  check_granule_names(
    entry_names,
    arg,
    specs$allowed,
    specs$repeats,
    call = call
  )
  keep <- !vapply(value, is.null, logical(1))
  value <- value[keep]
  entry_names <- entry_names[keep]
  out <- Map(
    function(x, role, i) {
      name <- calendar_entry_name(arg, role, i, entry_names)
      list(
        role = role,
        granule = duration_as_granule(x, arg = name, call = call),
        name = name,
        is_default = FALSE,
        needs_finer = FALSE,
        extent = TRUE
      )
    },
    value,
    entry_names,
    seq_along(value)
  )
  names(out) <- if (arg == "decorative") entry_names else NULL
  out
}

#' Cut the time axis at every calendar boundary
#'
#' The cuts a panel is laid out from. Called from
#' `CoordCalendar$compute_cuts()`, in native time. Levels that do not fit
#' the hierarchy are dropped or reported first (`calendar_fit_levels()`).
#' @param time_range The panel's full time range, in the scale's own time
#'   type.
#' @param granules The resolved granules, from `calendar_resolve_granules()`.
#' @param call The call to report a level that does not fit against.
#' @returns A list of:
#'   * `granules`: as passed in.
#'   * `roles`: the role of each layout level, finest first.
#'   * `level_cuts`: where each instance of each level starts, one entry per
#'     level, `NULL` for a level the panel does not have (resolved to
#'     nothing, dropped, or failed to cut). The coarsest level is cut over
#'     `time_range` (when it sets the extent, `has_top`); the rest over
#'     `span`.
#'   * `row_granule`: the finest level's granule, which the time axis is
#'     folded by (see `CoordCalendar$loop_granule()`), or `NULL`.
#'   * `top_cuts`: the coarsest level's cuts, or `time_range` itself when
#'     there is none or it does not set the calendar's extent (`has_top`).
#'   * `row_grid`: the row-aligned grid the finest level is measured on.
#'   * `row_window`: the window one row covers, which the time axis is drawn
#'     against (see `CoordCalendar$window()`).
#'   * `span`: everything any granule of the calendar reaches.
#'   * `block_cuts`: where each block starts, over `span`, or `NULL`.
#' @noRd
calendar_compute_cuts <- function(time_range, granules, call = caller_env()) {
  roles <- vapply(granules$layout, `[[`, character(1), "role")
  live <- calendar_fit_levels(granules$layout, time_range, call = call)
  live_at <- which(!vapply(live, is.null, logical(1)))

  top <- if (length(live_at)) live_at[length(live_at)] else NULL
  first <- if (length(live_at)) live_at[1L] else NULL
  # The coarsest level widens the calendar out to its own boundaries, unless
  # it came from the `rows`/`panes` shorthands: only `cols` ever did that.
  has_top <- !is.null(top) && isTRUE(granules$layout[[top]]$extent)
  top_cuts <- if (!has_top) {
    time_range
  } else {
    calendar_axis_cuts(
      time_range,
      live[[top]],
      fallback = time_range,
      name = granules$layout[[top]]$name
    )
  }
  # One row grid, aligned to the finest level's boundaries across the whole
  # axis, so a position within a row means the same thing in every column.
  # Rows are cut short from it in `calendar_pieces()` wherever a coarser
  # boundary falls inside one.
  row_granule <- if (is.null(first)) NULL else live[[first]]
  row_grid <- calendar_row_cuts(top_cuts, row_granule)
  row_window <- c(row_grid[1], row_grid[1] + max(diff(row_grid)))
  # The levels between are cut over the whole calendar, like the finest and
  # coarsest, since a row cannot straddle any of them.
  span <- calendar_span(top_cuts, row_grid)

  level_cuts <- vector("list", length(roles))
  for (k in live_at) {
    level_cuts[k] <- list(
      if (identical(k, top) && has_top) {
        top_cuts
      } else if (identical(k, first)) {
        row_grid
      } else {
        calendar_axis_cuts(span, live[[k]], name = granules$layout[[k]]$name)
      }
    )
  }

  list(
    granules = granules,
    roles = roles,
    level_cuts = level_cuts,
    row_granule = row_granule,
    top_cuts = top_cuts,
    has_top = has_top,
    row_grid = row_grid,
    row_window = row_window,
    span = span,
    block_cuts = calendar_axis_cuts(span, granules$block, name = "blocks")
  )
}

#' Which layout levels fit the granule hierarchy?
#'
#' Every level must be strictly coarser than the one before it: its shortest
#' instance longer than the previous level's shortest, and the previous
#' level's longest no longer than its own longest. Checked on cuts over the
#' panel's own range, since only they know how long each granule is there.
#'
#' A level that coincides exactly with the level before it is allowed too
#' (each instance then holds one of the other), except where the level
#' before is the finest, which would leave nothing for it to group: so a
#' pane may span a whole column, but not a single row.
#'
#' A level that does not fit is dropped if it was left at a default (see
#' `calendar_layout_specs()`), trying the coarser level's default first,
#' then the finer one's; otherwise it is an error naming both levels.
#' @param levels The resolved layout levels, from
#'   `calendar_resolve_granules()`.
#' @param time_range The panel's full time range.
#' @param call The call to report a level that does not fit against.
#' @returns The granule of every level that is kept, `NULL` for the rest.
#' @noRd
calendar_fit_levels <- function(levels, time_range, call = caller_env()) {
  granules <- lapply(levels, `[[`, "granule")
  lengths <- vector("list", length(levels))
  identical_cuts <- function(a, b) {
    length(a$cuts) == length(b$cuts) &&
      all(abs(a$cuts - b$cuts) <= time_tol(a$cuts, c(diff(a$cuts), diff(b$cuts))))
  }
  for (k in seq_along(levels)) {
    if (is.null(granules[[k]])) {
      next
    }
    cuts <- calendar_axis_cuts(time_range, granules[[k]], name = levels[[k]]$name)
    if (is.null(cuts)) {
      # Failed to cut; `calendar_axis_cuts()` has warned.
      granules[k] <- list(NULL)
      next
    }
    cuts <- as.numeric(cuts)
    lengths[[k]] <- list(cuts = cuts, len = diff(cuts))
  }

  kept <- integer()
  drop <- function(k) granules[k] <<- list(NULL)
  for (k in seq_along(levels)) {
    if (is.null(granules[[k]])) {
      next
    }
    this <- levels[[k]]
    repeat {
      if (length(kept) == 0L) {
        if (this$is_default && this$needs_finer) {
          drop(k)
        } else {
          kept <- k
        }
        break
      }
      prev_k <- kept[length(kept)]
      prev <- levels[[prev_k]]
      a <- lengths[[prev_k]]
      b <- lengths[[k]]
      tol <- time_tol(c(a$cuts, b$cuts), c(a$len, b$len))
      too_fine <- max(a$len) > max(b$len) + tol
      not_coarser <- min(b$len) <= min(a$len) + tol
      if (not_coarser && !too_fine && length(kept) > 1L) {
        not_coarser <- !identical_cuts(a, b)
      }
      if (!too_fine && !not_coarser) {
        kept <- c(kept, k)
        break
      }
      if (this$is_default) {
        drop(k)
        break
      }
      if (prev$is_default) {
        drop(prev_k)
        kept <- kept[-length(kept)]
        next
      }
      if (too_fine) {
        cli::cli_abort(
          c(
            "{.arg {prev$name}} must not be coarser than {.arg {this$name}}.",
            i = "Each level of the layout groups whole instances of the level
                 before it, so it cannot be shorter than one."
          ),
          call = call
        )
      }
      cli::cli_abort(
        c(
          "{.arg {this$name}} must be coarser than {.arg {prev$name}}.",
          i = "Each level of the layout groups whole instances of the level
               before it, so it cannot be shorter than one."
        ),
        call = call
      )
    }
  }
  granules
}

#' Attach a panel's cuts to its params
#'
#' Builds the bulk of what a calendar panel needs: the numeric cuts, the
#' pieces the grid is built from, the cell gridlines, the shared grid state,
#' and every labelled granule's instance table. Called from
#' `CoordCalendar$panel_cuts()`.
#' @param cut_params The panel params being built.
#' @param cuts This panel's cuts, from `calendar_compute_cuts()`.
#' @param trans The time scale's transformation, from `get_transformation()`.
#' @param time_scale `coord$time_scale`, naming the scale within `cut_params`
#'   that measures time.
#' @param label_formats `coord$label_formats`, saying which granules need an
#'   instance table built eagerly.
#' @param grid The build's grid environment (`coord$.grid`), grown here to fit
#'   this panel.
#' @returns `cut_params`, with the calendar's own fields attached.
#' @noRd
calendar_panel_cuts <- function(
  cut_params,
  cuts,
  trans,
  time_scale,
  label_formats,
  grid
) {
  # Cutting happens in transformed data space, which is what `transform()`
  # receives.
  as_num <- function(x) {
    if (is.null(x)) NULL else as.numeric(trans$transform(x))
  }
  cut_params$roles <- cuts$roles
  cut_params$level_cuts <- lapply(cuts$level_cuts, as_num)
  cut_params$top_cuts <- as_num(cuts$top_cuts)
  cut_params$row_cuts <- as_num(cuts$row_grid)
  cut_params$block_cuts <- as_num(cuts$block_cuts)

  # Every row of every column, cut wherever a boundary of any layout level
  # falls. What `cut_data()` folds data by.
  cut_params$pieces <- calendar_pieces(
    level_cuts = cut_params$level_cuts,
    row_cuts = cut_params$row_cuts,
    top_cuts = cut_params$top_cuts,
    close = calendar_close(
      cut_params$top_cuts,
      cut_params$level_cuts,
      has_top = cuts$has_top
    )
  )
  cut_params$cell_breaks <- calendar_cell_breaks(
    cuts$row_window,
    cuts$granules$cell,
    trans
  )

  # Grow the shared grid to fit this panel, so facets share a layout.
  calendar_add_counts(
    grid,
    cuts$roles,
    calendar_piece_counts(cut_params$pieces)
  )

  # What every granule's instance table is built from.
  cut_params$granule_source <- calendar_granule_source(
    cut_params,
    time_scale,
    # Cells are cut from where the row grid starts, not the first column:
    # keeps a cell's origin aligned with the row it subdivides, even under
    # daylight saving drift.
    cell_span = c(cuts$row_grid[1], cuts$span[2]),
    cell = cuts$granules$cell,
    trans = trans
  )
  # Unlabelled granules build their instance table lazily in
  # `calendar_instances()`; `cell` is the most expensive to build.
  labelled <- calendar_granules[
    !vapply(label_formats[calendar_granules], is.null, logical(1))
  ]
  cut_params$granule_instances <- calendar_granule_tables(
    cut_params,
    labelled
  )
  cut_params$granule_cache <- new_environment()

  # Reference (not copy), so draw-time code sees this build's own grid.
  cut_params$grid <- grid

  # Per-panel cache for `piece_tracks()`, since a piece's tile also depends
  # on this panel's own `pieces`.
  cut_params$piece_track_cache <- new_environment()

  cut_params
}

#' A fresh grid environment for one build
#' @param spacing The gap each role leaves between its instances, as a
#'   fraction of a tile: a named list, a missing role leaving none.
#' @noRd
calendar_new_grid <- function(spacing = list()) {
  new_environment(list(
    roles = NULL,
    spacing = spacing,
    counts = NULL,
    geometry = calendar_grid_geometry(character(), list(1L), spacing),
    n_row = 1L,
    n_col = 1L,
    version = 0L
  ))
}

#' Grow the shared grid's slot sizes to fit one panel
#'
#' Recomputes the grid's geometry whenever a slot grows, and bumps its
#' `version` so cached piece placements are recomputed too.
#' @param grid This build's grid environment (`CoordCalendar$.grid`),
#'   mutated in place.
#' @param roles The role of each layout level, finest first.
#' @param counts This panel's slot sizes, from `calendar_piece_counts()`.
#' @noRd
calendar_add_counts <- function(grid, roles, counts) {
  if (is.null(grid$roles)) {
    grid$roles <- roles
  } else if (!identical(grid$roles, roles)) {
    cli::cli_abort(
      "Every panel of a calendar must have the same layout.",
      .internal = TRUE
    )
  }
  old <- grid$counts
  merged <- if (is.null(old)) {
    counts
  } else {
    Map(
      function(a, b) {
        n <- max(length(a), length(b))
        pmax(pad_zeros(a, n), pad_zeros(b, n))
      },
      old,
      counts
    )
  }
  if (identical(merged, old)) {
    return(invisible(merged))
  }
  grid$counts <- merged
  grid$geometry <- calendar_grid_geometry(roles, merged, grid$spacing)
  grid$n_row <- length(grid$geometry$layout$row$y)
  grid$n_col <- length(grid$geometry$layout$col$x)
  grid$version <- grid$version + 1L
  invisible(merged)
}

#' A calendar's render-time context
#'
#' Bundles the flip transposition, the grid layout and the theme for the
#' drawing functions below.
#' @param coord The `CoordCalendar`.
#' @param panel_params Panel params, set up by `CoordCalendar$panel_cuts()`.
#' @param theme The plot's theme.
#' @returns A list with `layout` (from `coord$grid_layout()`), `geometry`
#'   (the grid's, from `calendar_grid_geometry()`), `tracks` (from
#'   `coord$piece_tracks()`), `theme` and `transpose` (from
#'   `calendar_transposition()`).
#' @noRd
calendar_render_context <- function(coord, panel_params, theme) {
  list(
    layout = coord$grid_layout(panel_params),
    geometry = panel_params$grid$geometry,
    tracks = coord$piece_tracks(panel_params),
    theme = theme,
    transpose = calendar_transposition(coord$is_flipped),
    flipped = isTRUE(coord$is_flipped)
  )
}

#' How a calendar maps onto the physical axes
#'
#' `calendar_grid_geometry()` measures the grid in one orientation only (columns
#' along time, rows across it, top to bottom); this maps that onto the
#' panel's actual `x`/`y`, differently for `time = "y"` than `time = "x"`.
#'
#' A flipped calendar reflects each grid dimension (`1 - (pos + extent)`) so
#' rows still read left to right and columns top to bottom, but a tile's own
#' contents (data, background, `cell` rules) keep the direction of the axis
#' they're drawn against, so the grid of tiles is reflected while a tile's
#' interior is only swapped, hence the two mappings below.
#'
#' @param flip `coord$is_flipped`: does time run up the panel rather than
#'   across it?
#' @returns A list of:
#'   * `track()`: where one dimension of `calendar_grid_geometry()` sits on the
#'     physical axis it runs along, as `pos`/`extent`.
#'   * `box()`: a whole tile, from its along/across position and extent, as
#'     physical `x`/`y`/`width`/`height`.
#'   * `at()`: a point a given fraction of the way into such a tile, as
#'     physical `x`/`y`; the fraction is *not* reflected (see above).
#'   * `span()`: a box covering part of such a tile in the time direction and
#'     the whole of it in the other, as physical `x`/`y`/`width`/`height`; as
#'     with `at()`, the part is measured inside the tile and so is not
#'     reflected.
#'   * `point()`: a point of the panel's own grid geometry, as physical
#'     `x`/`y`; i.e. `box()` with no extent.
#'   * `local()`: a point inside a single tile, in that tile's own `[0, 1]`
#'     coordinates, swapped but never reflected.
#'   * `just()`, `margin()`: an `element_text()`'s justification and margin,
#'     transposed the same way `local()` transposes a position.
#'   * `across_aes`: the aesthetics running across the time direction, which
#'     the row of the grid offsets.
#'   * `axis_h`, `axis_v`: which dimension of the layout the horizontal and
#'     vertical axes repeat along, and whether that dimension's tracks run
#'     against the direction npc measures in (see `calendar_dim_tracks()`).
#' @noRd
calendar_transposition <- function(flip) {
  # Measures a position from the other end of the panel. `unit`s reflect
  # against `unit(1, "npc")` so `tile_viewport()` can hand them straight in.
  reflect <- function(pos, extent) {
    if (is.unit(pos) || is.unit(extent)) {
      unit(1, "npc") - pos - extent
    } else {
      1 - pos - extent
    }
  }

  track <- if (flip) {
    function(dim) list(pos = reflect(dim[[1]], dim[[2]]), extent = dim[[2]])
  } else {
    function(dim) list(pos = dim[[1]], extent = dim[[2]])
  }

  box <- if (flip) {
    function(along, across, along_extent, across_extent) {
      list(
        x = reflect(across, across_extent),
        y = reflect(along, along_extent),
        width = across_extent,
        height = along_extent
      )
    }
  } else {
    function(along, across, along_extent, across_extent) {
      list(
        x = along,
        y = across,
        width = along_extent,
        height = across_extent
      )
    }
  }

  at <- if (flip) {
    function(along, across, along_extent, across_extent, along_at, across_at) {
      tile <- box(along, across, along_extent, across_extent)
      list(
        x = tile$x + tile$width * across_at,
        y = tile$y + tile$height * along_at
      )
    }
  } else {
    function(along, across, along_extent, across_extent, along_at, across_at) {
      tile <- box(along, across, along_extent, across_extent)
      list(
        x = tile$x + tile$width * along_at,
        y = tile$y + tile$height * across_at
      )
    }
  }

  # Like `at()`, but taking an extent along the time direction rather than a
  # single point: the tile is placed (and so reflected) first, then the span
  # is offset into it, which keeps the span running the same way as the
  # tile's own interior rather than reversed with the grid.
  span <- if (flip) {
    function(
      along,
      across,
      along_extent,
      across_extent,
      along_at,
      along_span
    ) {
      tile <- box(along, across, along_extent, across_extent)
      list(
        x = tile$x,
        y = tile$y + tile$height * along_at,
        width = tile$width,
        height = tile$height * along_span
      )
    }
  } else {
    function(
      along,
      across,
      along_extent,
      across_extent,
      along_at,
      along_span
    ) {
      tile <- box(along, across, along_extent, across_extent)
      list(
        x = tile$x + tile$width * along_at,
        y = tile$y,
        width = tile$width * along_span,
        height = tile$height
      )
    }
  }

  list(
    track = track,
    box = box,
    at = at,
    span = span,
    point = function(x, y) box(x, y, 0, 0)[c("x", "y")],
    local = if (flip) {
      function(x, y) list(x = y, y = x)
    } else {
      function(x, y) list(x = x, y = y)
    },
    just = if (flip) {
      function(hjust, vjust) list(hjust = vjust, vjust = hjust)
    } else {
      function(hjust, vjust) list(hjust = hjust, vjust = vjust)
    },
    # `c(top, right, bottom, left)`; swapping axes swaps top/right and
    # bottom/left.
    margin = if (flip) {
      function(margin) margin[c(2L, 1L, 4L, 3L)]
    } else {
      function(margin) margin
    },
    across_aes = if (flip) ggplot_global$x_aes else ggplot_global$y_aes,
    # gtable rows build downwards (against npc `y`), columns rightwards
    # (with it).
    axis_h = list(dim = if (flip) "row" else "col", reverse = flip),
    axis_v = list(dim = if (flip) "col" else "row", reverse = !flip)
  )
}

#' A tile's viewport within the panel
#' @param x,y,width,height The tile's position and extent, as `unit()`
#'   objects in the grid's own (unflipped) orientation.
#' @param transpose The flip transposition, from `calendar_transposition()`.
#' @noRd
tile_viewport <- function(x, y, width, height, transpose) {
  tile <- transpose$box(x, y, width, height)
  viewport(
    x = tile$x,
    y = tile$y,
    width = tile$width,
    height = tile$height,
    just = c(0, 0)
  )
}

#' Drop `zeroGrob`s from a grob tree
#'
#' A blanked theme element leaves a named `zeroGrob()` behind, possibly
#' nested. Recurses into every `gTree`.
#' @param grob a grob
#' @noRd
strip_zero_grobs <- function(grob) {
  if (!inherits(grob, "gTree")) {
    return(grob)
  }
  keep <- !vapply(grob$children, inherits, logical(1), what = "zeroGrob")
  kept <- lapply(grob$children[keep], strip_zero_grobs)
  # `setChildren()` keeps `childrenOrder` in step with `children`.
  setChildren(grob, inject(gList(!!!unname(kept))))
}

#' Where every tile of the grid sits, as plain numbers
#'
#' As npc numerics rather than units, for the vectorised drawing path
#' (`tiled_grob_geometry()`), which places its geometry directly in the
#' panel's own coordinates. Tiles are listed row-major, matching
#' `repeat_grob_in_grid()`.
#' @param ctx Render context, from `calendar_render_context()`; only `layout`
#'   and `transpose` are used.
#' @returns A list of npc `x`, `y`, `width` and `height`, each with one value
#'   per tile, already transposed onto the physical axes when flipped.
#' @noRd
tile_positions <- function(ctx) {
  layout <- ctx$layout
  n_row <- length(layout$row$y)
  n_col <- length(layout$col$x)
  row <- rep(seq_len(n_row), each = n_col)
  col <- rep(seq_len(n_col), times = n_row)

  ctx$transpose$box(
    along = layout$col$x[col],
    across = layout$row$y[row],
    along_extent = layout$col$width[col],
    across_extent = layout$row$height[row]
  )
}

#' A unit's npc values, or `NULL` if it has none
#'
#' Only npc values scale meaningfully by a tile's extent; anything else is
#' left to the replicating path to resolve inside a viewport.
#' @param u a unit, or anything else
#' @noRd
npc_values <- function(u) {
  if (!is.unit(u) || !all(unitType(u) == "npc")) {
    return(NULL)
  }
  as.numeric(u)
}

#' Does a grob build what it draws at draw time?
#'
#' The vectorised tiling path reads and rebuilds a grob's slots, so it can
#' only handle grobs whose slots *are* what gets drawn. A `makeContent()`/
#' `makeContext()` method generates content when drawn instead.
#' @param grob a grob
#' @noRd
draws_own_content <- function(grob) {
  # The base grob classes have no such methods.
  classes <- setdiff(class(grob), c("gTree", "grob", "gDesc"))
  for (class in classes) {
    for (generic in c("makeContent", "makeContext")) {
      method <- utils::getS3method(generic, class, optional = TRUE)
      if (!is.null(method)) {
        return(TRUE)
      }
    }
  }
  FALSE
}

#' Flatten a grob tree down to the leaves that actually draw
#'
#' The vectorised path draws the leaves directly into the panel, so any
#' structure between them and the panel must change nothing: a plain
#' `gTree` with no viewport, no `gp` and no children viewports is descended
#' into; a `zeroGrob()` draws nothing and is dropped. Anything else, such as
#' a viewport to push, graphical parameters to inherit, or a `gTree`
#' subclass that builds its own content at draw time, is refused, so the
#' caller falls back to replication rather than silently dropping it.
#' @param grob a grob
#' @returns A flat list of leaf grobs in drawing order, or `NULL` if the tree
#'   holds anything the vectorised path cannot reproduce.
#' @noRd
flatten_drawn_grobs <- function(grob) {
  if (inherits(grob, "zeroGrob")) {
    return(list())
  }
  if (!inherits(grob, "gTree") || draws_own_content(grob)) {
    return(if (is.null(grob$vp)) list(grob) else NULL)
  }
  if (!is.null(grob$vp) || !is.null(grob$gp) || !is.null(grob$childrenvp)) {
    return(NULL)
  }
  leaves <- list()
  for (child in grob$children) {
    child_leaves <- flatten_drawn_grobs(child)
    if (is.null(child_leaves)) {
      return(NULL)
    }
    leaves <- c(leaves, child_leaves)
  }
  leaves
}

#' Repeat one rect into every tile
#'
#' One vectorised `rectGrob()`, one `x`/`y`/`width`/`height` value per tile
#' and a single shared `gp`.
#' @param grob The rect to repeat.
#' @param tiles Tile positions, from `tile_positions()`.
#' @returns A `rectGrob()`, or `NULL` if the rect cannot be placed this way.
#' @noRd
tile_rect_grob <- function(grob, tiles) {
  x <- npc_values(grob$x)
  y <- npc_values(grob$y)
  width <- npc_values(grob$width)
  height <- npc_values(grob$height)
  # One rect per tile: a rect already describing several instances isn't a
  # shape the calendar draws.
  if (any(lengths(list(x, y, width, height)) != 1L)) {
    return(NULL)
  }
  rectGrob(
    x = unit(tiles$x + x * tiles$width, "npc"),
    y = unit(tiles$y + y * tiles$height, "npc"),
    width = unit(width * tiles$width, "npc"),
    height = unit(height * tiles$height, "npc"),
    just = grob$just,
    hjust = grob$hjust,
    vjust = grob$vjust,
    gp = grob$gp,
    name = grob$name
  )
}

#' Repeat one polyline into every tile
#'
#' Tiles the cell rules' single vectorised polyline (`calendar_rule_grob()`)
#' with the same `id.lengths` trick one level up.
#' @param grob The polyline to repeat.
#' @param tiles Tile positions, from `tile_positions()`.
#' @returns A `polylineGrob()`, or `NULL` if the polyline cannot be placed
#'   this way.
#' @noRd
tile_polyline_grob <- function(grob, tiles) {
  # Neither an `id` (per-point) nor an `arrow` (per-line) is a shape the
  # calendar draws.
  if (!is.null(grob$id) || !is.null(grob$arrow)) {
    return(NULL)
  }
  x <- npc_values(grob$x)
  y <- npc_values(grob$y)
  if (is.null(x) || is.null(y) || length(x) != length(y)) {
    return(NULL)
  }
  n <- length(x)
  n_tile <- length(tiles$x)
  polylineGrob(
    x = unit(
      rep(tiles$x, each = n) +
        rep(x, times = n_tile) * rep(tiles$width, each = n),
      "npc"
    ),
    y = unit(
      rep(tiles$y, each = n) +
        rep(y, times = n_tile) * rep(tiles$height, each = n),
      "npc"
    ),
    id.lengths = rep(grob$id.lengths %||% n, times = n_tile),
    gp = grob$gp,
    name = grob$name
  )
}

#' Draw a grob's geometry across the grid, rather than replicating the grob
#'
#' Collapses what would be `n_row * n_col` grobs (each in its own viewport)
#' into one grob per shape, keeping the draw cost constant in grid size. A
#' leaf whose `gp` varies across its own instances is refused, since
#' repeating those instances would slide the parameters out of step.
#' @inheritParams tile_grob_in_grid
#' @returns A grob drawing `grob` in every tile, or `NULL` if it holds
#'   anything this cannot reproduce, in which case the caller replicates it
#'   the slow way instead.
#' @noRd
tiled_grob_geometry <- function(grob, ctx) {
  leaves <- flatten_drawn_grobs(grob)
  if (is.null(leaves)) {
    return(NULL)
  }
  # Nothing to draw is the same nothing in every tile.
  if (length(leaves) == 0L) {
    return(ggplot2::zeroGrob())
  }

  tiles <- tile_positions(ctx)
  tiled <- vector("list", length(leaves))
  for (i in seq_along(leaves)) {
    leaf <- leaves[[i]]
    drawn <- if (any(lengths(leaf$gp) > 1L)) {
      NULL
    } else if (draws_own_content(leaf)) {
      NULL
    } else if (inherits(leaf, "rect") && !inherits(leaf, "gTree")) {
      tile_rect_grob(leaf, tiles)
    } else if (inherits(leaf, "polyline") && !inherits(leaf, "gTree")) {
      tile_polyline_grob(leaf, tiles)
    }
    if (is.null(drawn)) {
      return(NULL)
    }
    tiled[[i]] <- drawn
  }
  inject(grobTree(!!!tiled))
}

#' Draw a grob in every tile of the grid
#'
#' Tiles by geometry where possible (`tiled_grob_geometry()`); otherwise
#' falls back to replicating per tile (`repeat_grob_in_grid()`).
#' @param grob The grob to tile, describing one tile in its own `[0, 1]`
#'   coordinates.
#' @param ctx Render context, from `calendar_render_context()`; only `layout`
#'   and `transpose` are used.
#' @noRd
tile_grob_in_grid <- function(grob, ctx) {
  tiled_grob_geometry(grob, ctx) %||% repeat_grob_in_grid(grob, ctx)
}

#' Replicate a grob into a row x column grid
#'
#' Every tile gets its own copy of `grob` inside its own viewport. Blanked
#' `panel.grid.*` elements are stripped first (`strip_zero_grobs()`) so only
#' children that actually draw something are replicated.
#' @inheritParams tile_grob_in_grid
#' @noRd
repeat_grob_in_grid <- function(grob, ctx) {
  grob <- strip_zero_grobs(grob)

  layout <- ctx$layout
  n_row <- length(layout$row$y)
  n_col <- length(layout$col$x)

  grobs <- vector("list", n_row * n_col)
  i <- 0L
  for (r in seq_len(n_row)) {
    for (c in seq_len(n_col)) {
      i <- i + 1L
      grobs[[i]] <- grobTree(
        grob,
        vp = tile_viewport(
          x = unit(layout$col$x[c], "npc"),
          y = unit(layout$row$y[r], "npc"),
          width = unit(layout$col$width[c], "npc"),
          height = unit(layout$row$height[r], "npc"),
          transpose = ctx$transpose
        )
      )
    }
  }
  inject(grobTree(!!!grobs))
}

# grid geometry ---------------------------------------------------------

#' Tolerance for comparing npc values
#' @noRd
NPC_TOL <- 1e-9

#' Tolerance for comparing time values
#'
#' Native time can be as large as a `POSIXct`'s ~1.8e9, well past where
#' `NPC_TOL` would resolve, so the tolerance is scaled instead: a millionth
#' of the finest cut spacing in play, floored at a few ULPs.
#' @param x The time value(s) the tolerance is scaled against for the ULP
#'   floor.
#' @param spacing Spacing(s) of the cuts being compared: differences between
#'   neighbouring boundaries of each granule, not between different
#'   granules. Zero, negative and non-finite entries are dropped; `NULL` or
#'   nothing left falls back to the ULP floor.
#' @noRd
time_tol <- function(x, spacing = NULL) {
  ulp <- 8 * .Machine$double.eps * max(abs(x), 1)
  spacing <- spacing[is.finite(spacing) & spacing > 0]
  if (!length(spacing)) {
    return(ulp)
  }
  max(ulp, min(spacing) * 1e-6)
}

#' Spacing of each of a set of cut vectors
#'
#' The `spacing` `time_tol()` wants: neighbour differences *within* each
#' granule's own cuts, keeping the vectors apart so that a row cut landing on
#' a column cut does not report a spacing of nearly zero. `NULL` granules
#' contribute nothing.
#' @param ... Numeric cut vectors, any of which may be `NULL`.
#' @noRd
cut_spacings <- function(...) {
  unlist(
    lapply(list(...), function(cuts) {
      if (length(cuts) > 1L) diff(cuts) else NULL
    }),
    use.names = FALSE
  )
}

#' Tile geometry of the calendar grid
#'
#' The single source of truth for where each calendar tile sits: read by
#' data placement, panel decoration and the repeated axes.
#'
#' The grid is a tree of slots. A slot of the finest level is a single tile,
#' one unit along and across. A slot of any coarser level holds slots of the
#' level below, stacked in that level's direction with its gap between them:
#' as many as the most children any item of that level holds in that
#' ordinal position (`counts`), across every column and panel. Since a
#' slot's size depends only on its level and ordinal, every second pane of
#' every column starts at the same row, however many rows each first pane
#' actually needed. The panel is the coarsest level's slots stacked the same
#' way.
#'
#' A tile's offset in a direction is the sum, over every level stacking in
#' that direction, of the extents of the slots before its own and their gaps
#' (`cum`). The tracks of a direction are every offset any tile of the tree
#' takes (whether or not any panel puts a piece there), each one unit long.
#'
#' Positions are npc within the panel, always in unflipped orientation (rows
#' stacked vertically, columns side by side); `calendar_transposition()`
#' maps them onto the physical axes.
#'
#' @param roles The role of each layout level, finest first (see
#'   `calendar_layout_roles`).
#' @param counts Slot sizes, one entry per level: `counts[[k]][j]` is the
#'   most level-`k` items held by any item of level `k + 1` (or the panel,
#'   for the coarsest) that is itself the `j`-th of its parent. See
#'   `calendar_piece_counts()`.
#' @param spacing Gap sizes as a named list by role, each entry a fraction of
#'   one tile's own extent rather than an absolute `unit()`. A missing entry
#'   is no gap, which gives back the seamless edge-to-edge grid.
#' @returns A list of:
#'   * `layout`: `col` (`x`, the left edge of each column, and `width`) and
#'     `row` (`y`, the bottom edge of each row, and `height`). Rows are
#'     indexed from the top, as everywhere else in the calendar, so `row$y`
#'     decreases.
#'   * `dirs`, `cum`: each level's direction, and the offset each of its
#'     slots starts at within its parent, for `calendar_piece_tracks()`.
#'   * `along`, `across`: per direction, the `offset` of each track (in
#'     tiles) and, between each pair of neighbouring tracks, the `owner` role
#'     (the coarsest level stacking in that direction to separate them) and
#'     the `gap` left between them.
#' @noRd
calendar_grid_geometry <- function(roles, counts, spacing = list()) {
  n_level <- length(roles)
  if (n_level == 0L) {
    return(list(
      layout = list(
        col = list(x = 0, width = 1),
        row = list(y = 0, height = 1)
      ),
      dirs = character(),
      cum = list(),
      along = list(offset = 0, owner = character(), gap = numeric()),
      across = list(offset = 0, owner = character(), gap = numeric())
    ))
  }
  dirs <- calendar_role_dir(roles)
  gaps <- vapply(
    roles,
    function(role) as.numeric(spacing[[role]] %||% 0),
    numeric(1),
    USE.NAMES = FALSE
  )
  # Column 1 measures along the time axis, column 2 across it.
  dim_of <- function(dir) if (dir == "along") 1L else 2L
  # The extent of a run of slots stacked in `dir`, separated by `gap`.
  stack <- function(ext, dir, gap) {
    n <- nrow(ext)
    out <- c(max(ext[, 1L]), max(ext[, 2L]))
    d <- dim_of(dir)
    out[d] <- sum(ext[, d]) + (n - 1L) * gap
    out
  }

  n_slots <- vapply(counts, function(n) max(c(n, 1L)), numeric(1))
  ext <- vector("list", n_level)
  ext[[1L]] <- matrix(1, nrow = n_slots[1L], ncol = 2L)
  for (k in seq_len(n_level)[-1L]) {
    children <- pad_zeros(counts[[k - 1L]], n_slots[k])
    ext[[k]] <- t(vapply(
      seq_len(n_slots[k]),
      function(j) {
        n <- max(children[j], 1L)
        stack(
          ext[[k - 1L]][seq_len(n), , drop = FALSE],
          dirs[k - 1L],
          gaps[k - 1L]
        )
      },
      numeric(2)
    ))
  }
  n_top <- max(c(counts[[n_level]], 1L))
  panel <- stack(
    ext[[n_level]][seq_len(n_top), , drop = FALSE],
    dirs[n_level],
    gaps[n_level]
  )

  cum <- lapply(seq_len(n_level), function(k) {
    size <- ext[[k]][, dim_of(dirs[k])] + gaps[k]
    c(0, cumsum(size))[seq_len(nrow(ext[[k]]))]
  })

  # Every tile of the tree, walked down from the panel.
  ord <- matrix(0L, nrow = n_top, ncol = n_level)
  ord[, n_level] <- seq_len(n_top)
  offset <- matrix(0, nrow = n_top, ncol = 2L)
  offset[, dim_of(dirs[n_level])] <- cum[[n_level]][seq_len(n_top)]
  for (k in rev(seq_len(n_level - 1L))) {
    children <- pad_zeros(counts[[k]], n_slots[k + 1L])
    n <- pmax(children[ord[, k + 1L]], 1L)
    keep <- rep(seq_len(nrow(ord)), n)
    i <- sequence(n)
    ord <- ord[keep, , drop = FALSE]
    ord[, k] <- i
    offset <- offset[keep, , drop = FALSE]
    d <- dim_of(dirs[k])
    offset[, d] <- offset[, d] + cum[[k]][i]
  }

  tracks <- function(dir) {
    at <- offset[, dim_of(dir)]
    o <- order(at)
    at <- at[o]
    # Tracks are a whole tile apart at least, so this cannot merge two.
    first <- c(TRUE, diff(at) > 0.5)
    at <- at[first]
    levels <- which(dirs == dir)
    tuple <- ord[o, levels, drop = FALSE][first, , drop = FALSE]
    n <- length(at)
    owner <- character(max(n - 1L, 0L))
    for (b in seq_len(n - 1L)) {
      differs <- levels[tuple[b, ] != tuple[b + 1L, ]]
      owner[b] <- roles[if (length(differs)) max(differs) else levels[1L]]
    }
    list(offset = at, owner = owner, gap = diff(at) - 1)
  }
  along <- tracks("along")
  across <- tracks("across")

  list(
    layout = list(
      col = list(
        x = along$offset / panel[1L],
        width = rep(1 / panel[1L], length(along$offset))
      ),
      # Rows are indexed from the top; npc `y` measures from the bottom.
      row = list(
        y = 1 - (across$offset + 1) / panel[2L],
        height = rep(1 / panel[2L], length(across$offset))
      )
    ),
    dirs = dirs,
    cum = cum,
    along = along,
    across = across
  )
}

#' Extend a vector to a length with zeros
#' @noRd
pad_zeros <- function(x, n) {
  c(x, rep(0L, max(n - length(x), 0L)))
}

#' Split one dimension of the layout into gtable tracks
#'
#' A gap between calendar tiles becomes an empty track, since a gtable's
#' tracks tile it end to end.
#' @param dim One dimension of `calendar_grid_geometry()`'s layout, i.e. a
#'   list of position and extent.
#' @param reverse `TRUE` when the gtable is built against the direction npc
#'   measures in, as a column of gtable rows is (downwards, against `y`).
#' @returns A list with `sizes` (npc track sizes, summing to 1) and `tile` (a
#'   logical marking which tracks hold a tile rather than a gap), in the
#'   gtable's own order.
#' @noRd
calendar_dim_tracks <- function(dim, reverse) {
  pos <- dim[[1]]
  extent <- dim[[2]]
  if (reverse) {
    pos <- 1 - (pos + extent)
  }
  ord <- order(pos)
  pos <- pos[ord]
  extent <- extent[ord]

  n <- length(pos)
  ends <- pos + extent
  # Interleave the space before each tile with the tile itself.
  sizes <- c(c(rbind(pos - c(0, ends[-n]), extent)), 1 - ends[n])
  tile <- c(rep(c(FALSE, TRUE), n), FALSE)
  keep <- tile | sizes > NPC_TOL
  list(sizes = sizes[keep], tile = tile[keep])
}

#' Place a repeated grob into tile tracks, leaving the gaps empty
#' @param grob The grob to repeat.
#' @param tile The `tile` flags from `calendar_dim_tracks()`.
#' @noRd
calendar_track_grobs <- function(grob, tile) {
  grobs <- rep(list(ggplot2::zeroGrob()), length(tile))
  grobs[tile] <- list(grob)
  grobs
}

#' Repeat an axis along one dimension of the grid
#'
#' A gtable of one track per tile, with an empty track wherever the layout
#' leaves a gap.
#' @param axis_grobs The axis grobs from the wrapped coord's own renderer.
#' @param ctx Render context, from `calendar_render_context()`; only `layout`
#'   is used.
#' @param axis The dimension to repeat along and its direction, i.e.
#'   `ctx$transpose$axis_h` or `$axis_v`.
#' @param vertical Is this the vertical (left/right) axis?
#' @noRd
calendar_axis_gtable <- function(axis_grobs, ctx, axis, vertical) {
  dim <- ctx$layout[[axis$dim]]
  if (length(dim[[1]]) < 2L) {
    return(axis_grobs)
  }
  track <- calendar_dim_tracks(dim, reverse = axis$reverse)
  sizes <- unit(track$sizes, "npc")
  lapply(axis_grobs, function(grob) {
    grobs <- calendar_track_grobs(grob, track$tile)
    if (vertical) {
      gtable_col("y_axis", grobs, width = grobWidth(grob), heights = sizes)
    } else {
      gtable_row("x_axis", grobs, height = grobHeight(grob), widths = sizes)
    }
  })
}

# calendar pieces -------------------------------------------------------

#' The pieces the calendar grid is made of
#'
#' Cuts the axis at every layout level's boundaries at once. Each piece is a
#' maximal span falling in a single instance of every level, so exactly one
#' tile of the grid, and is folded onto the row of the finest level it came
#' from rather than its own start.
#'
#' Pieces run in time order, so the items of each level (an instance of the
#' level, cut short at the boundaries of every coarser one) are runs of
#' pieces, and each item's place within its parent is a count along those
#' runs.
#'
#' @param level_cuts Numeric cuts of each layout level, finest first, `NULL`
#'   for a level the panel does not have.
#' @param row_cuts The numeric row grid, spanning the whole axis.
#' @param top_cuts The numeric cuts of the coarsest level, or the time range
#'   itself when there is none.
#' @param close The numeric time the calendar closes at, from
#'   `calendar_close()`. Cuts past it describe time the calendar has no room
#'   for, and are dropped.
#' @returns A list describing `length(cuts) - 1` pieces:
#'   * `cuts`: the numeric boundaries, one more than there are pieces.
#'   * `origins`: the start of the row each piece is a part of, to fold by.
#'   * `start`: per level, does the piece open a new item of that level?
#'     Every piece is an item of the finest level.
#'   * `ord`: per level, the place of the piece's item within its parent
#'     item (the panel, for the coarsest level).
#' @noRd
calendar_pieces <- function(level_cuts, row_cuts, top_cuts, close) {
  start <- top_cuts[1L]
  # Cuts from different granules reaching the same boundary can differ in
  # the last bit or two, so they're compared with a tolerance (`time_tol()`)
  # rather than matched exactly.
  tol <- time_tol(
    c(start, close),
    inject(cut_spacings(top_cuts, row_cuts, !!!level_cuts))
  )

  # The last cut of the coarsest level closes it rather than opening a new
  # instance, so it never cuts a row; `close` says where the last row ends.
  inner <- c(
    top_cuts[-length(top_cuts)],
    row_cuts,
    unlist(level_cuts, use.names = FALSE)
  )
  inner <- sort(inner[inner > start + tol & inner < close - tol])
  if (length(inner) > 0L) {
    inner <- inner[c(TRUE, diff(inner) > tol)]
  }
  cuts <- c(start, inner, close)

  n <- length(cuts) - 1L
  # Placed by the middle of each piece, clear of the boundaries the cuts of
  # different levels may disagree on in the last bit or two.
  mid <- (cuts[-1L] + cuts[-length(cuts)]) / 2
  n_level <- length(level_cuts)
  starts <- vector("list", n_level)
  ord <- vector("list", n_level)
  parent <- c(TRUE, rep(FALSE, n - 1L))
  for (k in rev(seq_len(n_level))) {
    opens <- parent
    if (k == 1L) {
      opens <- rep(TRUE, n)
    } else if (!is.null(level_cuts[[k]])) {
      inst <- loop_index(mid, level_cuts[[k]])
      opens <- opens | c(TRUE, inst[-1L] != inst[-n])
    }
    count <- cumsum(opens)
    first <- which(parent)
    ord[[k]] <- count - count[first][cumsum(parent)] + 1L
    starts[[k]] <- opens
    parent <- opens
  }

  list(
    cuts = cuts,
    origins = row_cuts[loop_index(mid, row_cuts)],
    start = starts,
    ord = ord
  )
}

#' The slots a panel's pieces need
#'
#' For each level, the most items any item of the level above holds, per
#' the ordinal of that parent: the `counts` of `calendar_grid_geometry()`.
#' @param pieces The panel's pieces, from `calendar_pieces()`.
#' @returns A list of integer vectors, one per level, finest first. The
#'   coarsest level's is a single count, of the items in the panel.
#' @noRd
calendar_piece_counts <- function(pieces) {
  n_level <- length(pieces$ord)
  if (n_level == 0L) {
    return(list())
  }
  n <- length(pieces$cuts) - 1L
  counts <- vector("list", n_level)
  for (k in seq_len(n_level - 1L)) {
    first <- which(pieces$start[[k + 1L]])
    last <- c(first[-1L] - 1L, n)
    children <- pieces$ord[[k]][last]
    slot <- pieces$ord[[k + 1L]][first]
    out <- integer(max(slot))
    for (j in unique(slot)) {
      out[j] <- max(children[slot == j])
    }
    counts[[k]] <- out
  }
  counts[[n_level]] <- max(pieces$ord[[n_level]])
  counts
}

#' Which tile of the grid is each piece drawn in?
#' @param pieces The panel's pieces, from `calendar_pieces()`.
#' @param geometry The grid's geometry, from `calendar_grid_geometry()`.
#' @returns A list of `row` and `col`, the track each piece is drawn in.
#' @noRd
calendar_piece_tracks <- function(pieces, geometry) {
  n <- length(pieces$cuts) - 1L
  offset <- list(along = numeric(n), across = numeric(n))
  for (k in seq_along(geometry$dirs)) {
    dir <- geometry$dirs[k]
    offset[[dir]] <- offset[[dir]] + geometry$cum[[k]][pieces$ord[[k]]]
  }
  # Tracks are a whole tile apart at least, so half a tile is a safe margin
  # for the sums disagreeing in the last bit.
  track <- function(at, tracks) findInterval(at + 0.5, tracks$offset)
  list(
    row = track(offset$across, geometry$across),
    col = track(offset$along, geometry$along)
  )
}

# granule instances -----------------------------------------------------

#' Where every instance of one granule falls, and what time it is at
#'
#' Labels and fills can't be a single grob repeated into every tile like the
#' rules, since each instance names a different time and sits at a
#' different position. Positions are derived the same way as for data: from
#' the piece the instance falls in and the plain coord's own rescaling.
#'
#' @param granule One of `calendar_granules`. `row`, `pane` and `col` cover
#'   every layout level in that role.
#' @param params The panel params, holding the numeric cuts, the pieces the
#'   calendar is made of, and `granule_source` (see
#'   `calendar_granule_source()`).
#' @returns A data frame of `time` (native), `piece` (which the tile is
#'   resolved from at draw time, see `calendar_piece_tracks()`), `last_piece`
#'   (the last piece the instance covers, for an instance spanning several
#'   pieces; `piece` itself otherwise) and `start`/`end` (the span of the
#'   instance within its row's window, in npc); or `NULL` for a granule with
#'   nothing to place. A block's table also has `first` (does this segment
#'   carry the block's label?) and `boundary` (does a block boundary open
#'   it?).
#' @noRd
calendar_granule_table <- function(granule, params) {
  source <- params$granule_source
  pieces <- params$pieces

  switch(
    granule,
    # Cut over the whole calendar rather than a single row, so a granule
    # that doesn't divide a row evenly still lands correctly. The largest
    # table (one row per cell of the calendar), so built only on demand.
    cell = {
      cell_cuts <- calendar_axis_cuts(
        source$cell_span,
        source$cell,
        name = "cells"
      )
      if (is.null(cell_cuts)) {
        return(NULL)
      }
      cell_cuts <- as.numeric(source$trans$transform(cell_cuts))
      n_cell <- length(cell_cuts) - 1L
      calendar_place_instances(
        starts = cell_cuts[seq_len(n_cell)],
        ends = cell_cuts[-1L],
        pieces = pieces,
        trans = source$trans,
        rescale = source$rescale
      )
    },
    block = calendar_block_instances(
      params$block_cuts,
      pieces,
      source$trans,
      source$rescale
    ),
    {
      levels <- which(params$roles == granule)
      tables <- lapply(levels, calendar_level_instances, params = params)
      tables <- tables[!vapply(tables, is.null, logical(1))]
      if (length(tables) == 0L) NULL else vctrs::vec_rbind(!!!tables)
    }
  )
}

#' Instances of one layout level
#'
#' The finest level's items are the pieces themselves, named by the time
#' each starts at. A coarser level's items (an instance cut short at every
#' coarser boundary) each hold a run of pieces: placed at the tile of the
#' first and covering every one through the last (see
#' `calendar_covered_instances()`, one rect per piece for a fill), named by
#' the time in the middle of the item, clear of the boundaries it was cut at.
#' @param k The level, counted from the finest.
#' @param params The panel params.
#' @noRd
calendar_level_instances <- function(k, params) {
  source <- params$granule_source
  pieces <- params$pieces
  if (k == 1L) {
    cuts <- pieces$cuts
    n_piece <- length(cuts) - 1L
    return(calendar_place_instances(
      starts = cuts[seq_len(n_piece)],
      ends = cuts[-1L],
      pieces = pieces,
      trans = source$trans,
      rescale = source$rescale
    ))
  }
  if (is.null(params$level_cuts[[k]])) {
    return(NULL)
  }
  cuts <- pieces$cuts
  starts <- pieces$start[[k]]
  first <- which(starts)
  # An item runs until the next starts; the last runs to the calendar's end.
  last <- c(first[-1L] - 1L, length(starts))
  # Spanning the whole of the row it is placed at (not just the item's own
  # first cell) keeps its label at the same edge wherever in the row the
  # item starts.
  vctrs::data_frame(
    time = source$trans$inverse((cuts[first] + cuts[last + 1L]) / 2),
    piece = first,
    last_piece = last,
    start = rep(0, length(first)),
    end = rep(1, length(first))
  )
}

#' Instances of the `block` granule
#'
#' Blocks are decoration: they never cut a row, so a block may start and end
#' part way through one. A block is split into one segment per piece it
#' covers, and restarts at each item of the coarsest layout level (so never
#' spans two columns). Every segment is named by the middle of its block;
#' the first carries the block's label.
#' @param block_cuts The numeric block cuts, or `NULL` for no blocks.
#' @param pieces The panel's pieces, from `calendar_pieces()`.
#' @inheritParams calendar_place_instances
#' @noRd
calendar_block_instances <- function(block_cuts, pieces, trans, rescale) {
  if (is.null(block_cuts)) {
    return(NULL)
  }
  cuts <- pieces$cuts
  start <- cuts[1L]
  close <- cuts[length(cuts)]
  tol <- time_tol(c(start, close), cut_spacings(cuts, block_cuts))
  inner <- block_cuts[block_cuts > start + tol & block_cuts < close - tol]
  seg <- sort(c(cuts, inner))
  seg <- seg[c(TRUE, diff(seg) > tol)]
  n <- length(seg) - 1L
  seg_start <- seg[-length(seg)]
  seg_end <- seg[-1L]
  mid <- (seg_start + seg_end) / 2
  piece <- loop_index(mid, cuts)
  block <- loop_index(mid, block_cuts)

  n_level <- length(pieces$start)
  top_start <- if (n_level > 0L) {
    pieces$start[[n_level]]
  } else {
    c(TRUE, rep(FALSE, length(cuts) - 2L))
  }
  opens_piece <- c(TRUE, piece[-1L] != piece[-n])
  boundary <- c(FALSE, block[-1L] != block[-n])
  first <- c(TRUE, rep(FALSE, n - 1L)) | boundary |
    (opens_piece & top_start[piece])

  inst <- cumsum(first)
  open_at <- which(first)
  close_at <- c(open_at[-1L] - 1L, n)
  time <- trans$inverse((seg_start[open_at] + seg_end[close_at]) / 2)

  pos <- seg_start - pieces$origins[piece] + pieces$origins[1L]
  vctrs::data_frame(
    time = vctrs::vec_slice(time, inst),
    piece = piece,
    last_piece = piece,
    start = rescale(pos),
    end = pmin(rescale(pos + (seg_end - seg_start)), 1),
    first = first,
    boundary = boundary
  )
}

#' The span of each piece within its tile, in npc
#' @param pieces The panel's pieces, from `calendar_pieces()`.
#' @param rescale The time scale's `rescale()`.
#' @returns A list of `from` and `to`, one each per piece.
#' @noRd
calendar_piece_spans <- function(pieces, rescale) {
  cuts <- pieces$cuts
  n <- length(cuts) - 1L
  shift <- pieces$origins[1L] - pieces$origins
  list(
    from = rescale(cuts[seq_len(n)] + shift),
    to = pmin(rescale(cuts[-1L] + shift), 1)
  )
}

#' What a granule's instance table is built from
#'
#' Stashed on the panel params since a granule's *background* isn't known
#' until the theme is in hand at draw time (`render_bg()`, see
#' `calendar_instances()`).
#' @param cut_params The panel params being built.
#' @param time_scale `self$time_scale` from the coord, naming the scale
#'   within `cut_params` that measures time.
#' @param cell_span The span the `cell` granule is cut over, in the scale's
#'   own time type, measured from the start of the row grid so cells stay
#'   aligned to the rows they subdivide.
#' @param cell The resolved `cell` granule, from `cuts$granules`.
#' @param trans The time scale's transformation, from `get_transformation()`.
#' @noRd
calendar_granule_source <- function(
  cut_params,
  time_scale,
  cell_span,
  cell,
  trans
) {
  list(
    cell_span = cell_span,
    cell = cell,
    trans = trans,
    # Maps folded time onto the `[0, 1]` a row's window is drawn in.
    rescale = cut_params[[time_scale]]$rescale
  )
}

#' Instance tables for a set of granules
#' @param params The panel params being built.
#' @param granule_names Which granules to build a table for, as names from
#'   `calendar_granules`.
#' @returns A named list of instance tables, `NULL` for a granule with nothing
#'   to place.
#' @noRd
calendar_granule_tables <- function(params, granule_names) {
  tables <- lapply(granule_names, calendar_granule_table, params = params)
  names(tables) <- granule_names
  tables
}

#' One granule's instance table, building it if it was not built eagerly
#'
#' `panel_cuts()` builds a table for every granule the coord labels, since
#' those are known before the theme is. A granule fill is not: it is set on
#' the theme, seen only by the renderers, and the `cell` table is expensive
#' enough (see `calendar_granule_table()`) that building all five up front
#' would cost every calendar that never sets one. So a table asked for and
#' not found is built here and cached on the panel, keeping `render_bg()`
#' from rebuilding it on a redraw.
#' @param panel_params Panel params, set up by `CoordCalendar$panel_cuts()`.
#' @param granule One of `calendar_granules`.
#' @noRd
calendar_instances <- function(panel_params, granule) {
  table <- panel_params$granule_instances[[granule]]
  if (!is.null(table)) {
    return(table)
  }
  # Wrapped in a list so "built, nothing to place" isn't cached as "not
  # built yet".
  cache <- panel_params$granule_cache
  held <- cache[[granule]]
  if (is.null(held)) {
    held <- list(calendar_granule_table(granule, panel_params))
    cache[[granule]] <- held
  }
  held[[1L]]
}

#' Resolve a granule's instances onto the grid, dropping any with no tile
#'
#' Adds each instance's row and column track (`CoordCalendar$piece_tracks()`)
#' and drops any falling outside the grid.
#' @param instances A granule's instance table, or `NULL`.
#' @param ctx Render context, from `calendar_render_context()`; only `layout`
#'   and `tracks` are used.
#' @returns The table with `row` and `col` columns added, or `NULL` if there
#'   was nothing to place.
#' @noRd
calendar_drawn_instances <- function(instances, ctx) {
  if (is.null(instances)) {
    return(NULL)
  }
  instances$row <- ctx$tracks$row[instances$piece]
  instances$col <- ctx$tracks$col[instances$piece]
  instances <- vctrs::vec_slice(
    instances,
    !is.na(instances$row) &
      !is.na(instances$col) &
      instances$row <= length(ctx$layout$row$y) &
      instances$col <= length(ctx$layout$col$x)
  )
  if (nrow(instances) == 0L) {
    return(NULL)
  }
  instances
}

#' Place instances of one granule into the calendar grid
#'
#' Placed by the piece each instance starts in, giving its tile and fold
#' offset. Kept where it overlaps the calendar rather than where it starts
#' inside it, so a first column opening part way through a granule still
#' gets that granule placed.
#' @param starts,ends The numeric start and end of each instance.
#' @param pieces The panel's pieces, from `calendar_pieces()`.
#' @param trans The time scale's transformation, from `get_transformation()`.
#' @param rescale The time scale's `rescale()`, mapping folded time onto the
#'   `[0, 1]` the row's window is drawn in.
#' @noRd
calendar_place_instances <- function(starts, ends, pieces, trans, rescale) {
  cuts <- pieces$cuts
  close <- cuts[length(cuts)]
  tol <- time_tol(c(cuts[1L], close), c(cut_spacings(cuts), ends - starts))
  inside <- ends > cuts[1L] + tol & starts < close - tol
  starts <- starts[inside]
  ends <- ends[inside]

  piece <- loop_index(starts, cuts)
  # Clipped to the row it starts in: labelled where it begins, the rest
  # belongs to the row (or pane, or column) it carries on into.
  ends <- pmin(ends, cuts[piece + 1L])
  pos <- starts - pieces$origins[piece] + pieces$origins[1L]

  vctrs::data_frame(
    time = trans$inverse(starts),
    piece = piece,
    # Clipped above, so this never reaches past its own row.
    last_piece = piece,
    start = rescale(pos),
    end = pmin(rescale(pos + (ends - starts)), 1)
  )
}

#' Expand instances onto every piece they cover
#'
#' A coarser layout level's instance is *placed* at the tile its first
#' piece is in, but covers every piece through its last; a fill needs one
#' rect per tile, so each piece becomes its own instance here, carrying the
#' instance's own time and extent. Instances already one piece long (`piece
#' == last_piece`) pass through untouched.
#' @param instances A granule's instance table, or `NULL`.
#' @returns The table with one row per piece covered, or `NULL` if there was
#'   nothing to place.
#' @noRd
calendar_covered_instances <- function(instances) {
  if (is.null(instances)) {
    return(NULL)
  }
  covers <- instances$last_piece - instances$piece + 1L
  if (all(covers == 1L)) {
    return(instances)
  }
  out <- vctrs::vec_rep_each(instances, covers)
  out$piece <- out$piece + sequence(covers) - 1L
  out$last_piece <- out$piece
  out
}

# theme elements --------------------------------------------------------

#' The calendar's granules, from finest to coarsest
#'
#' Named the same way throughout: as arguments of `coord_calendar()`, as
#' theme elements, and as entries of a granule instance table.
#' @noRd
calendar_granules <- c("cell", "row", "block", "pane", "col")

#' The theme element naming one part of one granule
#' @param granule One of `calendar_granules`.
#' @param part `"line"`, `"background"` or `"text"`.
#' @noRd
calendar_element_name <- function(granule, part) {
  paste("ggtime.calendar", granule, part, sep = ".")
}

#' Register the calendar's theme elements
#'
#' Called from `.onLoad()`. Every granule gets a rule (`line`), a fill
#' (`background`) and a label (`text`), each inheriting from the ordinary
#' panel element it specialises (`panel.grid`, `panel.background`, `text`),
#' which keeps ggplot2's ink/paper theming working.
#'
#' `line` defaults to a hairline within a row, the plain `panel.grid` rule
#' between rows, and a heavy rule at each block; `pane`/`col` are blank,
#' since they separate with a gap instead. `size`/`just` place each
#' granule's label in a different corner so several can be labelled at once.
#' `background` is blank for all five; a fill is only drawn where a theme
#' asks for one (see `calendar_granule_backgrounds()`).
#' @noRd
register_calendar_theme_elements <- function() {
  # Built here, not as a package-level constant, since these are ggplot2
  # objects that would otherwise freeze in at byte-compile time.
  rule <- function(linewidth) {
    ggplot2::element_line(
      linewidth = ggplot2::rel(linewidth),
      inherit.blank = TRUE
    )
  }
  label <- function(size, just) {
    ggplot2::element_text(
      size = ggplot2::rel(size),
      hjust = just[1],
      vjust = just[2],
      # Keeps a label off the rule it is justified against.
      margin = ggplot2::margin(2, 2, 2, 2),
      inherit.blank = TRUE
    )
  }
  blank <- ggplot2::element_blank()

  granules <- list(
    cell = list(line = rule(0.5), size = 1, just = c(1, 1)),
    row = list(line = NULL, size = 0.8, just = c(0, 0)),
    block = list(line = rule(2), size = 0.8, just = c(1, 0)),
    pane = list(line = blank, size = 0.8, just = c(0, 1)),
    col = list(line = blank, size = 0.8, just = c(0.5, 0))
  )

  parts <- list(
    line = list(class = "element_line", inherit = "panel.grid"),
    background = list(class = "element_rect", inherit = "panel.background"),
    text = list(class = "element_text", inherit = "text")
  )

  element_tree <- list()
  defaults <- list()
  for (granule in calendar_granules) {
    spec <- granules[[granule]]
    for (part in names(parts)) {
      element_tree[[calendar_element_name(granule, part)]] <- ggplot2::el_def(
        parts[[part]]$class,
        parts[[part]]$inherit
      )
    }
    # `NULL` registers nothing, leaving the granule to inherit `panel.grid`.
    if (!is.null(spec$line)) {
      defaults[[calendar_element_name(granule, "line")]] <- spec$line
    }
    defaults[[calendar_element_name(granule, "background")]] <- blank
    defaults[[calendar_element_name(granule, "text")]] <-
      label(spec$size, spec$just)
  }

  inject(ggplot2::register_theme_elements(
    !!!defaults,
    element_tree = element_tree
  ))
}

#' The resolved theme element for one part of one granule
#'
#' @param theme The plot's theme.
#' @param granule One of `calendar_granules`.
#' @param part `"line"`, `"background"` or `"text"`.
#' @returns The calculated element, or `NULL` if it is blank (i.e. nothing to
#'   draw).
#' @noRd
calendar_element <- function(theme, granule, part) {
  el <- ggplot2::calc_element(calendar_element_name(granule, part), theme)
  if (is.null(el) || inherits(el, "element_blank")) {
    return(NULL)
  }
  el
}

# granule backgrounds ---------------------------------------------------

#' Fill every instance of every granule a theme asks for
#'
#' Fills the same instances as the granule's labels
#' (`calendar_granule_table()`). `block`/`pane` are expanded to one instance
#' per row first (`calendar_covered_instances()`), since a fill covers the
#' whole group. Drawn coarsest granule first, so the more specific fill
#' wins where two overlap.
#' @param panel_params Panel params, set up by `CoordCalendar$panel_cuts()`.
#' @param ctx Render context, from `calendar_render_context()`.
#' @returns A list of grobs, one per granule with a fill to draw.
#' @noRd
calendar_granule_backgrounds <- function(panel_params, ctx) {
  grobs <- list()
  for (granule in rev(calendar_granules)) {
    el <- calendar_element(ctx$theme, granule, "background")
    if (is.null(el)) {
      next
    }
    instances <- calendar_drawn_instances(
      calendar_covered_instances(calendar_instances(panel_params, granule)),
      ctx
    )
    if (is.null(instances)) {
      next
    }
    grobs <- c(
      grobs,
      list(calendar_background_grob(el, instances, ctx, granule))
    )
  }
  grobs
}

#' Draw one granule's fills
#'
#' One vectorised `rectGrob()` for the whole granule. Positioned in the
#' panel's own coordinates, since each instance sits in a different tile
#' (see `calendar_transposition()`).
#' @param el The `element_rect` to draw them with.
#' @param instances The granule's instances, from `calendar_drawn_instances()`.
#' @param ctx Render context, from `calendar_render_context()`.
#' @param granule The granule being filled, used to name the grob as the rules
#'   and labels are named.
#' @noRd
calendar_background_grob <- function(el, instances, ctx, granule) {
  layout <- ctx$layout
  col <- instances$col
  row <- instances$row
  # Spans part of the row's window in the time direction, and the whole of
  # its tile in the other, as its label is justified (`calendar_label_grob()`).
  box <- ctx$transpose$span(
    along = layout$col$x[col],
    across = layout$row$y[row],
    along_extent = layout$col$width[col],
    across_extent = layout$row$height[row],
    along_at = instances$start,
    along_span = instances$end - instances$start
  )
  grob <- ggplot2::element_grob(
    el,
    x = unit(box$x, "npc"),
    y = unit(box$y, "npc"),
    width = unit(box$width, "npc"),
    height = unit(box$height, "npc"),
    just = c(0, 0)
  )
  grob$name <- calendar_element_name(granule, "background")
  grob
}

# gridlines -------------------------------------------------------------

#' Cutpoints spanning a time range at a granule, or a fallback
#'
#' `col`'s `fallback` is `time_range` itself (a single piece spanning the
#' whole range); `pane`/`block`/`cell` are optional decoration, so theirs is
#' `NULL` ("not drawn"). A granule that fails to *cut* (e.g. a `cell` too
#' fine for the axis's chronon) warns, naming `name` and the underlying
#' failure, and also returns `fallback`.
#' @param time_range A length-2 vector of the scale's own time type.
#' @param granule A duration already reduced to a granule, or `NULL`.
#' @param fallback What to return for a `NULL` granule, or one that fails to
#'   cut against `time_range`.
#' @param name The coord argument `granule` came from (`"cols"`, `"panes"`,
#'   `"blocks"`, `"cells"`), used only to name it in the warning.
#' @noRd
calendar_axis_cuts <- function(
  time_range,
  granule,
  fallback = NULL,
  name = "granule"
) {
  if (is.null(granule)) {
    return(fallback)
  }
  tryCatch(
    loop_cuts_by_duration(time_range, granule),
    error = function(e) {
      cli::cli_warn(
        c(
          "{.arg {name}} could not be cut against this time axis, so it has \\
           been dropped.",
          "x" = conditionMessage(e)
        ),
        call = NULL
      )
      fallback
    }
  )
}

#' The row grid every column is measured on
#'
#' One `row`-aligned grid spanning the whole axis, so every column agrees on
#' where a row starts. Rows themselves are cut short from it in
#' `calendar_pieces()` wherever a coarser boundary falls inside one.
#' @param col_cuts Column cuts in the scale's own time type, from
#'   `calendar_axis_cuts()`.
#' @param row The resolved `rows` granule, or `NULL` for a single row per
#'   column.
#' @returns The row grid in the scale's own time type, spanning every column.
#' @noRd
calendar_row_cuts <- function(col_cuts, row) {
  if (is.null(row)) {
    # No row cutting: each column is a single row, folded onto its own
    # start.
    return(col_cuts)
  }
  loop_cuts_by_duration(c(col_cuts[1], col_cuts[length(col_cuts)]), row)
}

#' The span of time any of the calendar's granules reaches
#'
#' The columns, closing with the row grid wherever that reaches past the
#' last of them. What `pane`/`block`/`cell` are cut over; see
#' `calendar_close()` for where the calendar actually closes.
#' @param col_cuts,row_cuts Column cuts and the row grid, in the scale's own
#'   time type.
#' @returns A length-2 vector of the scale's own time type.
#' @noRd
calendar_span <- function(col_cuts, row_cuts) {
  # `[`/`c()` preserve the time class, unlike `base::unique()`.
  ends <- c(col_cuts[length(col_cuts)], row_cuts[length(row_cuts)])
  c(col_cuts[1], ends[which.max(as.numeric(ends))])
}

#' Where the calendar closes
#'
#' A calendar's last row is a whole row, not one clipped to the data, but
#' carried only as far as the next boundary of any layout level, since a row
#' running past it would straddle it (see `calendar_pieces()`).
#' @param top_cuts Numeric cuts of the coarsest level (or the time range).
#' @param level_cuts Numeric cuts of every layout level, `NULL` for a level
#'   the calendar does not have.
#' @param has_top Is there a coarsest level? Without one, the last cut of
#'   `top_cuts` is the end of the data rather than a boundary of the
#'   calendar's own.
#' @returns The numeric time the calendar's last row ends at.
#' @noRd
calendar_close <- function(top_cuts, level_cuts = list(), has_top = TRUE) {
  end <- top_cuts[length(top_cuts)]
  cuts <- c(unlist(level_cuts, use.names = FALSE), if (has_top) top_cuts)
  tol <- time_tol(end, inject(cut_spacings(top_cuts, !!!level_cuts)))
  cuts <- cuts[cuts >= end - tol]
  # `min()` on an empty vector returns `Inf` with a warning, which would
  # close the calendar at infinity; falling back to `end` guards against
  # that.
  if (!length(cuts)) {
    return(end)
  }
  min(cuts)
}

#' Cell gridline positions, as fractions of one row's own window
#' @param row_window The window one row is drawn in, in the scale's own time
#'   type: the widest a row gets, which every row is drawn within.
#' @param cell A duration already reduced to a granule, or `NULL`.
#' @param trans The time scale's transformation, from `get_transformation()`.
#' @returns A numeric vector of positions strictly inside `(0, 1)`, or `NULL`
#'   if `cell` is `NULL`.
#' @noRd
calendar_cell_breaks <- function(row_window, cell, trans) {
  cuts <- calendar_axis_cuts(row_window, cell, name = "cells")
  if (is.null(cuts)) {
    return(NULL)
  }
  cuts_num <- as.numeric(trans$transform(cuts))
  window <- as.numeric(trans$transform(row_window))
  breaks <- (cuts_num - window[1]) / (window[2] - window[1])
  # Only boundaries *within* a row are cell boundaries; the window's own
  # edges belong to the coarser granule that cut it.
  breaks[breaks > NPC_TOL & breaks < 1 - NPC_TOL]
}

#' One cell's width, as a fraction of the tile it divides
#'
#' Cells that don't divide a tile evenly (`months` within a `year`, say) have
#' no one width to fix, and the panel has only one aspect ratio to give, so
#' the middle cell stands in for them all.
#'
#' The median rather than the mean: a tile a cell doesn't divide evenly closes
#' with a sliver of a cell (the week of a daylight saving change is an hour
#' longer than its seven days), and averaging that in would narrow every cell
#' to make room for it.
#' @param breaks Cell break fractions, from `calendar_cell_breaks()`.
#' @returns A number in `(0, 1]`; `1` when the tile holds a single cell, or
#'   none to divide it.
#' @noRd
calendar_cell_frac <- function(breaks) {
  if (is.null(breaks) || length(breaks) == 0L) {
    return(1)
  }
  widths <- diff(c(0, breaks, 1))
  sort(widths)[ceiling(length(widths) / 2)]
}

#' Pare the panel's own grid back to what a calendar can read
#'
#' A calendar tiles the panel's decoration into every cell, so its own grid
#' would otherwise be drawn dozens of times over. Both axes are dropped
#' outright: the time axis is ruled by `cell` boundaries instead
#' (`calendar_cell_grid()`), and the value axis by the rules between rows
#' (`calendar_add_rules()`).
#'
#' Each name is blanked in its own right, not just at `panel.grid`, so a
#' more specific theme element is overridden too; `panel.grid` itself is
#' left alone, since the calendar's own rules inherit from it.
#' @param theme The plot's theme.
#' @noRd
calendar_panel_grid_theme <- function(theme) {
  blank <- c(
    "panel.grid.minor",
    "panel.grid.minor.x",
    "panel.grid.minor.y",
    "panel.grid.major",
    "panel.grid.major.x",
    "panel.grid.major.y"
  )
  for (element in blank) {
    theme[[element]] <- ggplot2::element_blank()
  }
  theme
}

#' Thin gridlines at `cell` boundaries within one row's window
#'
#' Described once in a single tile's own `[0, 1]` space, for the caller to tile
#' into the row x column grid (see `tile_grob_in_grid()`), so it repeats into
#' every cell for free.
#' @param breaks Cell break fractions, from `calendar_cell_breaks()`.
#' @param ctx Render context, from `calendar_render_context()`; only `theme`
#'   and `transpose` are used.
#' @returns The rules for one tile, or `NULL` if there are none to draw.
#' @noRd
calendar_cell_grid <- function(breaks, ctx) {
  if (is.null(breaks) || length(breaks) == 0L) {
    return(NULL)
  }
  el <- calendar_element(ctx$theme, "cell", "line")
  if (is.null(el)) {
    return(NULL)
  }

  calendar_rule_grob(
    el,
    from = rep(0, length(breaks)),
    to = rep(1, length(breaks)),
    at = breaks,
    horizontal = FALSE,
    # The cell rules are drawn once in a single tile's own `[0, 1]` space and
    # tiled from there, so they transpose with the tile's interior rather than
    # with the grid of tiles.
    transpose = ctx$transpose$local,
    granule = "cell"
  )
}

#' Draw a set of parallel rules
#'
#' @param el The `element_line` to draw them with.
#' @param from,to,at The start, end and offset of each rule, all in npc and all
#'   the same length. A `horizontal` rule runs from `x = from` to `x = to` at
#'   `y = at`, and a vertical one the other way about.
#' @param horizontal Does the rule run along the panel's x axis, in the grid's
#'   own (unflipped) orientation?
#' @param transpose The mapping onto the physical axes: `ctx$transpose$point`
#'   for rules positioned in the panel's own grid geometry, or
#'   `ctx$transpose$local` for rules drawn inside a single tile (see
#'   `calendar_transposition()`).
#' @param granule The granule the rules belong to, used to name the grob as
#'   ggplot2 names the panel's own gridlines.
#' @noRd
calendar_rule_grob <- function(
  el,
  from,
  to,
  at,
  horizontal,
  transpose,
  granule
) {
  n <- length(at)
  along <- as.vector(rbind(from, to))
  across <- rep(at, each = 2L)
  args <- if (horizontal) {
    transpose(along, across)
  } else {
    transpose(across, along)
  }
  inject(ggplot2::element_grob(
    el,
    !!!args,
    id.lengths = rep(2L, n),
    name = calendar_element_name(granule, "line")
  ))
}

#' Add the rules separating rows and columns, and outlining blocks
#'
#' Drawn on top of the tiled background, since these rules describe the
#' grid as a whole. Each boundary between neighbouring tracks gets exactly
#' one rule, from the coarsest layout level separating them (see
#' `calendar_grid_geometry()`), drawn in the middle of the gap where there is
#' one. Row boundaries are drawn per column so they stop at column gaps.
#' Block outlines step through the grid on top of them.
#' @param grid The tiled background grob, from `tile_grob_in_grid()`.
#' @param panel_params Panel params, with the cuts and pieces set by
#'   `setup_panel_params()`.
#' @param ctx Render context, from `calendar_render_context()`.
#' @noRd
calendar_add_rules <- function(grid, panel_params, ctx) {
  grobs <- c(
    calendar_row_rules(ctx),
    calendar_col_rules(ctx),
    calendar_block_rules(panel_params, ctx)
  )
  if (length(grobs) == 0L) {
    return(grid)
  }
  inject(grobTree(grid, !!!grobs))
}

#' The rules between rows, one role at a time
#' @inheritParams calendar_add_rules
#' @returns A list of grobs, one per role that has anything to draw.
#' @noRd
calendar_row_rules <- function(ctx) {
  layout <- ctx$layout
  y <- layout$row$y
  height <- layout$row$height
  n_row <- length(y)
  n_col <- length(layout$col$x)
  if (n_row < 2L) {
    return(list())
  }
  boundary <- seq_len(n_row - 1L)
  # The role owning each boundary, the same in every column since every
  # column shares the grid's slots.
  owner <- matrix(
    ctx$geometry$across$owner,
    nrow = n_row - 1L,
    ncol = n_col
  )
  gap <- y[boundary] - (y[boundary + 1L] + height[boundary + 1L])
  at <- ifelse(
    gap > NPC_TOL,
    (y[boundary] + y[boundary + 1L] + height[boundary + 1L]) / 2,
    y[boundary]
  )

  grobs <- list()
  for (role in unique(as.vector(owner))) {
    el <- calendar_element(ctx$theme, role, "line")
    if (is.null(el)) {
      next
    }
    at_g <- which(owner == role, arr.ind = TRUE)
    grobs <- c(
      grobs,
      list(calendar_rule_grob(
        el,
        from = layout$col$x[at_g[, 2L]],
        to = (layout$col$x + layout$col$width)[at_g[, 2L]],
        at = at[at_g[, 1L]],
        horizontal = TRUE,
        transpose = ctx$transpose$point,
        granule = role
      ))
    )
  }
  grobs
}

#' The rules between columns
#'
#' Blank by default, since columns are separated by a gap rather than a
#' rule, but drawn in the middle of that gap when a theme asks for one.
#' @inheritParams calendar_add_rules
#' @returns A list holding the grob, or an empty list.
#' @noRd
calendar_col_rules <- function(ctx) {
  layout <- ctx$layout
  x <- layout$col$x
  width <- layout$col$width
  n_col <- length(x)
  if (n_col < 2L) {
    return(list())
  }
  el <- calendar_element(ctx$theme, "col", "line")
  if (is.null(el)) {
    return(list())
  }
  boundary <- seq_len(n_col - 1L)
  at <- (x[boundary] + width[boundary] + x[boundary + 1L]) / 2
  list(calendar_rule_grob(
    el,
    from = rep(0, length(at)),
    to = rep(1, length(at)),
    at = at,
    horizontal = FALSE,
    transpose = ctx$transpose$point,
    granule = "col"
  ))
}

#' The stepped rules outlining each block
#'
#' A block boundary at time `t`, a fraction `f` of the way through the tile
#' it falls in, is drawn as a staircase: along the edge shared with the
#' previous row from `f` onwards, across its own row at `f`, and along the
#' edge shared with the next row up to `f`. An edge is only drawn where the
#' neighbouring piece in time is the adjacent tile across it (same column,
#' no gap), and only over the part of the edge both pieces actually fill,
#' so a boundary falling at a layout boundary leaves no rule along empty
#' tile space.
#' @inheritParams calendar_add_rules
#' @returns A list holding the grob, or an empty list.
#' @noRd
calendar_block_rules <- function(panel_params, ctx) {
  el <- calendar_element(ctx$theme, "block", "line")
  if (is.null(el)) {
    return(list())
  }
  blocks <- calendar_instances(panel_params, "block")
  if (is.null(blocks) || !any(blocks$boundary)) {
    return(list())
  }
  pieces <- panel_params$pieces
  n_piece <- length(pieces$cuts) - 1L
  spans <- calendar_piece_spans(pieces, panel_params$granule_source$rescale)
  row <- ctx$tracks$row
  col <- ctx$tracks$col
  layout <- ctx$layout
  n_row <- length(layout$row$y)
  gap <- ctx$geometry$across$gap
  # Is piece `q` the tile directly before (`side = -1`) or after (`+1`)
  # piece `p` across the time axis, with nothing between them?
  adjacent <- function(p, q, side) {
    if (q < 1L || q > n_piece) {
      return(FALSE)
    }
    if (col[q] != col[p] || row[q] != row[p] + side) {
      return(FALSE)
    }
    b <- min(row[p], row[q])
    b >= 1L && b <= length(gap) && abs(gap[b]) < NPC_TOL
  }
  tol <- 1e-9
  # The edge nearer the previous row: the top of a tile, or its left side
  # once flipped (see `calendar_transposition()`).
  prev_side <- if (ctx$flipped) 0 else 1
  next_side <- 1 - prev_side

  paths <- list()
  for (i in which(blocks$boundary)) {
    p <- blocks$piece[i]
    if (is.na(row[p]) || row[p] > n_row || col[p] > length(layout$col$x)) {
      next
    }
    f <- blocks$start[i]
    # Each segment as along/across fractions of the tile, in order.
    segs <- list()
    if (adjacent(p, p - 1L, -1L)) {
      lo <- max(f, spans$from[p - 1L])
      hi <- min(spans$to[p], spans$to[p - 1L])
      if (hi > lo + tol) {
        segs <- c(segs, list(c(hi, prev_side, lo, prev_side)))
      }
    }
    if (f > spans$from[p] + tol) {
      segs <- c(segs, list(c(f, prev_side, f, next_side)))
    }
    if (adjacent(p, p + 1L, 1L)) {
      lo <- max(spans$from[p], spans$from[p + 1L])
      hi <- min(f, spans$to[p + 1L])
      if (hi > lo + tol) {
        segs <- c(segs, list(c(hi, next_side, lo, next_side)))
      }
    }
    if (length(segs) == 0L) {
      next
    }
    # Joined into one path where segments meet, so the corners are drawn
    # as corners rather than as two butted line ends.
    path <- matrix(segs[[1L]][1:2], ncol = 2L)
    for (s in segs) {
      if (max(abs(path[nrow(path), ] - s[1:2])) > tol) {
        paths <- c(paths, list(list(path = path, p = p)))
        path <- matrix(s[1:2], ncol = 2L)
      }
      path <- rbind(path, s[3:4])
    }
    paths <- c(paths, list(list(path = path, p = p)))
  }
  if (length(paths) == 0L) {
    return(list())
  }

  points <- lapply(paths, function(x) {
    p <- x$p
    ctx$transpose$at(
      along = layout$col$x[col[p]],
      across = layout$row$y[row[p]],
      along_extent = layout$col$width[col[p]],
      across_extent = layout$row$height[row[p]],
      along_at = x$path[, 1L],
      across_at = x$path[, 2L]
    )
  })
  grob <- ggplot2::element_grob(
    el,
    x = unlist(lapply(points, `[[`, "x")),
    y = unlist(lapply(points, `[[`, "y")),
    id.lengths = vapply(paths, function(x) nrow(x$path), integer(1))
  )
  grob$name <- calendar_element_name("block", "line")
  list(grob)
}

# labels ----------------------------------------------------------------

#' Label every granule instance the coord asks for
#' @param granule_instances The instance tables, from
#'   `calendar_granule_tables()`.
#' @param formats `self$label_formats` from the coord.
#' @inheritParams calendar_add_rules
#' @returns A list of grobs, one per granule with labels to draw.
#' @noRd
calendar_label_grobs <- function(granule_instances, formats, ctx) {
  grobs <- list()
  for (granule in calendar_granules) {
    label_format <- formats[[granule]]
    instances <- granule_instances[[granule]]
    if (is.null(label_format) || is.null(instances)) {
      next
    }
    el <- calendar_element(ctx$theme, granule, "text")
    if (is.null(el)) {
      next
    }
    # A block is labelled once, in its first segment.
    if (!is.null(instances$first)) {
      instances <- vctrs::vec_slice(instances, instances$first)
    }
    instances <- calendar_drawn_instances(instances, ctx)
    if (is.null(instances)) {
      next
    }
    grobs <- c(
      grobs,
      list(calendar_label_grob(el, instances, label_format, ctx, granule))
    )
  }
  grobs
}

#' Draw one granule's labels
#' @param el The `element_text` to draw them with.
#' @param instances The granule's instance table.
#' @param label_format The granule's entry in `self$label_formats`.
#' @inheritParams calendar_add_rules
#' @param granule The granule being labelled.
#' @noRd
calendar_label_grob <- function(el, instances, label_format, ctx, granule) {
  layout <- ctx$layout
  labels <- calendar_format_labels(instances$time, label_format, granule)
  hjust <- el@hjust %||% 0.5
  vjust <- el@vjust %||% 0.5
  margin <- el@margin %||% ggplot2::margin()

  col <- instances$col
  row <- instances$row
  # Justified within the instance's span along the time direction and
  # within the row across it (`calendar_row_spanning_instances()` gives
  # `block`/`pane` the whole row). Fractions are the same whether flipped or
  # not; only the tile they sit in moves (see `calendar_transposition()`).
  pos <- ctx$transpose$at(
    along = layout$col$x[col],
    across = layout$row$y[row],
    along_extent = layout$col$width[col],
    across_extent = layout$row$height[row],
    along_at = instances$start + hjust * (instances$end - instances$start),
    across_at = vjust
  )
  just <- ctx$transpose$just(hjust, vjust)
  margin <- ctx$transpose$margin(margin)
  # Pads the label away from the edge it's justified to.
  x <- unit(pos$x, "npc") +
    (1 - just$hjust) * margin[4] -
    just$hjust * margin[2]
  y <- unit(pos$y, "npc") +
    (1 - just$vjust) * margin[3] -
    just$vjust * margin[1]

  grob <- ggplot2::element_grob(
    el,
    label = labels,
    x = x,
    y = y,
    hjust = just$hjust,
    vjust = just$vjust
  )
  grob$name <- calendar_element_name(granule, "text")
  grob
}

#' Format the times of one granule's instances
#' @param time The instances' native times.
#' @param labels The granule's entry in `self$label_formats`: a mixtime format
#'   string, or a function of the times.
#' @param granule The granule being labelled, for the error message.
#' @noRd
calendar_format_labels <- function(
  time,
  labels,
  granule,
  call = caller_env()
) {
  arg <- paste0("label_", granule, "s")
  out <- try_fetch(
    if (is.function(labels)) {
      labels(time)
    } else {
      format(as_labelled_time(time), format = labels)
    },
    error = function(cnd) {
      cli::cli_abort(
        c(
          "Can't label the calendar's {.field {granule}} granule.",
          i = "{.arg {arg}} must format the times of a
               {.cls {class(time)[1]}} axis."
        ),
        parent = cnd,
        call = call
      )
    }
  )
  if (length(out) != vctrs::vec_size(time)) {
    cli::cli_abort(
      "{.arg {arg}} must give one label per {.field {granule}}.",
      call = call
    )
  }
  as.character(out)
}

#' Wrap a plain date or time so that a mixtime format string applies to it
#' @noRd
as_labelled_time <- function(x) {
  if (inherits(x, "Date")) {
    return(mixtime::date(x))
  }
  if (inherits(x, "POSIXt")) {
    return(mixtime::datetime(x))
  }
  x
}
