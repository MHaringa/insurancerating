.ir_numbers <- function(value, label) {
  value <- trimws(value %||% "")
  if (!nzchar(value)) return(numeric())
  fields <- strsplit(value, "[[:space:],;]+")[[1L]]
  result <- suppressWarnings(as.numeric(fields))
  if (any(!is.finite(result))) {
    stop(label, " must contain finite numbers, without thousands separators.", call. = FALSE)
  }
  result
}

.ir_number <- function(value, label) {
  result <- .ir_numbers(value, label)
  if (length(result) > 1L) stop(label, " must be a single number.", call. = FALSE)
  if (length(result)) result else NULL
}

.ir_snap_break <- function(x, left, right, increment = 1) {
  if (!is.numeric(increment) || length(increment) != 1L ||
      !is.finite(increment) || increment <= 0) {
    stop("Break drag increment must be one positive, finite number.", call. = FALSE)
  }
  # Use a zero-anchored grid, strictly inside the two neighbouring breaks.
  lower <- floor(left / increment) + 1
  upper <- ceiling(right / increment) - 1
  step_text <- format(increment, scientific = FALSE, trim = TRUE, digits = 15,
                      decimal.mark = ".")
  decimals <- sub("^[^.]*\\.?", "", step_text)
  at <- function(i) round(i * increment, nchar(decimals))
  if (is.finite(lower) && at(lower) <= left) lower <- lower + 1
  if (is.finite(upper) && at(upper) >= right) upper <- upper - 1
  if (is.finite(lower) && is.finite(upper) && lower <= upper) {
    result <- at(max(lower, min(upper, round(x / increment))))
    if (result > left && result < right) return(result)
  }
  stop("No boundary fits between its neighbours at this drag increment. ",
       "Use a smaller increment or enter the boundary directly.", call. = FALSE)
}

.ir_seq_breaks <- function(from, to, by = NULL, length.out = NULL) {
  scalar <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
  if (!scalar(from) || !scalar(to) || from >= to) {
    stop("Breaks need a start below the end.", call. = FALSE)
  }
  if (!is.null(by) && !is.null(length.out)) {
    stop("Use either 'by' or 'length.out', not both.", call. = FALSE)
  }
  if (is.null(length.out)) {
    by <- by %||% 1
    if (!scalar(by) || by <= 0) stop("'by' must be positive.", call. = FALSE)
    if ((to - from) / by >= 10001) {
      stop("Use at most 10,001 tariff breaks.", call. = FALSE)
    }
    return(seq(from, to, by = by))
  }
  if (!scalar(length.out) || length.out != floor(length.out) ||
      length.out < 2 || length.out > 10001) {
    stop("'length.out' must be a whole number between 2 and 10,001.", call. = FALSE)
  }
  seq(from, to, length.out = length.out)
}

.ir_parse_break_sequence <- function(value) {
  syntax <- "Enter seq(from, to, by = step) or seq(from, to, length.out = count) using numbers."
  value <- trimws(value %||% "")
  if (!nzchar(value)) stop(syntax, call. = FALSE)
  expr <- tryCatch(str2lang(value), error = function(e) NULL)
  if (!is.call(expr) || !identical(expr[[1L]], quote(seq))) stop(syntax, call. = FALSE)
  args <- as.list(expr)[-1L]
  tags <- names(args)
  named <- tags[nzchar(tags)]
  if (length(args) < 2L || length(args) > 4L || anyDuplicated(named) ||
      !all(named %in% c("from", "to", "by", "length.out"))) {
    stop(syntax, call. = FALSE)
  }
  # Read numeric literals only, including unary signs; never evaluate the input.
  numeric_literal <- function(x) {
    if (is.call(x) && length(x) == 2L && is.symbol(x[[1L]]) &&
        as.character(x[[1L]]) %in% c("+", "-")) {
      sign <- if (identical(x[[1L]], quote(`-`))) -1 else 1
      x <- x[[2L]]
    } else sign <- 1
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) {
      stop(syntax, call. = FALSE)
    }
    sign * x
  }
  values <- tryCatch(lapply(args, numeric_literal),
                     error = function(e) stop(syntax, call. = FALSE))
  slots <- setdiff(c("from", "to", "by", "length.out"), named)
  tags <- tags %||% rep("", length(values))
  tags[!nzchar(tags)] <- utils::head(slots, sum(!nzchar(tags)))
  names(values) <- tags
  if (!all(c("from", "to") %in% tags)) stop(syntax, call. = FALSE)
  do.call(.ir_seq_breaks, values)
}

.ir_number_text <- function(value, collapse = " ") {
  paste(sprintf("%.17g", value %||% numeric()), collapse = collapse)
}

.ir_points <- function(value) {
  lines <- strsplit(trimws(value %||% ""), "\n")[[1L]]
  lines <- lines[nzchar(trimws(lines))]
  values <- lapply(lines, .ir_numbers, label = "Control points")
  if (any(lengths(values) != 2L)) {
    stop("Enter one position and relativity per control-point row.", call. = FALSE)
  }
  xy <- matrix(as.numeric(unlist(values, use.names = FALSE)), ncol = 2L, byrow = TRUE)
  if (anyDuplicated(xy[, 1L])) {
    stop("Control-point positions must be unique.", call. = FALSE)
  }
  xy[order(xy[, 1L]), , drop = FALSE]
}

.ir_point_text <- function(x, y) {
  paste(sprintf("%.17g\t%.17g", x %||% numeric(), y %||% numeric()), collapse = "\n")
}

.ir_transition_input <- function(selected = NULL) {
  if (!.is_single_string(selected)) selected <- "inherit"
  common <- c("Inherit smoothing" = "inherit", "Linear" = "linear", "Step" = "step")
  advanced <- c("Smooth blend" = "spline", "Increasing" = "increasing",
    "Decreasing" = "decreasing", "Convex" = "convex", "Concave" = "concave",
    "Increasing, convex" = "increasing_convex", "Increasing, concave" = "increasing_concave",
    "Decreasing, convex" = "decreasing_convex", "Decreasing, concave" = "decreasing_concave")
  choices <- list("Common" = common, "Advanced" = advanced)
  if (!selected %in% c(common, advanced)) {
    # Keep an explicit legacy or equivalent choice intact when reopening a step.
    method <- .resolve_smoothing_method(selected)$method
    label <- if (method %in% c("poly", "gam")) "Smooth blend" else {
      names(advanced)[match(method, advanced)]
    }
    if (is.na(label)) label <- selected
    choices[["Saved transition"]] <- stats::setNames(selected, paste0(label, " (", selected, ")"))
  }
  shiny::selectizeInput("transition", "Transition", choices, selected = selected,
    options = list(render = I(
      "{option: window.irTransitionTooltip, item: window.irTransitionTooltip}"
    )))
}

.ir_form_args <- function(record, fields) {
  if (record$fun %in% .ir_categorical_edits) return(.ir_categorical_args(record, fields))
  read <- function(id, label) .ir_number(fields[[id]], label)
  args <- list(model_variable = record$args$model_variable)
  if (identical(record$fun, "add_smoothing")) {
    if (!.is_single_string(fields$source)) {
      stop("Select a numeric source variable.", call. = FALSE)
    }
    if (!.is_single_string(fields$method) || !fields$method %in% .allowed_smoothing_methods) {
      stop("Select a supported smoothing method.", call. = FALSE)
    }
    breaks <- .ir_numbers(fields$breaks, "Tariff boundaries")
    if (length(breaks) < 2L || is.unsorted(breaks, strictly = TRUE)) {
      stop("Enter at least two strictly increasing tariff boundaries.", call. = FALSE)
    }
    args <- c(args, list(source_variable = fields$source, breaks = breaks,
                         smoothing = fields$method))
    if (fields$method == "poly") args$degree <- read("degree", "Polynomial degree")
    else args$k <- read("basis", "Basis dimension")
    if (.is_single_string(fields$weights)) args$weights <- fields$weights
  } else {
    args$from <- read("from", "From")
    mode <- fields$mode %||% "explicit"
    if (mode != "slope") args$to <- read("to", "To")
    if (mode == "slope") {
      args$slope_adjustment <- read("slope", "Slope multiplier")
      if (is.null(args$slope_adjustment)) stop("Enter a slope multiplier.", call. = FALSE)
    } else if (mode == "relative") {
      args$adjustment <- read("adjustment", "Relativity multiplier")
      if (is.null(args$adjustment)) stop("Enter a relativity multiplier.", call. = FALSE)
      if (.is_single_string(fields$transition) && fields$transition != "inherit") {
        args$transition <- fields$transition
      }
    } else {
      args$from_value <- read("from_value", "Starting relativity")
      args$to_value <- read("to_value", "Ending relativity")
      xy <- .ir_points(fields$points)
      if (nrow(xy)) {
        args$control_positions <- xy[, 1L]
        args$control_values <- xy[, 2L]
      }
      if (isTRUE(fields$extrapolate)) args$allow_extrapolation <- TRUE
      args$extrapolation_step <- read("extrapolation_step", "Extrapolation interval")
    }
  }
  args
}

.ir_defaults <- function(variable, data, bands = NULL) {
  continuous <- names(data)[vapply(data, is.numeric, logical(1))]
  guess <- sub("(_cat|_band|_group|_class|_cut)$", "", variable)
  source <- intersect(c(guess, variable), continuous)[1L]
  if (is.na(source) && guess != variable) {
    candidates <- continuous[startsWith(continuous, paste0(guess, "_"))]
    if (length(candidates) == 1L) source <- candidates
  }
  bounds <- sort(unique(c(bands$start_, bands$end_)))
  if (length(bounds) < 2L && !is.na(source)) {
    limits <- suppressWarnings(range(data[[source]], finite = TRUE))
    if (all(is.finite(limits)) && diff(limits) > 0) bounds <- pretty(limits, n = 8L)
  }
  list(model_variable = variable, source_variable = if (!is.na(source)) source,
       breaks = bounds, smoothing = "spline")
}

.ir_form_ui <- function(record, data, token = NULL, drag_increment = 1) {
  if (record$fun %in% .ir_categorical_edits) return(.ir_categorical_form(record, data))
  a <- record$args
  number <- function(id, label, value = NULL) shiny::textInput(id, label, .ir_number_text(value))
  t <- shiny::tags
  grid <- function(id, columns) {
    t$div(class = "ir-edit-grid", "data-input" = id, "data-columns" = columns,
          "aria-label" = columns)
  }
  if (record$fun == "add_smoothing") {
    numeric <- names(data)[vapply(data, is.numeric, logical(1))]
    return(shiny::tagList(
      shiny::selectInput("source", "Numeric source variable",
                         c("Select a variable" = "", numeric), a$source_variable %||% ""),
      shiny::selectInput("method", "Smoothing method", .allowed_smoothing_methods,
                         a$smoothing %||% "spline"),
      t$details(class = "ir-disclosure", t$summary("Smoothing options"),
        shiny::conditionalPanel("input.method === 'poly'",
                                number("degree", "Polynomial degree", a$degree)),
        shiny::conditionalPanel("input.method !== 'poly'",
                                number("basis", "Basis dimension", a$k)),
        shiny::selectInput("weights", "Weights", c("Default" = "", numeric),
                           a$weights %||% ""),
        shiny::numericInput("break_drag_increment", "Break drag increment",
                            value = drag_increment, step = "any")),
      t$section(class = "ir-breaks", t$h3("Tariff breaks"),
        t$div(class = "ir-break-chips", "data-token" = token, role = "group",
              "aria-label" = "Tariff boundaries"),
        t$div(hidden = NA, shiny::textAreaInput("breaks", "Tariff boundaries",
          .ir_number_text(a$breaks, "\n"), rows = 1)),
        t$div(class = "ir-break-tools",
          t$details(class = "ir-disclosure", t$summary("Enter breaks"),
            shiny::textAreaInput("break_sequence", "Values or seq()",
                                 placeholder = "seq(18, 96, by = 6)", rows = 2),
            shiny::actionButton("use_sequence", "Replace breaks")),
          shiny::actionButton("restore_breaks", "Restore", icon = shiny::icon("rotate-left"),
                              class = "ir-quiet", title = "Restore the original breaks")))
    ))
  }
  mode <- if (!is.null(a$adjustment)) "relative" else if (!is.null(a$slope_adjustment) &&
    a$slope_adjustment != 1) "slope" else "explicit"
  shiny::tagList(
    shiny::selectInput("mode", "Edit type", c("Relative adjustment" = "relative",
                      "Slope adjustment" = "slope", "Control points and targets" = "explicit"),
                      mode),
    number("from", "From", a$from),
    shiny::conditionalPanel("input.mode !== 'slope'", number("to", "To", a$to)),
    shiny::conditionalPanel("input.mode === 'slope'",
                            number("slope", "Slope multiplier", a$slope_adjustment %||% 1.1)),
    shiny::conditionalPanel("input.mode === 'relative'",
      number("adjustment", "Relativity multiplier", a$adjustment %||% 1.05),
      .ir_transition_input(a$transition)),
    shiny::conditionalPanel("input.mode === 'explicit'",
      number("from_value", "Starting relativity", a$from_value),
      number("to_value", "Ending relativity", a$to_value),
      grid("points", "Position|Relativity"),
      t$details(class = "ir-disclosure", t$summary("Enter points as text"),
        shiny::textAreaInput("points", "Control points (position and relativity per row)",
          .ir_point_text(a$control_positions, a$control_values), rows = 4)),
      t$details(class = "ir-disclosure", t$summary("Add or remove a control point"),
        number("point_x", "Position"),
        number("point_y", "Relativity"),
        t$div(class = "ir-actions", shiny::actionButton("add_point", "Add"),
              shiny::actionButton("remove_point", "Remove"))),
      shiny::checkboxInput("extrapolate", "Allow extrapolation", isTRUE(a$allow_extrapolation)),
      shiny::conditionalPanel("input.extrapolate",
        number("extrapolation_step", "Extrapolation interval", a$extrapolation_step)))
  )
}
