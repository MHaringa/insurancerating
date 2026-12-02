.ir_plot_font <- list(family = 'system-ui, -apple-system, "Segoe UI", sans-serif',
                       color = "#373940", size = 12)

.ir_curve_colours <- function() {
  c(.smoothing_plot_colours_ir()[c("original", "initial", "current")],
    list(tariff = "#AE6B42", launch = "#686D7D", exposure = "#A5B5C5",
         observed = .plot_palette_ir()$loss_ratio))
}

.ir_exposure <- function(ref, variable, bands) {
  if (!nrow(bands)) return(NULL)
  model <- ref$base$model
  terms <- stats::terms(model)
  offsets <- lapply(attr(terms, "offset"), function(i) {
    attr(terms, "variables")[[i + 1L]][[2L]]
  })
  call <- stats::getCall(model)
  if (!is.null(call[["offset"]])) offsets <- c(offsets, list(call[["offset"]]))
  column <- .calibration_exposure_column(
    stats::family(model)$link, offsets, call[["weights"]], stats::formula(model)[[2L]]
  )
  if (is.null(column)) return(NULL)
  values <- ref$base$data[[column]]
  group <- match(ref$base$data[[variable]], bands$level)
  if (!is.numeric(values) || !length(values) || any(!is.finite(values)) ||
      any(values < 0) || !any(!is.na(group))) return(NULL)
  keep <- !is.na(group)
  totals <- rowsum(values[keep], group[keep], reorder = FALSE)
  exposure <- as.numeric(totals[match(seq_len(nrow(bands)), rownames(totals)), 1L])
  if (!any(exposure > 0, na.rm = TRUE)) return(NULL)
  data.frame(x = bands$avg_, width = bands$end_ - bands$start_, exposure = exposure,
             level = bands$level)
}

.ir_curve_layers <- function(current, launch, overlay = FALSE, exposure = FALSE,
                             ci = overlay, preview = FALSE) {
  colours <- .ir_curve_colours()
  entry <- function(label, colour, type = "line", visible = TRUE) {
    list(label = label, colour = colour, type = type, visible = visible)
  }
  c(list(original = entry("Original GLM", colours$original)),
    if (!is.null(current)) list(
      initial = entry("Initial smoothing", colours$initial, "dash", isTRUE(current$has_edits)),
      current = entry(if (preview) "Preview smoothing" else "Current smoothing", colours$current),
      tariff = entry("Tariff classes", colours$tariff)
    ),
    if (!is.null(launch)) list(
      launch = entry("Smoothing at launch", colours$launch, "dot",
                     preview && !isTRUE(current$has_edits))
    ),
    if (ci) list(ci = entry("GLM confidence intervals", colours$original, "interval", FALSE)),
    if (overlay) list(observed = entry("Observed experience", colours$observed, "point", FALSE)),
    if (exposure) list(exposure = entry("Exposure", colours$exposure, "bar")))
}

.ir_smoothing_state <- function(ref, variable, parent = NULL) {
  bases <- which(vapply(ref$steps, function(s) {
    identical(s$type, "smoothing") && identical(s$variable, variable)
  }, logical(1)))
  if (!length(bases)) return(NULL)
  base <- parent %||% utils::tail(bases, 1L)
  if (!base %in% bases) return(NULL)
  id <- ref$steps[[base]]$id
  use <- which(vapply(ref$steps, function(s) {
    identical(s$type, "smoothing_edit") && identical(s$smoothing_step_id, id)
  }, logical(1)))
  upto <- max(c(base, use))
  state <- preview_refinement(ref, upto = upto, plot_smoothing = TRUE)$state
  result <- state$smoothing_states[[id]]
  if (!is.null(result)) result$has_edits <- length(use) > 0L || !is.null(ref$steps[[base]]$edit)
  result
}

.ir_glm_bands <- function(ref, variable) {
  rf <- ref$base$rating_factors
  bands <- suppressMessages(cut_borders_df(
    rf[as.character(rf$risk_factor) %in% variable, , drop = FALSE], "level"
  ))
  bands[is.finite(bands$start_) & is.finite(bands$end_), , drop = FALSE]
}

.ir_glm_ci <- function(ref, variable, bands) {
  model <- ref$base$model
  # Match the contrast to the plotted relativity before displaying its interval.
  if (model$family$link != "log" || !nrow(bands)) return(NULL)
  levels <- model$model[[variable]]
  if (is.null(levels) || !is.factor(levels)) return(NULL)
  mm <- stats::model.matrix(model)
  term <- match(variable, attr(stats::terms(model), "term.labels"))
  cols <- which(attr(mm, "assign") == term)
  rows <- match(bands$level, as.character(levels))
  beta <- stats::coef(model)[cols]
  if (anyNA(rows) || !length(beta) || anyNA(beta)) return(NULL)
  x <- mm[rows, cols, drop = FALSE]
  eta <- unname(drop(x %*% beta))
  if (!isTRUE(all.equal(exp(eta), as.numeric(bands$estimate), tolerance = 1e-6))) {
    return(NULL)
  }
  vc <- stats::vcov(model)[cols, cols, drop = FALSE]
  se <- sqrt(rowSums((x %*% vc) * x))
  keep <- is.finite(se) & se > 0
  data.frame(x = bands$avg_[keep], y = exp(eta[keep]),
             lower = exp(eta[keep] - 1.96 * se[keep]),
             upper = exp(eta[keep] + 1.96 * se[keep]))
}

.ir_experience <- function(ref, variable, bands) {
  if (!nrow(bands)) return(NULL)
  calibration <- calibration_analysis(ref$base$model, ref$base$data, by = variable)
  rows <- match(bands$level, as.character(calibration[[variable]]))
  exposure <- calibration$Exposure[rows]
  denom <- if (is.null(exposure)) calibration$N[rows] else exposure
  observed <- ifelse(denom > 0, calibration$Observed[rows] / denom, NA_real_)
  reference <- .rating_table_reference_level(ref$base$model, variable) %||% NA_character_
  baseline <- observed[match(reference, bands$level)]
  if (!is.finite(baseline) || baseline <= 0) {
    baseline <- mean(observed, na.rm = TRUE)
    reference <- "Mean of observed bands"
  }
  if (!is.finite(baseline) || baseline <= 0) return(NULL)
  label <- if (!is.null(exposure)) {
    "Observed per exposure"
  } else if (!is.null(ref$base$model$call$weights)) {
    "Weighted observed total per record"
  } else "Observed per record"
  out <- data.frame(x = bands$avg_, level = bands$level, weight = denom,
                    observed = observed, relativity = observed / baseline,
                    observed_label = label, reference = reference)
  out[is.finite(out$relativity), , drop = FALSE]
}

.ir_plot <- function(variable, source, glm_bands = NULL, launch = NULL,
                     current = NULL, handles = NULL,
                     token = NULL, preview = FALSE, ci = NULL, experience = NULL,
                     exposure = NULL, layers = NULL) {
  with_exposure <- !is.null(exposure) && nrow(exposure) > 0L
  with_observed <- !is.null(experience) && nrow(experience) > 0L
  colours <- .ir_curve_colours()
  if (is.null(layers)) {
    defaults <- .ir_curve_layers(current, launch, with_observed, with_exposure,
                                 !is.null(ci), preview)
    layers <- lapply(defaults, "[[", "visible")
    if (!is.null(ci)) layers$ci <- TRUE
    if (with_observed) layers$observed <- TRUE
  }
  visible <- function(id) if (isTRUE(layers[[id]])) TRUE else "legendonly"
  fig <- plotly::plot_ly()
  segment <- function(p, bands, y, label, colour, id) {
    if (is.null(bands) || !nrow(bands)) return(p)
    plotly::add_segments(p, x = bands$start_, xend = bands$end_,
      y = bands[[y]], yend = bands[[y]], name = label, legendgroup = id, uid = id,
      line = list(color = colour, width = 3), visible = visible(id),
      hovertemplate = "%{y:.5g}<extra>%{fullData.name}</extra>")
  }
  line <- function(p, data, name, colour, id, dash = "solid") {
    if (is.null(data) || !nrow(data)) return(p)
    if (!is.null(data$.side)) {
      # Start a new path only at duplicate coordinates representing a jump.
      at <- c(FALSE, diff(data[[1L]]) == 0 & diff(data$yhat) != 0)
      order <- unlist(lapply(seq_len(nrow(data)), function(i) {
        if (at[[i]]) c(NA_integer_, i) else i
      }))
      data <- data[order, , drop = FALSE]
    }
    plotly::add_lines(p, x = data[[1L]], y = data$yhat, name = name, uid = id,
      line = list(color = colour, width = 2.5, dash = dash), visible = visible(id),
      hovertemplate = "%{x:.6g}: %{y:.5g}<extra>%{fullData.name}</extra>")
  }
  if (with_exposure) {
    fig <- plotly::add_bars(fig, x = exposure$x, y = exposure$exposure, width = exposure$width,
      yaxis = "y2", text = exposure$level, uid = "exposure",
      marker = list(color = colours$exposure, line = list(color = "white", width = 1)),
      name = "Exposure", textposition = "none", opacity = .32,
      hovertemplate = "%{text}: %{y:,.2f}<extra>Exposure</extra>")
  }
  if (with_observed) {
    tooltip <- paste0(experience$level, "<br>", experience$observed_label, ": ",
                      format(signif(experience$observed, 4), trim = TRUE),
                      "<br>Reference: ", experience$reference)
    fig <- plotly::add_markers(fig, x = experience$x, y = experience$relativity,
      marker = list(color = colours$observed, size = 7), name = "Observed experience",
      uid = "observed", text = tooltip,
      hovertemplate = "%{text}<br>Observed relativity: %{y:.4g}<extra></extra>")
  }
  fig <- segment(fig, glm_bands, "estimate", "Original GLM", colours$original, "original")
  if (!is.null(ci) && nrow(ci)) {
    fig <- plotly::add_markers(fig, x = ci$x, y = ci$y, name = "GLM 95% Wald intervals",
      marker = list(color = colours$original, size = 4),
      uid = "ci",
      error_y = list(type = "data", symmetric = FALSE, array = ci$upper - ci$y,
                     arrayminus = ci$y - ci$lower, color = colours$original))
  }
  fig <- line(fig, current$initial_line, "Initial smoothing", colours$initial, "initial", "dash")
  fig <- line(fig, launch, "Smoothing at launch", colours$launch, "launch", "dot")
  fig <- line(fig, current$current_plot_line %||% current$current_line,
              if (preview) "Preview smoothing" else "Current smoothing",
              colours$current, "current")
  fig <- segment(fig, current$current_new, "yhat",
                 if (preview) "Preview tariff classes" else "Tariff classes",
                 colours$tariff, "tariff")
  boundary <- Filter(function(h) h$kind == "boundary", handles)
  if (length(boundary)) {
    y <- current$current_line$yhat %||% glm_bands$estimate %||% 1
    fig <- plotly::add_markers(fig, x = vapply(boundary, "[[", 0, "x"),
                              y = rep(stats::median(y), length(boundary)),
                              opacity = 0, showlegend = FALSE, hoverinfo = "skip")
  }
  title <- source %||% variable
  axes <- list()
  if (with_exposure) {
    peak <- max(exposure$exposure, na.rm = TRUE)
    ticks <- pretty(c(0, peak), n = 3L)
    ticks <- ticks[ticks >= 0 & ticks <= peak]
    if (length(ticks) < 2L) ticks <- c(0, peak)
    # Keep the bars within the lower quarter, without rescaling their values.
    axes$yaxis2 <- list(title = "Exposure", overlaying = "y", side = "right",
      range = c(0, 4 * peak), tickmode = "array", tickvals = ticks,
      fixedrange = TRUE, showgrid = FALSE, zeroline = FALSE, automargin = TRUE)
  }
  fig <- do.call(plotly::layout, c(list(fig,
    uirevision = variable,
    font = .ir_plot_font,
    xaxis = list(title = title, zeroline = FALSE, domain = c(0, 1), gridcolor = "#EFF0F2"),
    yaxis = list(title = "Relativity", zeroline = FALSE, gridcolor = "#EFF0F2"),
    hovermode = "closest", dragmode = "zoom", showlegend = FALSE,
    margin = list(l = 66, r = if (with_exposure) 65 else 24, t = 18, b = 58)), axes))
  fig <- plotly::config(fig, displaylogo = FALSE, showLink = FALSE,
                        modeBarButtonsToRemove = c("sendDataToCloud", "select2d", "lasso2d"))
  htmlwidgets::onRender(fig,
    "function(el, x, data) { window.irInstallHandles(el, data); }",
    data = list(handles = handles %||% list(), token = token,
                zoomKey = paste(variable, title)))
}
