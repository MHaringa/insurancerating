.ir_server_plot <- function(original, input, output, session, variable, current,
                            draft, staged, selected, status, report, preview, drag_increment) {
  safely <- function(expr) tryCatch(expr, error = identity)
  plot_variable <- shiny::reactive({
    if (is.null(draft())) variable() else .ir_variable(draft()$record)
  })
  bands <- shiny::reactive({
    v <- shiny::req(plot_variable())
    safely(.ir_glm_bands(original, v))
  })
  value <- function(x) if (!inherits(x, "error")) x
  exposure <- shiny::reactive({
    b <- value(bands())
    if (!is.null(b)) safely(.ir_exposure(original, plot_variable(), b))
  })
  ci <- shiny::reactive({
    b <- value(bands())
    if (isTRUE(layer_visibility()$ci) && !is.null(b)) {
      safely(.ir_glm_ci(original, plot_variable(), b))
    }
  })
  experience <- shiny::reactive({
    b <- value(bands())
    if (isTRUE(layer_visibility()$observed) && !is.null(b)) {
      safely(.ir_experience(original, plot_variable(), b))
    }
  })
  launch <- shiny::reactive(safely(.ir_smoothing_state(original, plot_variable())))
  fresh <- shiny::reactive({
    if (is.null(draft()) || is.null(staged())) return(FALSE)
    a <- safely(.ir_form_args(draft()$record, input))
    !inherits(a, "error") && .ir_same_args(a, staged()$args)
  })
  active <- shiny::reactive(if (fresh()) staged() else current())
  factor_step <- shiny::reactive({
    s <- if (is.null(draft())) selected() else draft()$record
    if (is.null(s) || isTRUE(s$removed) || !s$fun %in% .ir_categorical_edits ||
        !identical(.ir_variable(s), plot_variable())) return(NULL)
    pos <- match(s$id, .ir_ids(.ir_active(active()$records)))
    if (!is.na(pos)) pos else NULL
  })
  factor_plot <- shiny::reactive({
    step <- factor_step()
    if (!is.null(step)) safely(.ir_factor_plot(active()$ref, step))
  })
  working <- shiny::reactive({
    d <- draft()$record %||% selected()
    parent <- if (is.null(d)) NULL else {
      if (d$fun == "add_smoothing") d$id else d$parent
    }
    ref <- active()$ref
    pos <- match(parent %||% "", .ir_ids(.ir_active(active()$records)))
    safely(.ir_smoothing_state(ref, plot_variable(), if (!is.na(pos)) pos))
  })
  preferences <- shiny::reactiveVal(list())
  layer_options <- shiny::reactive({
    b <- value(bands())
    columns <- !is.null(b) && nrow(b) > 0L
    family <- tolower(original$base$model$family$family)
    observed <- family %in% c("poisson", "quasipoisson", "gamma") ||
      grepl("^tweedie($|[ (])", family)
    .ir_curve_layers(value(working()), value(launch()), columns && observed,
                     !is.null(value(exposure())),
                     columns && original$base$model$family$link == "log", fresh())
  })
  layer_visibility <- shiny::reactive({
    defaults <- lapply(layer_options(), "[[", "visible")
    saved <- preferences()[[plot_variable()]]
    for (id in intersect(names(saved), names(defaults))) defaults[[id]] <- saved[[id]]
    defaults
  })
  shiny::observeEvent(input$curve_layer, {
    id <- input$curve_layer
    visibility <- layer_visibility()
    if (!id %in% names(visibility)) return()
    saved <- preferences()
    variable <- plot_variable()
    saved[[variable]][[id]] <- !visibility[[id]]
    preferences(saved)
  })
  output$curve_legend <- shiny::renderUI({
    if (!is.null(factor_step())) return(NULL)
    options <- layer_options()
    visibility <- layer_visibility()
    t <- shiny::tags
    t$div(class = "ir-curve-legend", role = "group", "aria-label" = "Chart layers",
      lapply(names(options), function(id) {
        item <- options[[id]]
        t$button(type = "button", class = "ir-layer-toggle", "data-layer" = id,
          "aria-pressed" = tolower(as.character(visibility[[id]])),
          t$span(class = paste0("ir-layer-swatch ir-swatch-", item$type),
                 style = paste0("--ir-trace-colour:", item$colour), "aria-hidden" = "true"),
          item$label)
      }))
  })
  handles <- shiny::reactive({
    d <- draft()
    if (is.null(d)) return(NULL)
    safely(if (d$record$fun == "add_smoothing") {
      x <- .ir_numbers(input$breaks, "Tariff boundaries")
      i <- if (length(x) > 2L) seq.int(2L, length(x) - 1L) else integer()
      lapply(i, function(j) list(kind = "boundary", index = j, x = x[[j]],
                                 left = x[[j - 1L]], right = x[[j + 1L]]))
    } else if (d$record$fun == "edit_smoothing" && identical(input$mode, "explicit")) {
      xy <- .ir_points(input$points)
      lapply(seq_len(nrow(xy)), function(j) {
        list(kind = "point", index = j, x = xy[j, 1L], y = xy[j, 2L])
      })
    })
  })
  output$curve <- plotly::renderPlotly({
    v <- shiny::req(plot_variable())
    if (!is.null(factor_step())) {
      p <- factor_plot()
      if (inherits(p, "error")) return(NULL)
      p <- plotly::ggplotly(p + ggplot2::theme(legend.position = "bottom"))
      p <- plotly::layout(p, font = .ir_plot_font)
      return(htmlwidgets::onRender(p,
        "function(el) { window.irInstallHandles(el, { handles: [] }); }"))
    }
    w <- value(working())
    original_line <- value(launch())
    b <- value(bands())
    h <- value(handles())
    layers <- layer_visibility()
    if (is.null(w) && is.null(original_line) && (is.null(b) || !nrow(b)) && !length(h)) {
      table <- original$base$rating_factors
      table <- table[table$risk_factor == v, , drop = FALSE]
      p <- plotly::layout(
        plotly::add_markers(plotly::plot_ly(), x = as.character(table$level),
                            y = table$estimate, name = "Original GLM",
                            visible = if (isTRUE(layers$original)) TRUE else "legendonly",
                            marker = list(color = .smoothing_plot_colours_ir()$original)),
        font = .ir_plot_font,
        xaxis = list(title = v, type = "category"), yaxis = list(title = "Relativity"),
        margin = list(l = 66, r = 24, t = 18, b = 58), uirevision = v, showlegend = FALSE)
      return(htmlwidgets::onRender(p,
        "function(el) { window.irInstallHandles(el, { handles: [] }); }"))
    }
    .ir_plot(v, w$source_variable %||% input$source,
             glm_bands = b,
             launch = original_line$current_plot_line %||% original_line$current_line,
             current = w, handles = h, token = draft()$token, preview = fresh(),
             ci = value(ci()), experience = value(experience()),
             exposure = if (isTRUE(layers$exposure)) value(exposure()), layers = layers)
  })
  output$plot_status <- shiny::renderUI({
    if (!is.null(factor_step())) {
      p <- factor_plot()
      if (inherits(p, "error")) {
        return(shiny::tags$p(class = "ir-muted", conditionMessage(p)))
      }
      if (!is.null(staged()) && !fresh()) {
        return(shiny::tags$p(class = "ir-muted", "Inputs changed. Preview again to update the plot."))
      }
      return(NULL)
    }
    issues <- Filter(function(e) inherits(e, "error"),
                     list(working(), launch(), ci(), experience(), exposure()))
    text <- unique(vapply(issues, conditionMessage, ""))
    if (isTRUE(layer_visibility()$ci) && is.null(ci())) {
      text <- c(text, "Confidence intervals are not available for this GLM effect.")
    }
    if (isTRUE(layer_visibility()$observed) && is.null(experience())) {
      text <- c(text, "Observed relativities require a positive reference or average observed outcome.")
    }
    if (!is.null(staged()) && !fresh()) text <- c(text, "Inputs changed. Preview again to update the curve.")
    if (length(text)) shiny::tags$p(class = "ir-muted", paste(text, collapse = " "))
  })

  change_breaks <- function(x) {
    if (length(x) < 2L || any(!is.finite(x)) || anyDuplicated(x)) {
      stop("Enter at least two distinct, finite tariff breaks.", call. = FALSE)
    }
    x <- sort(x)
    value <- .ir_number_text(x, "\n")
    if (.is_single_string(input$source)) {
      preview(list(breaks = value))
    } else {
      staged(NULL)
    }
    shiny::updateTextAreaInput(session, "breaks", value = value)
  }
  change_points <- function(xy) {
    value <- .ir_point_text(xy[, 1L], xy[, 2L])
    shiny::updateTextAreaInput(session, "points", value = value)
    preview(list(points = value))
  }
  breaks <- function() .ir_numbers(input$breaks, "Tariff boundaries")
  shiny::observeEvent(input$use_sequence, report({
    shiny::req(draft()$record$fun == "add_smoothing")
    entry <- trimws(input$break_sequence %||% "")
    change_breaks(if (grepl("^seq[[:space:]]*\\(", entry)) .ir_parse_break_sequence(entry)
                  else .ir_numbers(entry, "Tariff breaks"))
  }))
  shiny::observeEvent(input$break_chip, report({
    d <- shiny::req(draft())
    e <- input$break_chip
    shiny::req(d$record$fun == "add_smoothing", identical(as.numeric(e$token), as.numeric(d$token)))
    x <- breaks()
    if (identical(e$kind, "add")) {
      value <- .ir_number(e$value, "Boundary")
      if (is.null(value)) stop("Enter a boundary value.", call. = FALSE)
      change_breaks(c(x, value))
    } else if (e$kind %in% c("edit", "remove")) {
      index <- match(.ir_number(e$previous, "Boundary"), x)
      if (length(index) != 1L || is.na(index)) return()
      if (e$kind == "remove") {
        change_breaks(x[-index])
      } else {
        value <- .ir_number(e$value, "Boundary")
        if (is.null(value)) stop("Enter a boundary value.", call. = FALSE)
        if (value == x[[index]]) return()
        x[[index]] <- value
        change_breaks(x)
      }
    }
  }))
  shiny::observeEvent(input$restore_breaks, report({
    shiny::req(draft())
    change_breaks(draft()$record$args$breaks)
  }))
  shiny::observeEvent(input$add_point, report({
    shiny::req(draft())
    xy <- .ir_points(input$points)
    x <- .ir_number(input$point_x, "Position")
    y <- .ir_number(input$point_y, "Relativity")
    if (is.null(x) || is.null(y) || x %in% xy[, 1L]) {
      stop("Enter a new position and a relativity.", call. = FALSE)
    }
    change_points(rbind(xy, c(x, y)))
  }))
  shiny::observeEvent(input$remove_point, report({
    shiny::req(draft())
    xy <- .ir_points(input$points)
    x <- .ir_number(input$point_x, "Position")
    if (is.null(x) || !x %in% xy[, 1L]) stop("Enter an existing position.", call. = FALSE)
    change_points(xy[xy[, 1L] != x, , drop = FALSE])
  }))
  shiny::observeEvent(input$plot_edit, report({
    d <- shiny::req(draft())
    e <- input$plot_edit
    if (!is.numeric(e$token) || !identical(as.numeric(d$token), as.numeric(e$token)) ||
        !is.numeric(e$x) ||
        length(e$x) != 1L || !is.finite(e$x) || !is.numeric(e$index) ||
        length(e$index) != 1L || !is.finite(e$index) ||
        e$index != floor(e$index)) return()
    i <- e$index
    if (identical(e$kind, "boundary") && d$record$fun == "add_smoothing") {
      x <- breaks()
      if (i <= 1L || i >= length(x)) return()
      if (e$x <= x[[i - 1L]] || e$x >= x[[i + 1L]]) {
        stop("The boundary must stay between its neighbours.", call. = FALSE)
      }
      snapped <- .ir_snap_break(e$x, x[[i - 1L]], x[[i + 1L]],
                                input$break_drag_increment %||% drag_increment())
      if (snapped != x[[i]]) {
        x[[i]] <- snapped
        change_breaks(x)
      }
    } else if (identical(e$kind, "point") && d$record$fun == "edit_smoothing" &&
               identical(input$mode, "explicit")) {
      xy <- .ir_points(input$points)
      if (i < 1L || i > nrow(xy) || !is.numeric(e$y) ||
          length(e$y) != 1L || !is.finite(e$y)) return()
      xy[i, ] <- c(e$x, e$y)
      change_points(xy)
    }
  }))
}

.ir_server_code <- function(initial, input, output, session, current) {
  script <- function(records, append = FALSE) {
    tryCatch(.ir_code(records, model = input$object_model %||% "model",
      data = input$object_data %||% "data", output = input$object_output %||% "refinement",
      initial = initial, append_only = append), error = function(e) {
      list(text = NULL, issues = conditionMessage(e))
    })
  }
  generated <- shiny::reactive(script(current()$records, isTRUE(input$append_only)))
  output$code <- shiny::renderText(generated()$text %||% "")
  output$original <- shiny::renderText(script(initial)$text %||% "")
  output$changes <- shiny::renderText(.ir_changes(current()$records, initial))
  output$script_status <- shiny::renderUI({
    issues <- generated()$issues
    if (length(issues)) shiny::tags$p(class = "ir-error", paste(issues, collapse = " "))
  })
  usable <- function() {
    script <- generated()
    if (length(script$issues)) {
      shiny::showNotification(paste(script$issues, collapse = " "), type = "error")
      return(NULL)
    }
    script$text
  }
  shiny::observeEvent(input$copy_code, {
    code <- usable()
    if (!is.null(code)) {
      shiny::updateTabsetPanel(session, "code_tab", selected = "generated")
      session$sendCustomMessage("ir-copy", code)
    }
  })
  shiny::observeEvent(input$copy_result, shiny::showNotification(input$copy_result))
  output$download <- shiny::downloadHandler("refinement.R", function(file) {
    code <- usable()
    if (is.null(code)) stop("The generated script is not reproducible.", call. = FALSE)
    writeLines(enc2utf8(code), file, useBytes = TRUE)
  }, contentType = "text/plain; charset=UTF-8")
}

.ir_refit_factor_names <- function(steps, variable) {
  mappings <- lapply(steps, function(s) {
    name <- source <- s$model_variable %||% s$variable
    display <- switch(s$type,
      smoothing = paste0(s$source_variable %||% s$x_org, "_smooth"),
      restriction = {
        source <- s$replaces %||% name
        if (identical(s$restriction_type, "multiplier")) s$coefficient_variable %||% name
        else names(s$restrictions)[2L]
      },
      shrinkage = name,
      rebasing = name,
      monotonicity = s$output_variable,
      relativities = {
        source <- s$source_model_variable %||% name
        name <- s$output_variable %||% s$display_risk_factor
        name
      })
    if (all(vapply(list(source, name, display), .is_single_string, logical(1)))) {
      list(source = source, factor = name, display = display)
    }
  })
  mappings <- Filter(Negate(is.null), mappings)

  # Resolve an original factor even when the selection is a derived tariff variable.
  before <- variable
  for (m in rev(mappings)) {
    if (before %in% c(m$factor, m$display)) before <- m$source
  }
  factor <- after <- before
  for (m in mappings) {
    if (m$source %in% c(factor, after)) {
      factor <- m$factor
      after <- m$display
    }
  }
  c(before = before, after = after)
}

.ir_refit_relativities <- function(original, refined, steps, variable) {
  factors <- .ir_refit_factor_names(steps, variable)
  levels <- function(table, factor, column) {
    keep <- which(table$risk_factor == factor & !is.na(table$level))
    data.frame(Level = as.character(table$level[keep]), Relativity = table[[column]][keep])
  }
  before <- levels(original, factors[["before"]], "estimate")
  after <- levels(refined, factors[["after"]], "relativity")
  paired <- if (nrow(before) && nrow(after) &&
      !anyDuplicated(before$Level) && !anyDuplicated(after$Level) &&
      setequal(before$Level, after$Level)) {
    data.frame(Level = before$Level, "Original GLM" = before$Relativity,
               "Refitted GLM" = after$Relativity[match(before$Level, after$Level)],
               check.names = FALSE)
  }
  list(before = before, after = after, paired = paired)
}

.ir_refit_portfolio <- function(audit) {
  results <- audit$portfolio
  measure <- if (identical(audit$scale, "per_exposure")) "Predicted rate per unit of exposure"
  else if (!is.null(audit$exposure)) "Average prediction (weighted by exposure)"
  else "Average prediction per record"
  data.frame(Measure = measure, "Original GLM" = results$before,
             "Refitted GLM" = results$after,
             Change = scales::percent(results$change_ratio, accuracy = .01),
             check.names = FALSE)
}

.ir_server_review <- function(input, output, original, current, variable, fitted, status, report) {
  t <- shiny::tags
  shiny::observeEvent(input$refit, report({
    ref <- current()$ref
    if (!length(ref$steps)) stop("Add a refinement step before refitting.", call. = FALSE)
    intercept_only <- !identical(input$refit_mode, "remaining")
    fit <- refit(ref, intercept_only = intercept_only)
    audit <- tryCatch(audit_refinement(fit, individual = TRUE), error = identity)
    table <- tryCatch(rating_table(fit, exposure = FALSE, estimate_name = "relativity",
                                  level_order = "model", reference_first = FALSE)$df,
                      error = identity)
    fitted(list(audit = audit, table = table, intercept_only = intercept_only))
    status("Refit complete.")
  }))
  output$refit_results <- shiny::renderUI({
    r <- fitted()
    if (is.null(r)) return(t$p(class = "ir-muted", "No refit for the saved steps yet."))
    shiny::tagList(
      t$p(class = "ir-muted", if (r$intercept_only) {
        "Only the intercept was re-estimated. All other effects stayed fixed."
      } else "The remaining free effects were re-estimated. Saved refinements stayed fixed."),
      t$section(class = "ir-refit-section", t$h2("Predictions on the same portfolio"),
        if (inherits(r$audit, "error")) t$p(class = "ir-error", conditionMessage(r$audit))
        else shiny::tableOutput("portfolio_impact")),
      t$section(class = "ir-refit-section", shiny::uiOutput("factor_comparison")),
      if (!inherits(r$audit, "error")) t$details(class = "ir-disclosure",
        t$summary("Individual prediction changes"),
        shiny::plotOutput("individual_impact", height = "320px")))
  })
  output$portfolio_impact <- shiny::renderTable({
    audit <- shiny::req(fitted())$audit
    shiny::req(!inherits(audit, "error"))
    .ir_refit_portfolio(audit)
  }, digits = 4, align = "lrrr")
  output$individual_impact <- shiny::renderPlot(ggplot2::autoplot(shiny::req(fitted())$audit))
  comparison <- shiny::reactive({
    r <- shiny::req(fitted())
    shiny::req(!inherits(r$table, "error"))
    .ir_refit_relativities(original$base$rating_factors, r$table, current()$ref$steps,
                          shiny::req(variable()))
  })
  output$factor_comparison <- shiny::renderUI({
    r <- shiny::req(fitted())
    content <- if (inherits(r$table, "error")) {
      t$p(class = "ir-error", conditionMessage(r$table))
    } else {
      levels <- comparison()
      if (!is.null(levels$paired)) {
        shiny::tableOutput("paired_relativities")
      } else {
        side <- function(title, data, id) {
          t$div(t$h3(title), if (nrow(data)) shiny::tableOutput(id) else {
            t$p(class = "ir-muted", "No level relativities for this factor.")
          })
        }
        shiny::tagList(
          if (nrow(levels$before) && nrow(levels$after)) {
            t$p(class = "ir-muted", "The models use different tariff levels.")
          },
          t$div(class = "ir-refit-levels",
            side("Original GLM", levels$before, "original_relativities"),
            side("Refitted GLM", levels$after, "refitted_relativities")))
      }
    }
    shiny::tagList(t$h2("Relativities: ", shiny::req(variable())), content)
  })
  output$paired_relativities <- shiny::renderTable(shiny::req(comparison()$paired),
                                                  digits = 4, align = "lrr")
  output$original_relativities <- shiny::renderTable(comparison()$before,
                                                    digits = 4, align = "lr")
  output$refitted_relativities <- shiny::renderTable(comparison()$after,
                                                    digits = 4, align = "lr")
}
