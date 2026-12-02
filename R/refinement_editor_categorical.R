.ir_categorical_edits <- c("add_restriction", "add_shrinkage", "add_monotonicity")

.ir_categorical_choices <- function(ref, variable) {
  if (!.is_single_string(variable)) return(character())
  group <- ref$base$data[[variable]]
  if (!is.factor(group) && !is.character(group)) return(character())
  fit <- ref$base$model
  terms <- stats::terms(fit)
  related <- attr(terms, "term.labels")
  related <- related[vapply(related, function(x) variable %in% all.vars(str2lang(x)),
                            logical(1))]
  main_effect <- identical(related, variable)
  restricted <- any(vapply(ref$steps, function(s) {
    identical(s$type, "restriction") && identical(s$variable, variable)
  }, logical(1)))
  if (!main_effect && !restricted) return(character())
  choices <- .ir_categorical_edits[1:2]
  ordered <- main_effect && is.factor(group) &&
    identical(fit$family$link, "log") && attr(terms, "intercept") == 1L &&
    identical(levels(group), fit$xlevels[[variable]]) &&
    !variable %in% all.vars(str2lang(ref$base$offset %||% "0")) &&
    tryCatch({
      suppressWarnings(.monotonicity_level_order(group, variable))
      TRUE
    }, error = function(e) FALSE)
  if (ordered) choices <- c(choices, "add_monotonicity")
  choices
}

.ir_restriction_vector <- function(x) {
  if (!is.data.frame(x)) return(x %||% numeric())
  stats::setNames(x[[2L]], as.character(x[[1L]]))
}

.ir_restriction_text <- function(values) {
  if (!length(values)) return("")
  numbers <- as.character(values)
  different <- as.numeric(numbers) != unname(values)
  numbers[different] <- .ir_number_text(values[different], NULL)
  paste(names(values), numbers, sep = " = ", collapse = "\n")
}

.ir_parse_restrictions <- function(value) {
  rows <- trimws(strsplit(value %||% "", "\n", fixed = TRUE)[[1L]])
  rows <- rows[nzchar(rows)]
  if (!length(rows)) stop("Enter at least one restriction.", call. = FALSE)
  parts <- regmatches(rows, regexec("^(.*)=(.*)$", rows))
  if (any(lengths(parts) != 3L)) {
    stop("Enter one level and value per line, for example: Retail = 1.10.",
         call. = FALSE)
  }
  levels <- trimws(vapply(parts, "[[", "", 2L))
  if (any(!nzchar(levels)) || anyDuplicated(levels)) {
    stop("Restriction levels must have non-empty, unique names.", call. = FALSE)
  }
  values <- trimws(vapply(parts, "[[", "", 3L))
  if (any(!nzchar(values))) stop("Enter a value for every restriction.", call. = FALSE)
  stats::setNames(vapply(seq_along(values), function(i) {
    .ir_number(values[[i]], paste0("Restriction for ", levels[[i]]))
  }, numeric(1)), levels)
}

.ir_categorical_args <- function(record, fields) {
  a <- record$args
  if (record$fun == "add_restriction") {
    original <- .ir_restriction_vector(a$restrictions)
    if (!length(original) || !identical(fields$restriction_values, .ir_restriction_text(original))) {
      values <- .ir_parse_restrictions(fields$restriction_values)
      a$restrictions <- if (is.data.frame(a$restrictions)) {
        stats::setNames(data.frame(level = names(values), value = unname(values),
                                  stringsAsFactors = FALSE), names(a$restrictions))
      } else values
    }
    a$restriction_type <- fields$restriction_type %||% a$restriction_type
    a$allow_new_levels <- fields$restriction_new_levels %||% a$allow_new_levels
  } else {
    weight <- fields$effect_weights
    if (!is.null(weight)) a$weights <- if (nzchar(weight)) weight else NULL
    if (record$fun == "add_shrinkage") {
      credibility <- fields$credibility
      if (is.character(credibility)) {
        credibility <- suppressWarnings(as.numeric(sub(",", ".", credibility, fixed = TRUE)))
      }
      if (!is.numeric(credibility) || length(credibility) != 1L ||
          !is.finite(credibility) || credibility < 0 || credibility > 1) {
        stop("Enter a credibility between 0 and 1.", call. = FALSE)
      }
      a$credibility <- as.numeric(credibility)
    } else {
      a$direction <- fields$monotone_direction %||% a$direction
      a$method <- fields$monotone_method %||% a$method
      name <- trimws(fields$monotone_output %||% a$output_variable %||% "")
      a["output_variable"] <- list(if (nzchar(name)) name)
    }
  }
  a
}

.ir_categorical_form <- function(record, data) {
  t <- shiny::tags
  a <- record$args
  if (record$fun == "add_restriction") {
    values <- .ir_restriction_vector(a$restrictions)
    group <- data[[.ir_variable(record)]]
    levels <- unique(c(levels(group) %||% sort(unique(group)), names(values)))
    types <- c("Fixed relativity" = "fixed")
    if (is.null(a$replaces) && !isTRUE(a$allow_new_risk_factors)) {
      types <- c(types, "Multiply current relativity" = "multiplier")
    }
    return(shiny::tagList(
      shiny::selectInput("restriction_type", "Restriction type", types, a$restriction_type),
      shiny::textAreaInput("restriction_values", "Level = value", .ir_restriction_text(values),
        rows = 4, placeholder = "Retail = 1.10"),
      if (length(levels)) t$details(class = "ir-disclosure",
        t$summary("Factor levels"), t$p(class = "ir-muted", paste(levels, collapse = ", "))),
      shiny::conditionalPanel("input.restriction_type === 'fixed'",
        shiny::checkboxInput("restriction_new_levels", "Allow new levels",
                             isTRUE(a$allow_new_levels)))
    ))
  }
  numeric <- names(data)[vapply(data, is.numeric, logical(1))]
  weight_columns <- setdiff(unique(c(numeric, a$weights)), "equal")
  if (record$fun == "add_shrinkage") {
    return(shiny::tagList(
      shiny::textInput("credibility", "Credibility", .ir_literal(a$credibility)),
      shiny::selectInput("effect_weights", "Weights",
        c("Automatic" = "", "Equal by level" = "equal", weight_columns),
        a$weights %||% "", selectize = FALSE)
    ))
  }
  shiny::tagList(
    shiny::selectInput("monotone_direction", "Direction",
      c("Increasing" = "increasing", "Decreasing" = "decreasing"), a$direction),
    shiny::selectInput("monotone_method", "Monotonicity method",
      c("Isotonic (adjust either way)" = "isotonic", "Only raise relativities" = "increase_only",
        "Only lower relativities" = "decrease_only"), a$method),
    shiny::conditionalPanel("input.monotone_method === 'isotonic'",
      shiny::selectInput("effect_weights", "Weights", c("Equal by level" = "", weight_columns),
                         a$weights %||% "", selectize = FALSE)),
    t$details(class = "ir-disclosure", t$summary("Output options"),
      shiny::textInput("monotone_output", "Output variable", a$output_variable %||% "",
                       placeholder = "Automatic"))
  )
}

.ir_restriction_comparison <- function(ref, step) {
  restriction <- ref$steps[[step]]
  before <- if (step == 1L) .make_exec_state(ref) else {
    preview_refinement(ref, upto = step - 1L)$state
  }
  variable <- restriction$coefficient_variable %||% restriction$model_term
  current <- if (!isTRUE(restriction$new_risk_factor)) {
    .current_refinement_coefficients(before, variable %||% restriction$variable)
  }
  adjusted <- if (identical(restriction$restriction_type, "multiplier")) {
    after <- .apply_refinement_step(before, restriction)
    .current_refinement_coefficients(after, variable)
  } else {
    values <- restriction$restrictions
    data.frame(level = as.character(values[[1L]]), relativity = values[[2L]])
  }
  for_plot <- function(values, label) {
    if (nrow(values)) transform(values, series = label)
  }
  data <- rbind(if (!is.null(current)) for_plot(current, "Current relativity"),
                for_plot(adjusted, "Restricted relativity"))
  data$level <- factor(data$level, levels = unique(data$level))
  data
}

.ir_factor_plot <- function(ref, step) {
  s <- ref$steps[[step]]
  if (!identical(s$type, "restriction")) return(ggplot2::autoplot(ref, step = step))

  pal <- .plot_palette_ir()
  ggplot2::ggplot(.ir_restriction_comparison(ref, step),
    ggplot2::aes(x = .data$level, y = .data$relativity, colour = .data$series)) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::scale_colour_manual(
      values = c("Current relativity" = pal$frequency, "Restricted relativity" = pal$risk_premium),
      name = NULL
    ) +
    ggplot2::labs(x = s$variable, y = "Relativity") +
    ggplot2::theme_minimal() +
    .plot_grid_theme_ir()
}
