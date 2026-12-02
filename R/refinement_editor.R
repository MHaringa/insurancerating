#' Edit a tariff refinement interactively
#'
#' Open a local Shiny application to refine a tariff and inspect proposed
#' changes. Create or edit smoothings, curve adjustments, restrictions,
#' shrinkage and monotonicity. Other steps remain visible with read-only
#' settings.
#'
#' @param refinement A rating refinement created by [prepare_refinement()].
#' @param launch.browser Whether Shiny should open the application in a browser.
#' @return A `rating_refinement` object. **Apply & close** returns the committed
#'   refinement; **Cancel** returns the original. Closing the browser without
#'   applying also returns the original when Shiny detects disconnection.
#' @details
#' Under **Add refinement**, choose a method for the selected risk factor.
#' Hover over a method for a short explanation.
#' **Smoothing** fits a new curve with [add_smoothing()] or opens **Edit
#' curve** to add an [edit_smoothing()] step to an existing curve. To revise
#' a saved smoothing step, select it under **Step history** and choose
#' **Curve settings** or **Edit curve step**. Under **Tariff breaks**, enter
#' individual boundaries or generate regular breaks with an expression such
#' as `seq(18, 96, by = 6)`.
#'
#' You can also choose a fixed relativity or a multiplier with
#' [add_restriction()], move relativities towards a common level with
#' [add_shrinkage()], or enforce an increasing or decreasing order with
#' [add_monotonicity()]. Enter one `level = value` pair per line for a
#' restriction. Monotonicity is available for ordered factors and factors
#' with numerical levels or intervals. Select a saved step in **Step history**
#' to revise it. Adding an entirely new risk factor or replacing a factor
#' with a different portfolio column is done in R.
#'
#' Preview a change before saving it to the working pipeline. **Step history**
#' is shown in the overview and hidden while a draft is open. Save or discard
#' the draft to return to the overview or open another step. **Remove**
#' takes the selected step out of the pipeline. For a step that existed
#' when the editor opened, **Restore original settings** resets a modified
#' step, and **Restore step** brings back a removed step with its original
#' settings. Editing a
#' step replaces it at its original position; adding an adjustment appends a
#' separate step. The editor checks whether later operations can still be
#' applied. A commit does not refit the GLM. In **Refit & compare**, fit the
#' saved steps and compare portfolio predictions and the selected factor's
#' relativities with the original GLM. The default recalibrates only the
#' intercept; the alternative re-estimates the remaining free effects.
#' Refinements stay fixed in both modes. Call [refit()] on the returned
#' refinement to obtain the fitted model in R.
#'
#' Copy or download a script that starts from the original fitted model and
#' portfolio and reproduces all committed steps. The app does not upload data
#' or assign objects in the R session. It requires the optional packages
#' shiny, bslib, plotly and htmlwidgets.
#' @seealso [add_smoothing()], [edit_smoothing()], [add_restriction()],
#'   [add_shrinkage()], [add_monotonicity()], [refit()], [audit_refinement()]
#' @examples
#' if (interactive()) {
#'   portfolio <- MTPL
#'   portfolio$age_band <- cut(portfolio$age_policyholder,
#'                             c(18, 29, 39, 49, 59, 69, 79, 95),
#'                             include.lowest = TRUE)
#'   portfolio$zip <- factor(portfolio$zip,
#'                           labels = paste("Zone", levels(portfolio$zip)))
#'   model <- glm(nclaims ~ age_band + zip + offset(log(exposure)),
#'                family = poisson(), data = portfolio)
#'
#'   # Start with six-year tariff bands; refine them in the editor.
#'   tariff_breaks <- seq(18, 96, by = 6)
#'   refinement <- prepare_refinement(model, data = portfolio) |>
#'     add_smoothing("age_band", "age_policyholder",
#'                   breaks = tariff_breaks, weights = "exposure")
#'   # Select age_band to edit the curve or zip to refine the postcode groups.
#'   refinement <- interactive_refinement(refinement)
#' }
#' @export
interactive_refinement <- function(refinement, launch.browser = TRUE) {
  .assert_refinement(refinement)
  .assert_single_logical(launch.browser, "launch.browser")
  optional <- c("shiny", "bslib", "plotly", "htmlwidgets")
  missing <- optional[!vapply(optional, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Install the optional package(s) for interactive_refinement(): ",
         paste(missing, collapse = ", "), ".", call. = FALSE)
  }
  app <- shiny::shinyApp(
    ui = .ir_ui(),
    server = function(input, output, session) {
      .ir_server(refinement, input, output, session, finish = shiny::stopApp)
    }
  )
  shiny::runApp(app, host = "127.0.0.1", launch.browser = launch.browser) %||% refinement
}

.ir_ui <- function() {
  t <- shiny::tags
  btn <- shiny::actionButton
  icon_button <- function(id, icon, label) {
    btn(id, NULL, icon = shiny::icon(icon), class = "ir-icon-button",
        title = label, "aria-label" = label)
  }
  bslib::page_fillable(
    title = "Insurancerating \u2014 Refinement Editor",
    padding = 0, gap = 0,
    theme = bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#26282d",
                           primary = "#292c32"),
    shiny::includeCSS(system.file("refinement-editor", "editor.css", package = "insurancerating")),
    shiny::includeScript(system.file("refinement-editor", "editor.js", package = "insurancerating")),
    t$header(class = "ir-header",
      t$div(t$span(class = "ir-product", "insurancerating"), t$h1("Refinement editor")),
      t$div(class = "ir-actions ir-header-actions",
        t$div(class = "ir-actions ir-history-tools",
          icon_button("undo", "rotate-left", "Undo"),
          icon_button("redo", "rotate-right", "Redo"),
          icon_button("reset", "arrow-rotate-left", "Reset session")),
        btn("cancel", "Cancel", class = "ir-quiet"),
        btn("apply", "Apply & close", class = "btn-primary"))
    ),
    bslib::layout_sidebar(
      border = FALSE, border_radius = FALSE, padding = 0,
      sidebar = bslib::sidebar(
        width = 342, open = "desktop", class = "ir-sidebar", padding = c("18px", "20px"),
        t$div(class = "ir-side-panel",
          shiny::selectInput("variable", "Risk factor", choices = NULL),
          shiny::uiOutput("refinement_methods"),
          shiny::uiOutput("step_form"),
          shiny::uiOutput("step_controls"),
          shiny::uiOutput("step_history"))
      ),
      t$main(class = "ir-workspace",
        t$div(role = "status", class = "ir-status", shiny::textOutput("status")),
        shiny::tabsetPanel(id = "workspace",
          shiny::tabPanel("Tariff curve", value = "curve",
            t$div(class = "ir-plot-toolbar", shiny::uiOutput("curve_header")),
            shiny::uiOutput("curve_legend"),
            plotly::plotlyOutput("curve", height = "auto"),
            shiny::uiOutput("plot_status")
          ),
          shiny::tabPanel("Refit & compare", value = "review",
            t$section(class = "ir-review",
              t$div(class = "ir-actions ir-refit-actions",
                shiny::selectInput("refit_mode", "Refit mode",
                  c("Recalibrate intercept only" = "intercept",
                    "Re-estimate remaining effects" = "remaining"),
                  selectize = FALSE),
                btn("refit", "Refit model", class = "btn-primary")),
              shiny::uiOutput("refit_results"))
          ),
          shiny::tabPanel("R script", value = "script",
            t$section(class = "ir-code",
              t$div(class = "ir-actions ir-export-actions",
                btn("copy_code", "Copy code", icon = shiny::icon("copy")),
                shiny::downloadButton("download", "Download R script", icon = shiny::icon("download"))),
              t$details(class = "ir-disclosure", t$summary("Export options"),
                t$div(class = "ir-names",
                  shiny::textInput("object_model", "Original fitted model", "model"),
                  shiny::textInput("object_data", "Original portfolio", "data"),
                  shiny::textInput("object_output", "Output refinement", "refinement")),
                shiny::checkboxInput("append_only", "Session additions only", FALSE)),
              shiny::uiOutput("script_status"),
              shiny::tabsetPanel(id = "code_tab",
                shiny::tabPanel("Generated", value = "generated", shiny::verbatimTextOutput("code")),
                shiny::tabPanel("Original", value = "original", shiny::verbatimTextOutput("original")),
                shiny::tabPanel("Changes", value = "changes", shiny::verbatimTextOutput("changes"))))
          )
        )
      )
    )
  )
}

.ir_editor_step_name <- function(s) {
  switch(s$fun, add_smoothing = "Smoothing", edit_smoothing = "Curve edit",
    add_restriction = "Restriction", add_relativities = "Relativities",
    add_monotonicity = "Monotonicity", add_shrinkage = "Shrinkage",
    add_rebasing = "Rebasing", s$fun)
}

.ir_history_list <- function(records, initial, selected) {
  t <- shiny::tags
  active <- .ir_ids(.ir_active(records))
  rows <- lapply(records, function(s) {
    status <- .ir_status(s, initial)
    position <- match(s$id, active)
    state <- switch(status, Unchanged = "Existing", Added = "New", status)
    t$li(t$button(type = "button", class = "ir-history-step", "data-step" = s$id,
      "aria-pressed" = tolower(as.character(identical(s$id, selected))),
      t$span(class = "ir-step-number", if (is.na(position)) "\u2013" else position),
      t$span(class = "ir-step-name", .ir_editor_step_name(s),
             if (nzchar(.ir_variable(s))) t$small(.ir_variable(s))),
      t$small(class = "ir-step-state", state)))
  })
  t$ol(class = "ir-step-list",
    t$li(t$button(type = "button", class = "ir-history-step", "data-step" = "",
      "aria-pressed" = tolower(as.character(!nzchar(selected))),
      t$span(class = "ir-step-number", "0"), t$span("Original model"))),
    rows)
}

.ir_selected <- function(records, id) {
  i <- match(id %||% "", .ir_ids(records))
  if (!is.na(i)) records[[i]] else NULL
}

.ir_server <- function(original, input, output, session, finish) {
  initial <- .ir_normalize(original)
  data <- original$base$data
  variables <- unique(c(as.character(original$base$rating_factors$risk_factor),
                        vapply(initial, .ir_variable, "")))
  variables <- setdiff(variables, c("", "(Intercept)"))
  vars <- intersect(variables, names(data))
  grouped <- vars[vapply(vars, function(v) nrow(.ir_glm_bands(original, v)) > 0L,
                         logical(1))]
  smoothing_variables <- vapply(Filter(function(s) s$fun == "add_smoothing", initial),
                                .ir_variable, "")
  start <- c(smoothing_variables, grouped, variables)[1L]
  if (is.na(start)) start <- character()
  history <- shiny::reactiveVal(.ir_history(initial, original))
  draft <- shiny::reactiveVal(NULL)
  staged <- shiny::reactiveVal(NULL)
  fitted <- shiny::reactiveVal(NULL)
  drag_increment <- shiny::reactiveVal(1)
  selection <- shiny::reactiveVal("")
  status <- shiny::reactiveVal("")
  next_id <- 0L
  closed <- FALSE
  current <- shiny::reactive(history()$current)
  shiny::observeEvent(input$break_drag_increment, {
    value <- input$break_drag_increment
    if (is.numeric(value) && length(value) == 1L && is.finite(value) && value > 0) {
      drag_increment(value)
    }
  })
  variable <- shiny::reactive(input$variable %||% start)
  selected <- shiny::reactive(.ir_selected(current()$records, selection()))
  smoothings <- shiny::reactive(Filter(function(s) {
    s$fun == "add_smoothing" && identical(.ir_variable(s), variable())
  }, .ir_active(current()$records)))
  categorical_methods <- shiny::reactive(.ir_categorical_choices(current()$ref, variable()))
  factor_actions <- shiny::reactive({
    v <- variable()
    choices <- categorical_methods()
    if (any(vapply(current()$ref$steps, function(s) {
      identical(s$type, "shrinkage") && identical(s$model_variable, v)
    }, logical(1)))) choices <- setdiff(choices, "add_shrinkage")
    choices
  })
  shiny::updateSelectInput(session, "variable", choices = variables, selected = start)
  finish_once <- function(result) {
    if (!closed) {
      closed <<- TRUE
      finish(result)
    }
  }
  session$onSessionEnded(function() finish_once(original))

  report <- function(expr) tryCatch(
    withCallingHandlers(expr, warning = function(w) {
      shiny::showNotification(conditionMessage(w), type = "warning")
      invokeRestart("muffleWarning")
    }),
    error = function(e) status(conditionMessage(e)))
  require_no_draft <- function() {
    if (!is.null(draft())) stop("Commit or discard the current draft first.", call. = FALSE)
  }
  clear <- function() {
    draft(NULL)
    staged(NULL)
  }
  change_history <- function(new_history, label, id = selection()) {
    if (!identical(history()$current$records, new_history$current$records)) fitted(NULL)
    history(new_history)
    selection(if (id %in% .ir_ids(new_history$current$records)) id else "")
    status(label)
  }
  record_change <- function(records, ref, id, label) {
    change_history(.ir_commit(history(), records, ref), label, id)
  }
  make_draft <- function(record, append = FALSE) {
    next_id <<- next_id + 1L
    shiny::updateTabsetPanel(session, "workspace", selected = "curve")
    if (!append) selection(record$id)
    draft(list(record = record, append = append, token = next_id))
    staged(NULL)
    status("")
  }
  shiny::observeEvent(input$variable, {
    if (!is.null(draft()) && !identical(.ir_variable(draft()$record), variable())) {
      shiny::updateSelectInput(session, "variable", selected = .ir_variable(draft()$record))
      status("Commit or discard the draft before switching risk factors.")
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$step, {
    if (!is.null(draft()) || !input$step %in% c("", .ir_ids(current()$records))) return()
    selection(input$step)
    s <- selected()
    if (!is.null(s) && .ir_variable(s) %in% variables) {
      shiny::updateSelectInput(session, "variable", selected = .ir_variable(s))
    }
  })
  shiny::observeEvent(input$new_smoothing, report({
    require_no_draft()
    v <- variable()
    bases <- smoothings()
    id <- paste0("editor_", next_id + 1L)
    if (!length(bases)) {
      .assert_smoothing_model_variable(original, v)
      if (!v %in% grouped) .assert_smoothing_interval_levels(original$base$model, v)
      make_draft(.ir_record(id, "add_smoothing",
                   .ir_defaults(v, data, .ir_glm_bands(original, v))), append = TRUE)
    } else {
      s <- selected()
      base <- if (!isTRUE(s$removed)) .ir_selected(bases, s$parent %||% s$id)
      if (is.null(base) && length(bases) != 1L) {
        stop("Select the smoothing step you want to adjust in Step history.", call. = FALSE)
      }
      base <- base %||% bases[[1L]]
      if (!is.null(base$problem)) stop(base$problem, call. = FALSE)
      bounds <- range(base$args$breaks)
      make_draft(.ir_record(id, "edit_smoothing",
        list(model_variable = v, from = bounds[1] + diff(bounds) / 4,
             to = bounds[2] - diff(bounds) / 4, adjustment = 1.05), parent = base$id),
        append = TRUE)
    }
  }))
  shiny::observeEvent(input$edit_step, report({
    require_no_draft()
    s <- selected()
    if (is.null(s) || s$removed || !s$fun %in% .ir_editable || !is.null(s$problem)) {
      stop("Select an active, editable refinement step.", call. = FALSE)
    }
    shiny::updateSelectInput(session, "variable", selected = .ir_variable(s))
    make_draft(s)
  }))
  for (operation in .ir_categorical_edits) local({
    fun <- operation
    shiny::observeEvent(input[[fun]], report({
      require_no_draft()
      if (!fun %in% factor_actions()) {
        stop("This operation is not available for the selected factor.", call. = FALSE)
      }
      args <- c(list(model_variable = variable()), switch(fun,
        add_restriction = list(restriction_type = "fixed", allow_new_levels = FALSE),
        add_shrinkage = list(credibility = 0.9),
        add_monotonicity = list(direction = "increasing", method = "isotonic")))
      make_draft(.ir_record(paste0("editor_", next_id + 1L), fun, args), append = TRUE)
    }))
  })
  output$refinement_methods <- shiny::renderUI({
    if (!is.null(draft())) return(NULL)
    t <- shiny::tags
    choices <- factor_actions()
    has_curve <- length(smoothings()) > 0L
    smoothing <- has_curve || variable() %in% grouped
    methods <- c(add_smoothing = "new_smoothing", stats::setNames(.ir_categorical_edits,
                                                                .ir_categorical_edits))
    descriptions <- c(
      add_smoothing = if (has_curve) "Adjust the existing curve in a new step."
                      else "Fit a smooth curve through the model relativities.",
      add_restriction = "Set a fixed relativity or multiply the current value for selected levels.",
      add_shrinkage = "Pull the level relativities closer together.",
      add_monotonicity = "Make ordered relativities non-decreasing or non-increasing."
    )
    unavailable <- c(add_smoothing = "Smoothing requires numeric intervals.",
                     add_restriction = "This factor does not support a restriction.",
                     add_shrinkage = "Select an existing shrinkage step in Step history to edit it.",
                     add_monotonicity = "Monotonicity requires an ordered or numeric factor.")
    if (!"add_shrinkage" %in% categorical_methods()) {
      unavailable[["add_shrinkage"]] <- "This factor does not support shrinkage."
    }
    t$section(class = "ir-setup", t$h2(id = "refinement_heading", "Add refinement"),
      t$p(class = "ir-muted", id = "refinement_hint", "Choose a refinement method"),
      t$div(class = "ir-method-grid", role = "group",
            "aria-labelledby" = "refinement_heading", "aria-describedby" = "refinement_hint",
        lapply(names(methods), function(fun) {
          available <- if (fun == "add_smoothing") smoothing else fun %in% choices
          help <- descriptions[[fun]]
          if (!available) help <- paste(help, unavailable[[fun]])
          t$div(title = if (!available) help, shiny::actionButton(
            methods[[fun]], .ir_editor_step_name(list(fun = fun)), class = "ir-accent",
            disabled = if (!available) TRUE,
            title = if (available) help, "aria-description" = help
          ))
        })))
  })
  output$curve_header <- shiny::renderUI({
    v <- shiny::req(variable())
    d <- draft()
    label <- if (is.null(d)) {
      s <- selected()
      if (length(smoothings()) || (!is.null(s) && !isTRUE(s$removed) &&
          s$fun %in% .ir_categorical_edits &&
          identical(.ir_variable(s), v))) "Working tariff" else "Original GLM"
    } else "Draft"
    shiny::tags$div(class = "ir-curve-heading",
      shiny::tags$h2(v), shiny::tags$span(class = "ir-state", label))
  })
  output$step_form <- shiny::renderUI({
    d <- shiny::req(draft())
    label <- if (d$record$fun == "add_smoothing") {
      if (d$append) "New smoothing" else "Curve settings"
    } else if (d$record$fun %in% .ir_categorical_edits) {
      .ir_editor_step_name(d$record)
    } else if (d$append) "Edit curve" else "Edit curve step"
    context <- if (d$append) "New step" else {
      position <- match(d$record$id, .ir_ids(.ir_active(current()$records)))
      paste("Editing step", position)
    }
    shiny::tags$section(class = "ir-draft",
                        shiny::actionButton("back_to_overview", "Back to overview",
                          icon = shiny::icon("arrow-left"), class = "ir-quiet ir-draft-back"),
                        shiny::tags$div(class = "ir-draft-heading", shiny::tags$h2(label),
                          shiny::tags$code(paste0(d$record$fun, "()"))),
                        shiny::tags$p(class = "ir-draft-context", context),
                        .ir_form_ui(d$record, data, d$token, shiny::isolate(drag_increment())))
  })
  output$step_controls <- shiny::renderUI({
    shiny::req(draft())
    shiny::tags$div(class = "ir-actions ir-form-actions",
      shiny::actionButton("preview", "Preview", class = "ir-accent"),
      shiny::actionButton("commit", "Save step", class = "btn-primary"),
      shiny::actionButton("discard", "Discard", class = "ir-quiet"))
  })
  output$history_actions <- shiny::renderUI({
    s <- selected()
    if (is.null(s) || !is.null(draft())) return(NULL)
    restore_label <- .ir_restore_label(s, initial)
    shiny::tags$div(class = "ir-actions",
      if (!s$removed && s$fun %in% .ir_editable && is.null(s$problem)) {
        if (s$fun == "edit_smoothing") {
          shiny::actionButton("edit_step", "Edit curve step", class = "ir-accent")
        } else if (s$fun == "add_smoothing") {
          shiny::actionButton("edit_step", "Curve settings", class = "ir-accent",
                              icon = shiny::icon("sliders"),
                              title = "Curve settings for add_smoothing()")
        } else {
          shiny::actionButton("edit_step", paste("Edit", tolower(.ir_editor_step_name(s))),
                              class = "ir-accent", icon = shiny::icon("pen"))
        }
      },
      if (!s$removed) shiny::actionButton("remove", "Remove"),
      if (!is.null(restore_label)) {
        shiny::actionButton("revert", restore_label)
      })
  })
  output$step_history <- shiny::renderUI({
    if (!is.null(draft())) return(NULL)
    shiny::tags$section(class = "ir-history", shiny::tags$h2("Step history"),
      shiny::uiOutput("history_list"),
      shiny::uiOutput("step_details"),
      shiny::uiOutput("history_actions"))
  })
  output$history_list <- shiny::renderUI(
    .ir_history_list(current()$records, initial, selection())
  )
  output$step_details <- shiny::renderUI({
    s <- selected()
    if (is.null(s)) return(shiny::tags$p(class = "ir-muted", "Original GLM and portfolio."))
    position <- match(s$id, .ir_ids(.ir_active(current()$records)))
    raw <- if (is.na(position)) s$raw else current()$ref$steps[[position]]
    description <- if (is.null(raw)) s$args$smoothing else .refinement_step_details(raw)
    mode <- if (!is.null(s$problem)) s$problem else {
      if (s$fun %in% .ir_editable) "Editable" else "Read-only"
    }
    if (length(description) && !is.na(description)) mode <- paste0(mode, ": ", description)
    shiny::tagList(shiny::tags$p(class = "ir-muted", mode),
      shiny::tags$details(shiny::tags$summary("Step arguments"),
        shiny::tags$pre(tryCatch(.ir_literal(s$args),
                                 error = function(e) "Arguments cannot be serialized."))))
  })

  form <- function(overrides = list()) {
    fields <- shiny::reactiveValuesToList(input)
    utils::modifyList(fields, overrides)
  }
  propose <- function(overrides = list()) {
    d <- shiny::req(draft())
    s <- d$record
    args <- .ir_form_args(s, form(overrides))
    if (!.ir_same_args(s$args, args)) s$args <- args
    candidate <- current()$records
    i <- if (d$append) length(candidate) + 1L else .ir_index(candidate, s$id)
    candidate[[i]] <- s
    ref <- .ir_rebuild(original, candidate, initial)
    if (s$fun == "add_restriction" && (d$append || !.ir_same_args(d$record$args, s$args))) {
      pos <- match(s$id, .ir_ids(.ir_active(candidate)))
      candidate[[i]]$raw <- ref$steps[[pos]]
    }
    list(records = candidate, ref = ref, args = s$args)
  }
  preview <- function(overrides = list()) {
    staged(NULL)
    value <- propose(overrides)
    staged(value)
    status("Preview only. Not saved.")
  }
  shiny::observeEvent(input$preview, report(preview()))
  shiny::observeEvent(input$commit, report({
    d <- shiny::req(draft())
    value <- propose()
    record_change(value$records, value$ref, d$record$id, "Step saved.")
    clear()
  }))
  discard_draft <- function() {
    clear()
    status("Draft discarded.")
  }
  shiny::observeEvent(input$discard, discard_draft())
  shiny::observeEvent(input$back_to_overview, {
    d <- shiny::req(draft())
    args <- tryCatch(.ir_form_args(d$record, input), error = function(e) NULL)
    blank_restriction <- d$append && d$record$fun == "add_restriction" &&
      !nzchar(trimws(input$restriction_values %||% "")) &&
      !isTRUE(input$restriction_new_levels) &&
      identical(input$restriction_type %||% "fixed", "fixed")
    if (blank_restriction || (!is.null(args) && .ir_same_args(d$record$args, args))) {
      clear()
      status("")
    } else {
      shiny::showModal(shiny::modalDialog(
        title = "Discard this draft?",
        "Unsaved changes to this step will be lost.",
        fade = FALSE,
        footer = shiny::tagList(shiny::modalButton("Keep editing"),
          shiny::actionButton("back_discard", "Discard draft", class = "btn-primary"))))
    }
  })
  shiny::observeEvent(input$back_discard, {
    shiny::removeModal()
    discard_draft()
  })
  for (operation in c("remove", "revert")) local({
    action <- operation
    shiny::observeEvent(input[[action]], report({
      require_no_draft()
      s <- selected()
      if (is.null(s)) stop("Select a refinement step first.", call. = FALSE)
      records <- current()$records
      if (action == "remove") {
        if (s$removed) return()
        records[[.ir_index(records, s$id)]]$removed <- TRUE
        label <- "Step removed."
      } else {
        if (is.null(.ir_restore_label(s, initial))) return()
        records <- .ir_revert(records, initial, s$id)
        label <- if (s$removed) "Step restored." else "Original settings restored."
      }
      record_change(records, .ir_rebuild(original, records, initial), s$id, label)
    }))
  })
  shiny::observeEvent(input$undo, report({
    require_no_draft()
    if (!length(history()$past)) status("Nothing to undo.") else {
      change_history(.ir_move(history()), "Last change undone.")
    }
  }))
  shiny::observeEvent(input$redo, report({
    require_no_draft()
    if (!length(history()$future)) status("Nothing to redo.") else {
      change_history(.ir_move(history(), undo = FALSE), "Change restored.")
    }
  }))
  shiny::observeEvent(input$reset, {
    shiny::showModal(shiny::modalDialog(
      title = "Reset refinement?",
      "Restore the original steps and discard any draft.",
      footer = shiny::tagList(shiny::modalButton("Keep changes"),
                             shiny::actionButton("reset_confirm", "Reset refinement"))))
  })
  shiny::observeEvent(input$reset_confirm, {
    shiny::removeModal()
    clear()
    record_change(initial, original, "", "Original refinement restored.")
  })
  shiny::observeEvent(input$cancel, finish_once(original))
  shiny::observeEvent(input$apply, report({
    require_no_draft()
    finish_once(current()$ref)
  }))
  output$status <- shiny::renderText(status())

  .ir_server_plot(original, input, output, session, variable, current, draft,
                  staged, selected, status, report, preview, drag_increment)
  .ir_server_code(initial, input, output, session, current)
  .ir_server_review(input, output, original, current, variable, fitted, status, report)
  invisible(list(current = current, draft = draft, staged = staged,
                 history = history, fitted = fitted, status = status))
}
