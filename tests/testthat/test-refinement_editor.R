editor_fixture <- function() {
  portfolio <- expand.grid(age = 20:79, region = c("A", "B", "C"),
                           bonus = c("low", "medium", "high"))
  portfolio$age_band <- cut(portfolio$age, breaks = seq(20, 80, 10),
                            include.lowest = TRUE)
  portfolio$bonus <- ordered(portfolio$bonus, c("low", "medium", "high"))
  portfolio$exposure <- 1 + portfolio$age / 100
  portfolio$claims <- 2 + floor(portfolio$age / 15) +
    as.integer(portfolio$region) + as.integer(portfolio$bonus)
  model <- glm(claims ~ age_band + region + bonus + offset(log(exposure)),
               poisson(), data = portfolio)
  list(model = model, portfolio = portfolio,
       ref = prepare_refinement(model, data = portfolio))
}

editor_smoothing <- function(ref) {
  add_smoothing(ref, "age_band", "age", seq(20, 80, 10), smoothing = "spline", k = 4)
}

test_that("editor scripts reproduce a mixed refinement with cumulative edits", {
  fixture <- editor_fixture()
  original <- fixture$ref |>
    editor_smoothing() |>
    add_restriction(c(B = 1.15), model_variable = "region") |>
    edit_smoothing(step = 1, from = 31, to = 54, adjustment = 1.03,
                   transition = "linear") |>
    add_shrinkage("region", credibility = .8) |>
    edit_smoothing(step = 1, from = 48, slope_adjustment = 1.025) |>
    add_rebasing("region", weights = "exposure")
  initial <- .ir_normalize(original)
  expect_null(initial[[1]]$problem)
  expect_identical(initial[[3]]$parent, initial[[5]]$parent)
  expect_identical(.ir_rebuild(original, initial), original)
  expect_true(.ir_append_only(initial, initial))

  records <- initial
  records[[1]]$args$breaks <- c(20, 26, 40, 50, 60, 70, 80)
  rebuilt <- .ir_rebuild(original, records, initial)
  script <- .ir_code(records, "fitted", "portfolio", "result")
  expect_length(script$issues, 0)
  env <- list2env(list(fitted = fixture$model, portfolio = fixture$portfolio))
  eval(parse(text = script$text), env)
  expect_equal(env$result$steps, rebuilt$steps)
  expect_equal(predict(refit(env$result)), predict(refit(rebuilt)))
  expect_match(.ir_changes(records, initial), "Modified.*add_smoothing")
  expect_false(.ir_append_only(records, initial))

  records[[1]]$removed <- TRUE
  expect_error(.ir_rebuild(original, records, initial), "Step 2.*target smoothing")
  expect_identical(.ir_revert(records, initial, initial[[1]]$id)[[1]], initial[[1]])
})

test_that("removing earlier steps remaps the public step number without changing identity", {
  fixture <- editor_fixture()
  original <- fixture$ref |>
    add_restriction(c(B = 1.15), model_variable = "region") |>
    editor_smoothing() |>
    edit_smoothing(step = 2, from = 28, to = 54, adjustment = 1.03,
                   transition = "linear")
  initial <- records <- .ir_normalize(original)
  records[[1]]$removed <- TRUE
  rebuilt <- .ir_rebuild(original, records, initial)
  expect_equal(rebuilt$steps[[2]]$smoothing_step_index, 1)
  expect_identical(.ir_status(records[[1]], initial), "Removed")
  expect_identical(.ir_status(records[[3]], initial), "Unchanged")
  history <- .ir_commit(.ir_history(initial, original), records, rebuilt)
  undone <- .ir_move(history)
  expect_identical(undone$current$ref, original)
  expect_identical(.ir_move(undone, undo = FALSE)$current, history$current)
})

test_that("code generation preserves literal types and discloses opaque steps", {
  values <- list(3L, 1.1234567890123457, c("shop / cafe", NA_character_),
                 data.frame(x = factor(c("B", "A"))), Inf)
  expect_identical(eval(parse(text = .ir_literal(values))), values)
  expect_identical(.ir_literal(0.9), "0.9")
  exact <- 0.900000000000002
  expect_identical(eval(parse(text = .ir_literal(exact))), exact)
  expect_error(.ir_object_names("model()", "data", "ref"), "valid R")
  opaque <- .ir_record("legacy", "unknown", list(), problem = "Missing specification.")
  script <- .ir_code(list(opaque))
  expect_match(script$text, "INCOMPLETE")
  expect_length(parse(text = script$text), 1)
  expect_match(script$issues, "Missing specification")
})

test_that("a decimal comma in credibility gives the same exact value as a decimal point", {
  s <- .ir_record("id", "add_shrinkage", list(model_variable = "region", credibility = .9))
  for (input in list("0,9", "0.9", 0.9)) {
    args <- .ir_form_args(s, list(credibility = input))
    expect_identical(args$credibility, .9)
  }
  args <- .ir_form_args(s, list(credibility = "0,900000000000002"))
  expect_identical(args$credibility, 0.900000000000002)
  for (input in c("", "0,9,0", "1,1", "-0,1", "Inf")) {
    expect_error(.ir_form_args(s, list(credibility = input)), "Credibility|credibility")
  }
})

test_that("editable forms use exact values without evaluating R code", {
  s <- .ir_record("id", "add_smoothing", list(model_variable = "age_band"))
  a <- .ir_form_args(s, list(source = "age", method = "poly", degree = "2",
                             basis = "9", weights = "exposure", breaks = "20, 35, 80"))
  expect_equal(a$breaks, c(20, 35, 80))
  expect_equal(a$degree, 2)
  expect_null(a$k)
  expect_error(.ir_numbers("seq(1, 10)", "Boundaries"), "finite numbers")
  expect_error(.ir_form_args(s, list(source = "age", method = "poly", breaks = "30 20")),
               "strictly increasing")
  expect_equal(dim(.ir_points("")), c(0L, 2L))
  expect_equal(.ir_points("50 1.2\n40 1.1"), rbind(c(40, 1.1), c(50, 1.2)))
})

test_that("break sequences accept numeric literals only", {
  expect_equal(.ir_parse_break_sequence("seq(18, 96, by = 6)"), seq(18, 96, by = 6))
  expect_equal(.ir_parse_break_sequence("seq(-2, +2, 0.5)"), seq(-2, 2, by = .5))
  expect_equal(.ir_parse_break_sequence("seq(to = 1e5, from = 0, length.out = 6L)"),
               seq(0, 1e5, length.out = 6))
  expect_equal(.ir_parse_break_sequence("seq(18, 95, by = 6)"), seq(18, 95, by = 6))
  expect_error(.ir_parse_break_sequence("seq(1, 20000, by = 1)"), "at most")
  expect_error(.ir_parse_break_sequence("seq(1, 2, by = 0)"), "positive")
  expect_error(.ir_parse_break_sequence("seq(1, 2, by = .5, length.out = 4)"), "not both")
  expect_error(.ir_parse_break_sequence("seq(1, 2, length.out = 4.5)"), "whole number")
  expect_error(.ir_parse_break_sequence("seq(18, stop('must not evaluate'), by = 6)"),
               "using numbers")
  expect_error(.ir_parse_break_sequence("seq(1, 8, by = 2); stop('extra command')"),
               "using numbers")
  expect_error(.ir_parse_break_sequence("seq(1, 8, b = 2)"), "using numbers")
  expect_error(.ir_parse_break_sequence("seq(1, 8, by = 1, by = 2)"), "using numbers")
})

test_that("dragged boundaries snap to a legal grid without changing typed breaks", {
  expect_equal(.ir_snap_break(27.45, 18, 39), 27)
  expect_equal(.ir_snap_break(27.8, 18, 39), 28)
  expect_equal(.ir_snap_break(23.3, 23.2, 24.7), 24)
  expect_equal(.ir_snap_break(.329, .1, .6, .1), .3)
  expect_equal(.ir_snap_break(.26, .2, .5, .1), .3)
  expect_equal(.ir_snap_break(-.23, -.3, 0, .1), -.2)
  expect_equal(.ir_snap_break(12453, 10000, 15000, 1000), 12000)
  expect_error(.ir_snap_break(.15, .1, .2), "No boundary fits")
  expect_error(.ir_snap_break(.15, .1, .2, 0), "positive")
  expect_equal(.ir_numbers("18 27.45286 39", "Tariff breaks"), c(18, 27.45286, 39))
})

test_that("the editor builds its workspace and all three views", {
  for (package in c("shiny", "bslib", "plotly", "htmlwidgets")) skip_if_not_installed(package)
  page <- as.character(.ir_ui())
  expect_match(page, "Tariff curve", fixed = TRUE)
  expect_match(page, "Refit &amp; compare", fixed = TRUE)
  expect_match(page, "Recalibrate intercept only", fixed = TRUE)
  expect_match(page, "Re-estimate remaining effects", fixed = TRUE)
  expect_false(grepl("Premium change", page, fixed = TRUE))
  expect_match(page, 'data-value="script"', fixed = TRUE)
  expect_match(page, 'id="step_history"', fixed = TRUE)
})

test_that("the method picker keeps four choices and history only appears in the overview", {
  skip_if_not_installed("shiny")
  original <- editor_fixture()$ref
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  button_tags <- function(html) regmatches(html, gregexpr("<button[^>]*>[^\n]*</button>", html))[[1L]]
  shiny::testServer(server, {
    session$setInputs(variable = "age_band")
    expect_match(output$step_history$html, "Step history", fixed = TRUE)
    expect_match(output$history_list$html, "Original model", fixed = TRUE)
    methods <- output$refinement_methods$html
    expect_match(methods, "Choose a refinement method", fixed = TRUE)
    expect_match(methods, 'class="ir-method-grid"', fixed = TRUE)
    buttons <- button_tags(methods)
    expect_identical(gsub("<[^>]+>", "", buttons),
                     c("Smoothing", "Restriction", "Shrinkage", "Monotonicity"))
    expect_true(all(grepl("ir-accent", buttons, fixed = TRUE)))
    expect_false(any(grepl("disabled|btn-primary", buttons)))
    expect_true(all(grepl(' title="[^"]+"', buttons)))
    expect_match(buttons[[1]], "Fit a smooth curve", fixed = TRUE)
    session$setInputs(new_smoothing = 1)
    expect_null(output$refinement_methods$html)
    expect_null(output$step_history$html)
    expect_match(output$step_form$html, "New smoothing", fixed = TRUE)
    first <- editor$draft()
    session$setInputs(add_restriction = 1)
    expect_match(editor$status(), "Commit or discard")
    expect_identical(editor$draft(), first)
    session$setInputs(source = "age", method = "spline", basis = "4",
                      breaks = "20 30 40 50 60 70 80", commit = 1)
    expect_match(output$refinement_methods$html, "Add refinement")
    expect_match(output$refinement_methods$html, "Adjust the existing curve", fixed = TRUE)
    expect_match(output$step_history$html, "Step history", fixed = TRUE)
    expect_length(editor$current()$ref$steps, 1)
    session$setInputs(new_smoothing = 2)
    session$setInputs(step = "")
    expect_null(output$step_history$html)
    expect_identical(editor$draft()$record$fun, "edit_smoothing")
    session$setInputs(discard = 1)
    expect_match(output$refinement_methods$html, "Add refinement")
    expect_match(output$step_history$html, "Step history", fixed = TRUE)
    expect_match(output$history_list$html, 'data-step="editor_1" aria-pressed="true"',
                 fixed = TRUE)
    expect_length(editor$current()$ref$steps, 1)
    session$setInputs(variable = "region")
    disabled <- grep(" disabled", button_tags(output$refinement_methods$html), value = TRUE)
    expect_identical(sub('.* id="([^"]+)".*', "\\1", disabled),
                     c("new_smoothing", "add_monotonicity"))
    expect_match(output$refinement_methods$html,
                 '<div title="[^"]+ Monotonicity requires an ordered or numeric factor[.]"')
    session$setInputs(add_restriction = 2)
    expect_null(output$step_history$html)
    session$setInputs(restriction_values = "B = 1.10", commit = 2)
    expect_identical(vapply(editor$current()$ref$steps, "[[", "", "type"),
                     c("smoothing", "restriction"))
    expect_match(output$refinement_methods$html, "Add refinement")
    expect_match(output$step_history$html, "Step history", fixed = TRUE)
  })
})

test_that("history only offers restore for steps that existed when the editor opened", {
  skip_if_not_installed("shiny")
  original <- editor_fixture()$ref |>
    add_restriction(c(B = 1.1), model_variable = "region")
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    actions <- function() output$history_actions$html
    session$setInputs(variable = "region", step = "step_1")
    expect_match(actions(), "Remove")
    expect_false(grepl("Restore", actions()))
    session$setInputs(edit_step = 1)
    session$setInputs(restriction_values = "B = 1.2", commit = 1)
    expect_match(actions(), "Restore original settings", fixed = TRUE)
    expect_match(actions(), "Remove")
    session$setInputs(revert = 1)
    expect_identical(editor$current()$ref, original)
    expect_false(grepl("Restore", actions()))
    session$setInputs(remove = 1)
    expect_match(actions(), "Restore step", fixed = TRUE)
    expect_false(grepl('id="remove"', actions(), fixed = TRUE))
    expect_length(editor$current()$ref$steps, 0)
    session$setInputs(revert = 2)
    expect_identical(editor$current()$ref, original)

    session$setInputs(add_shrinkage = 1)
    session$setInputs(credibility = "0,9", commit = 2)
    expect_match(actions(), "Remove")
    expect_false(grepl("Restore", actions()))
    expect_identical(editor$current()$ref$steps[[2]]$credibility, .9)
    code <- .ir_code(editor$current()$records)$text
    expect_match(code, "credibility = 0.9\n", fixed = TRUE)
    session$setInputs(remove = 2)
    expect_false(grepl("Remove|Restore", actions()))
    expect_length(editor$current()$ref$steps, 1)
    session$setInputs(undo = 1)
    expect_length(editor$current()$ref$steps, 2)
  })
})

test_that("transition choices group related options and keep saved aliases", {
  skip_if_not_installed("shiny")
  menu <- as.character(.ir_transition_input())
  expect_match(menu, '<optgroup label="Common">', fixed = TRUE)
  expect_match(menu, '<option value="inherit" selected', fixed = TRUE)
  expect_match(menu, '<optgroup label="Advanced">', fixed = TRUE)
  expect_false(grepl('value="mpi"', menu, fixed = TRUE))
  expect_false(grepl('value="poly"', menu, fixed = TRUE))
  saved <- as.character(.ir_transition_input("mpi"))
  expect_match(saved, '<option value="mpi" selected', fixed = TRUE)
  expect_match(saved, "Increasing (mpi)", fixed = TRUE)
})

test_that("the editor uses the dense effective curve and original bands", {
  fixture <- editor_fixture()
  original <- editor_smoothing(fixture$ref)
  updated <- edit_smoothing(original, step = 1, from = 31, to = 54,
                            adjustment = 1.03, transition = "linear")
  initial <- .ir_smoothing_state(original, "age_band")
  current <- .ir_smoothing_state(updated, "age_band")
  expect_false(initial$has_edits)
  expect_true(current$has_edits)
  points <- match(initial$initial_line$age, current$initial_line$age)
  expect_false(anyNA(points))
  expect_equal(current$initial_line$yhat[points], initial$initial_line$yhat)
  expect_true(any(abs(current$current_plot_line$yhat[points] - initial$initial_line$yhat) >
                    .005))
  bands <- .ir_glm_bands(original, "age_band")
  expect_equal(nrow(bands), 6L)
  expect_gt(nrow(.ir_glm_ci(original, "age_band", bands)), 0L)
  expect_gt(sum(.ir_experience(original, "age_band", bands)$weight), 0)
  regular <- ggplot2::ggplot_build(autoplot(
    updated, step = 2L, show_initial_smoothing = TRUE
  ))$data
  curves <- utils::tail(regular, 1L)[[1L]]
  colours <- .smoothing_plot_colours_ir()
  expect_equal(regular[[1L]]$colour[[1L]], colours$original)
  expect_equal(regular[[2L]]$colour[[1L]], colours$tariff)
  expect_true(all(c(colours$initial, colours$current) %in% curves$colour))
  skip_if_not_installed("plotly")
  skip_if_not_installed("htmlwidgets")
  editor_plot <- function(state, preview = FALSE) {
    traces <- plotly::plotly_build(.ir_plot("age_band", "age", glm_bands = bands,
      current = state, preview = preview))$x$data
    stats::setNames(traces, vapply(traces, "[[", "", "uid"))
  }
  expect_identical(editor_plot(initial)$initial$visible, "legendonly")
  for (preview in c(TRUE, FALSE)) {
    plot <- editor_plot(current, preview)
    expect_true(plot$initial$visible)
    expect_equal(as.numeric(plot$initial$y), current$initial_line$yhat)
    expect_equal(plot$initial$line$color, colours$initial)
    expect_equal(plot$current$line$color, colours$current)
    expect_equal(plot$initial$line$dash, "dash")
    expect_equal(plot$current$line$dash, "solid")
    expect_equal(plot$original$line$color, colours$original)
    expect_equal(plot$tariff$line$color, .ir_curve_colours()$tariff)
  }
})

test_that("the right axis is only for exposure, with observed relativities on the left", {
  fixture <- editor_fixture()
  original <- editor_smoothing(fixture$ref)
  bands <- .ir_glm_bands(original, "age_band")
  exposure <- .ir_exposure(original, "age_band", bands)
  sums <- tapply(fixture$portfolio$exposure, fixture$portfolio$age_band, sum)
  expect_equal(exposure$exposure, unname(as.numeric(sums[exposure$level])))
  expect_equal(sum(exposure$exposure), sum(fixture$portfolio$exposure))
  observed <- .ir_experience(original, "age_band", bands)
  reference <- .rating_table_reference_level(fixture$model, "age_band")
  rate <- tapply(fixture$portfolio$claims, fixture$portfolio$age_band, sum) / sums
  expect_equal(observed$observed, as.numeric(rate[observed$level]))
  expect_equal(observed$relativity, as.numeric(rate[observed$level] / rate[[reference]]))
  expect_true(all(observed$reference == reference))
  no_offset <- glm(claims ~ age_band, poisson(), data = fixture$portfolio)
  without_exposure <- prepare_refinement(no_offset, data = fixture$portfolio)
  expect_null(.ir_exposure(without_exposure, "age_band",
                          .ir_glm_bands(without_exposure, "age_band")))
  expect_true(nrow(.ir_experience(without_exposure, "age_band",
                                 .ir_glm_bands(without_exposure, "age_band"))) > 0L)

  skip_if_not_installed("plotly")
  skip_if_not_installed("htmlwidgets")
  fig <- plotly::plotly_build(.ir_plot("age_band", "age", glm_bands = bands,
                                     exposure = exposure, experience = observed))$x
  traces <- stats::setNames(fig$data, vapply(fig$data, "[[", "", "uid"))
  expect_null(fig$layout$xaxis2)
  expect_null(fig$layout$yaxis3)
  expect_equal(fig$layout$yaxis2$overlaying, "y")
  expect_equal(fig$layout$yaxis2$side, "right")
  expect_equal(traces$exposure$yaxis, "y2")
  expect_equal(as.numeric(traces$exposure$y), exposure$exposure)
  expect_equal(traces$observed$yaxis %||% "y", "y")
  expect_equal(as.numeric(traces$observed$y), observed$relativity)
  ref <- plotly::plotly_build(.ir_plot("age_band", "age", glm_bands = bands,
                                     experience = observed))$x
  expect_null(ref$layout$yaxis2)
})

test_that("returning from a draft only discards changed values after confirmation", {
  skip_if_not_installed("shiny")
  original <- editor_smoothing(editor_fixture()$ref)
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "age_band", step = "step_1", edit_step = 1)
    expect_match(output$step_form$html, "Back to overview")
    session$setInputs(source = "age", method = "spline", basis = "4",
                      breaks = "20 30 40 50 60 70 80", back_to_overview = 1)
    expect_null(editor$draft())
    expect_match(output$refinement_methods$html, "Add refinement")
    session$setInputs(edit_step = 2)
    session$setInputs(breaks = "20 26 40 50 60 70 80", back_to_overview = 2)
    expect_false(is.null(editor$draft()))
    expect_identical(editor$current()$ref, original)
    session$setInputs(back_discard = 1)
    expect_null(editor$draft())
    expect_identical(editor$current()$ref, original)
  })
})

test_that("monotonicity and read-only sublevel specifications survive reconstruction", {
  fixture <- editor_fixture()
  data <- fixture$portfolio
  data$district <- ifelse(data$region == "A", ifelse(data$age < 50, "East", "West"),
                          as.character(data$region))
  base <- prepare_refinement(fixture$model, data)
  original <- base |>
    editor_smoothing() |>
    add_monotonicity("bonus", weights = "exposure") |>
    add_relativities("region", "district",
      relativities(split_level("A", new_levels = c(East = .95, West = 1.05))),
      exposure = "exposure", output_variable = "tariff_area")
  initial <- records <- .ir_normalize(original)
  records[[1L]]$args$breaks <- c(20, 28, 40, 50, 60, 70, 80)
  rebuilt <- .ir_rebuild(original, records, initial)
  env <- list2env(list(model = fixture$model, data = data))
  eval(parse(text = .ir_code(records)$text), env)
  expect_equal(env$refinement$steps, rebuilt$steps)
  expect_equal(rebuilt$steps[2:3], original$steps[2:3])
  expect_equal(predict(refit(env$refinement)), predict(refit(rebuilt)))
})

test_that("Shiny can create a smoothing for an empty refinement and rejects invalid changes", {
  skip_if_not_installed("shiny")
  original <- editor_fixture()$ref
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "age_band", new_smoothing = 1)
    expect_equal(editor$draft()$record$args$breaks, seq(20, 80, 10))
    expect_match(output$step_form$html, "Values or seq()", fixed = TRUE)
    session$setInputs(source = "age", method = "poly", degree = "2",
                      breaks = "20 40 30 80", commit = 1)
    expect_match(editor$status(), "strictly increasing")
    expect_identical(editor$current()$ref, original)
    session$setInputs(break_sequence = "seq(20, 80, by = 6)", use_sequence = 1)
    expect_equal(editor$staged()$ref$steps[[1]]$breaks, seq(20, 80, 6))
    session$setInputs(breaks = paste(seq(20, 80, 6), collapse = " "), commit = 2)
    expect_length(editor$current()$ref$steps, 1)
    expect_identical(editor$current()$ref$steps[[1]]$smoothing, "poly")
    session$setInputs(reset_confirm = 1)
    expect_identical(editor$current()$ref, original)
  })
})

test_that("chips and batch edits validate and reorder values before preview", {
  skip_if_not_installed("shiny")
  original <- editor_smoothing(editor_fixture()$ref)
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "age_band", step = "step_1")
    expect_match(output$history_list$html, "Existing")
    session$setInputs(curve_layer = "exposure")
    expect_match(output$curve_legend$html, 'data-layer="exposure" aria-pressed="false"',
                 fixed = TRUE)
    expect_identical(editor$current()$ref, original)
    session$setInputs(edit_step = 1)
    expect_null(output$step_history$html)
    expect_match(output$step_form$html, "Editing step 1", fixed = TRUE)
    session$setInputs(source = "age", method = "spline", basis = "4",
                      breaks = "20 30 40 50 60 70 80")
    session$setInputs(break_chip = list(kind = "edit", previous = "30", value = "55", token = 1))
    expect_equal(editor$staged()$ref$steps[[1]]$breaks, c(20, 40, 50, 55, 60, 70, 80))
    session$setInputs(break_chip = list(kind = "add", value = "40", token = 1))
    expect_match(editor$status(), "distinct")
    expect_identical(editor$current()$ref, original)
    session$setInputs(break_sequence = "80, 52, 31, 20", use_sequence = 1)
    expect_equal(editor$staged()$ref$steps[[1]]$breaks, c(20, 31, 52, 80))
  })
})

test_that("factor actions respect numeric bands and explicitly ordered factors", {
  ref <- editor_fixture()$ref
  expect_identical(.ir_categorical_choices(ref, "age_band"), .ir_categorical_edits)
  expect_identical(.ir_categorical_choices(ref, "bonus"), .ir_categorical_edits)
  expect_identical(.ir_categorical_choices(ref, "region"),
                   c("add_restriction", "add_shrinkage"))
  expect_length(.ir_categorical_choices(ref, "age"), 0L)
})

test_that("restriction input preserves labels and existing restriction columns", {
  expect_equal(.ir_parse_restrictions("Retail shop = 1.10\n(50,100] = 0.9\nA=B = 1"),
               c("Retail shop" = 1.1, "(50,100]" = 0.9, "A=B" = 1))
  expect_error(.ir_parse_restrictions("A = 1\nA = 2"), "unique")
  expect_error(.ir_parse_restrictions("A = sqrt(2)"), "finite numbers")
  expect_error(.ir_parse_restrictions("A ="), "value for every restriction")
  ref <- editor_fixture()$ref |>
    add_restriction(data.frame(region = "B", my_tariff = 1.4))
  s <- .ir_normalize(ref)[[1]]
  unchanged <- .ir_form_args(s, list(restriction_values = "B = 1.4"))
  expect_identical(unchanged, s$args)
  revised <- .ir_form_args(s, list(restriction_values = "B = 1.25"))
  expect_equal(revised$restrictions, data.frame(region = "B", my_tariff = 1.25))
})

test_that("the editor previews, saves, revises and exports factor adjustments", {
  skip_if_not_installed("shiny")
  fixture <- editor_fixture()
  original <- fixture$ref
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "region", add_restriction = 1)
    expect_match(output$step_form$html, "Fixed relativity")
    session$setInputs(restriction_type = "fixed", restriction_values = "B = 1.4",
                      restriction_new_levels = FALSE, preview = 1)
    fixed <- add_restriction(original, c(B = 1.4), model_variable = "region",
                             allow_new_levels = FALSE)
    expect_equal(editor$staged()$ref$steps, fixed$steps)
    expect_identical(editor$current()$ref, original)
    session$setInputs(commit = 1)
    expect_equal(editor$current()$ref$steps, fixed$steps)
    session$setInputs(add_restriction = 2)
    session$setInputs(restriction_values = "A = 1.05", preview = 2)
    expect_match(editor$status(), "Edit the earlier restriction")
    session$setInputs(restriction_type = "multiplier", restriction_values = "B = 1.1",
                      commit = 2)
    multiplied <- add_restriction(fixed, c(B = 1.1), model_variable = "region",
                                  allow_new_levels = FALSE, restriction_type = "multiplier")
    expect_equal(editor$current()$ref$steps, multiplied$steps)
    plot_data <- .ir_factor_plot(editor$current()$ref, 2)$data
    expect_equal(plot_data$relativity[plot_data$level == "B"], c(1.4, 1.4 * 1.1))

    session$setInputs(add_shrinkage = 1)
    session$setInputs(credibility = .75, effect_weights = "exposure", commit = 3)
    shrunk <- add_shrinkage(multiplied, "region", credibility = .75, weights = "exposure")
    expect_equal(editor$current()$ref$steps, shrunk$steps)
    session$setInputs(variable = "age_band", add_monotonicity = 1)
    session$setInputs(monotone_direction = "decreasing", monotone_method = "isotonic",
                      monotone_output = "ordered_age", effect_weights = "", preview = 3)
    monotone <- add_monotonicity(shrunk, "age_band", direction = "decreasing",
                                 output_variable = "ordered_age")
    expect_equal(editor$staged()$ref$steps, monotone$steps)
    expect_equal(editor$current()$ref$steps, shrunk$steps)
    session$setInputs(commit = 4)
    expect_equal(editor$current()$ref$steps, monotone$steps)
    expect_match(output$history_actions$html, "Edit monotonicity")

    records <- editor$current()$records
    session$setInputs(step = records[[3]]$id, variable = "region", edit_step = 1)
    expect_false(editor$draft()$append)
    session$setInputs(credibility = .65, effect_weights = "equal", commit = 5)
    updated <- editor$current()
    expect_identical(.ir_ids(updated$records), .ir_ids(records))
    expect_equal(updated$ref$steps[[3]]$credibility, .65)
    expect_equal(updated$ref$steps[[4]], monotone$steps[[4]])
    script <- .ir_code(updated$records, "fitted", "portfolio", "result")
    expect_length(script$issues, 0)
    env <- list2env(list(fitted = fixture$model, portfolio = fixture$portfolio))
    eval(parse(text = script$text), env)
    expect_equal(env$result$steps, updated$ref$steps)
    expect_equal(predict(refit(env$result)), predict(refit(updated$ref)))
  })
})

test_that("new fixed levels in the editor require explicit permission", {
  skip_if_not_installed("shiny")
  original <- editor_fixture()$ref
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "region", add_restriction = 1)
    session$setInputs(restriction_type = "fixed", restriction_values = "D = 1.25",
                      restriction_new_levels = FALSE, preview = 1)
    expect_null(editor$staged())
    expect_match(editor$status(), "not found in model variable `region`: D")
    session$setInputs(restriction_new_levels = TRUE, commit = 1)
    expect_identical(editor$current()$ref$steps[[1]]$new_levels, "D")
    expect_identical(editor$current()$records[[1]]$raw$new_levels, "D")
  })
})

test_that("refit compares the portfolio and matches the selected factor's tariff levels", {
  skip_if_not_installed("shiny")
  original <- editor_fixture()$ref |>
    add_smoothing("age_band", "age", c(20, 25, 40, 55, 80), k = 4) |>
    add_restriction(c(B = 1.12), model_variable = "region") |>
    add_monotonicity("bonus")
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session, finish = function(x) NULL)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "age_band")
    expect_match(output$refit_results$html, "No refit", fixed = TRUE)
    session$setInputs(refit_mode = "intercept", refit = 1)
    result <- editor$fitted()
    expect_true(result$intercept_only)
    expect_s3_class(result$audit, "refinement_audit")
    expect_match(output$refit_results$html, "Predictions on the same portfolio", fixed = TRUE)
    expect_match(output$portfolio_impact, "Predicted rate per unit of exposure", fixed = TRUE)
    summary <- .ir_refit_portfolio(result$audit)
    expect_equal(summary[["Original GLM"]], result$audit$portfolio$before)
    expect_equal(summary[["Refitted GLM"]], result$audit$portfolio$after)
    expect_match(output$factor_comparison$html, "different tariff levels", fixed = TRUE)
    expect_match(output$original_relativities, "[20,30]", fixed = TRUE)
    expect_match(output$original_relativities, "(30,40]", fixed = TRUE)
    expect_match(output$refitted_relativities, "(25,40]", fixed = TRUE)
    session$setInputs(variable = "region")
    expect_match(output$factor_comparison$html, 'id="paired_relativities"', fixed = TRUE)
    expect_match(output$paired_relativities, "1.1200", fixed = TRUE)
    expect_identical(editor$fitted(), result)
    session$setInputs(variable = "bonus", refit_mode = "remaining", refit = 2)
    expect_false(editor$fitted()$intercept_only)
    expect_match(output$refit_results$html, "free effects were re-estimated", fixed = TRUE)
    expect_match(output$paired_relativities, "medium", fixed = TRUE)
  })
})

test_that("Shiny preview is separate from commits, undo and apply", {
  skip_if_not_installed("shiny")
  fixture <- editor_fixture()
  original <- editor_smoothing(fixture$ref)
  returned <- NULL
  server <- function(input, output, session) {
    editor <- .ir_server(original, input, output, session,
                         finish = function(x) returned <<- x)
  }
  shiny::testServer(server, {
    session$setInputs(variable = "age_band")
    expect_match(output$refinement_methods$html, "Add refinement", fixed = TRUE)
    expect_match(output$history_list$html, 'class="ir-step-name">[[:space:]]*Smoothing[[:space:]]*<')
    session$setInputs(step = "step_1")
    expect_match(output$history_actions$html, "Curve settings", fixed = TRUE)
    expect_match(output$history_actions$html, "fa-sliders", fixed = TRUE)
    session$setInputs(edit_step = 1)
    expect_match(output$step_form$html, "<h2>Curve settings</h2>", fixed = TRUE)
    expect_match(output$step_form$html, "Tariff breaks")
    expect_identical(editor$draft()$record$fun, "add_smoothing")
    expect_match(output$step_details$html, "Editable")
    session$setInputs(source = "age", method = "spline", basis = "4",
                      breaks = "20 30 40 50 60 70 80", preview = 1)
    expect_identical(editor$current()$ref, original)
    expect_false(is.null(editor$staged()))
    expect_identical(editor$staged()$ref, original)
    session$setInputs(plot_edit = list(token = 1L, kind = "boundary", index = 2L, x = 27.8))
    expect_equal(editor$staged()$ref$steps[[1]]$breaks[2], 28)
    session$setInputs(break_drag_increment = .25,
                      plot_edit = list(token = 1L, kind = "boundary", index = 2L, x = 28.19))
    expect_equal(editor$staged()$ref$steps[[1]]$breaks[2], 28.25)
    session$setInputs(breaks = "20 28 40 50 60 70 80", commit = 1)
    expect_equal(editor$current()$ref$steps[[1]]$breaks[2], 28)
    expect_length(editor$current()$ref$steps, 1)
    session$setInputs(undo = 1)
    expect_identical(editor$current()$ref, original)
    session$setInputs(redo = 1)
    session$setInputs(new_smoothing = 1)
    expect_null(output$refinement_methods$html)
    expect_null(output$step_history$html)
    expect_match(output$step_form$html, "New step", fixed = TRUE)
    expect_match(output$step_form$html, "edit_smoothing()", fixed = TRUE)
    expect_identical(editor$draft()$record$fun, "edit_smoothing")
    expect_true(editor$draft()$append)
    session$setInputs(mode = "relative", adjustment = "1.02", from = "30", to = "70",
                      transition = "linear", preview = 2)
    expect_identical(editor$staged()$ref$steps[[2]]$edit$transition, "linear")
    session$setInputs(transition = "inherit", preview = 3)
    expect_null(editor$staged()$ref$steps[[2]]$edit$transition)
    expect_false(grepl("transition =", .ir_code(editor$staged()$records)$text, fixed = TRUE))
    session$setInputs(mode = "slope", slope = "1.03", from = "50", commit = 2)
    expect_length(editor$current()$ref$steps, 2)
    expect_identical(editor$current()$ref$steps[[2]]$edit$mode, "slope")
    expect_match(output$refinement_methods$html, "Add refinement", fixed = TRUE)
    expect_match(output$history_list$html,
                 paste0('data-step="', editor$current()$records[[2]]$id, '" aria-pressed="true"'),
                 fixed = TRUE)
    session$setInputs(step = editor$current()$records[[2]]$id)
    expect_match(output$history_actions$html, "Edit curve step")
    session$setInputs(edit_step = 2)
    expect_false(editor$draft()$append)
    session$setInputs(discard = 1)
    session$setInputs(refit = 1, refit_mode = "intercept")
    expect_s3_class(editor$fitted()$audit, "refinement_audit")
    session$setInputs(undo = 2)
    expect_null(editor$fitted())
    session$setInputs(apply = 1)
    expect_equal(returned$steps[[1]]$breaks[2], 28)
  })
  expect_equal(original$steps[[1]]$breaks[2], 30)

  shiny::testServer(server, {
    session$setInputs(cancel = 1)
    expect_identical(returned, original)
  })
})
