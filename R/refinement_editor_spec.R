# Editor identifiers are independent of the engine's positional step IDs.
.ir_editable <- c("add_smoothing", "edit_smoothing", .ir_categorical_edits)

.ir_record <- function(id, fun, args, parent = NULL, raw = NULL, problem = NULL) {
  list(id = id, fun = fun, args = args[!vapply(args, is.null, logical(1))],
       parent = parent, raw = raw, removed = FALSE, problem = problem)
}

.ir_normalize <- function(refinement) {
  .assert_refinement(refinement)
  steps <- refinement$steps
  engine_ids <- vapply(steps, function(s) as.character(s$id %||% "")[1L], "")
  ids <- engine_ids
  missing <- is.na(ids) | !nzchar(ids)
  ids[missing] <- paste0("operation_", which(missing))
  ids <- make.unique(ids)
  lapply(seq_along(steps), function(i) {
    s <- steps[[i]]
    variable <- s$model_variable %||% s$variable
    parent <- NULL
    problem <- NULL
    fun <- switch(s$type %||% "", smoothing = "add_smoothing",
      smoothing_edit = "edit_smoothing", restriction = "add_restriction",
      shrinkage = "add_shrinkage", rebasing = "add_rebasing",
      relativities = "add_relativities", monotonicity = "add_monotonicity",
      s$type %||% "unknown")
    args <- switch(fun,
      add_smoothing = c(
        list(model_variable = variable, source_variable = s$source_variable %||% s$x_org),
        s[intersect(c("breaks", "smoothing", "k", "degree", "weights"), names(s))]
      ),
      edit_smoothing = {
        preceding <- seq_len(i - 1L)
        candidates <- preceding[engine_ids[preceding] %in% s$smoothing_step_id]
        if (length(candidates) != 1L && length(s$smoothing_step_index) == 1L &&
            s$smoothing_step_index %in% preceding) {
          candidates <- s$smoothing_step_index
        }
        if (length(candidates) == 1L && identical(steps[[candidates]]$type, "smoothing")) {
          parent <- ids[[candidates]]
        } else {
          problem <- "The original smoothing step cannot be identified."
        }
        edit <- s$edit[setdiff(names(s$edit), "mode")]
        if (!length(edit$control_positions)) edit$control_positions <- NULL
        if (!length(edit$control_values)) edit$control_values <- NULL
        if (identical(edit$slope_adjustment, 1)) edit$slope_adjustment <- NULL
        if (identical(edit$allow_extrapolation, FALSE)) edit$allow_extrapolation <- NULL
        c(list(model_variable = variable), edit)
      },
      add_restriction = {
        values <- s$restrictions
        if (!is.null(s$supplied_levels)) {
          pos <- match(s$supplied_levels, as.character(values[[1L]]))
          if (anyNA(pos)) problem <- "The supplied restriction levels could not be recovered."
          values <- values[pos, , drop = FALSE]
        }
        list(restrictions = values, allow_new_levels = s$allow_new_levels,
             allow_new_risk_factors = s$allow_new_risk_factors,
             replaces = s$replaces, restriction_type = s$restriction_type %||% "fixed")
      },
      add_shrinkage = list(model_variable = variable, credibility = s$credibility,
                           weights = s$weights),
      add_rebasing = list(model_variable = variable, weights = s$weights,
                          reference_level = if (!identical(s$method, "largest_weight")) {
                            s$reference_level
                          }),
      add_relativities = list(model_variable = variable, split_variable = s$split_variable,
                               relativities = s$relativities, exposure = s$exposure,
                               normalize = s$normalize, output_variable = s$output_variable),
      add_monotonicity = list(model_variable = variable, direction = s$direction,
                              method = s$method, weights = s$weights,
                              output_variable = s$output_variable),
      list()
    )
    if (isTRUE(s$legacy_import) || (identical(fun, "add_smoothing") &&
        (is.null(s$breaks) || !is.null(s$edit)))) {
      problem <- "This legacy operation does not contain a complete public specification."
    } else if (!fun %in% c(.ir_editable, "add_rebasing", "add_relativities")) {
      problem <- "This operation is not supported by the public code generator."
    }
    if (is.null(problem) && !all(vapply(args, .ir_literal_supported, logical(1)))) {
      problem <- "One or more arguments cannot be represented as literal R values."
    }
    .ir_record(ids[[i]], fun, args, parent, raw = s, problem = problem)
  })
}

.ir_literal_supported <- function(x) {
  supported <- is.null(x) || typeof(x) %in% c(
    "logical", "integer", "double", "complex", "character", "raw", "list"
  )
  if (!supported || isS4(x) || inherits(x, "data.table")) return(FALSE)
  if (is.list(x) && !all(vapply(x, .ir_literal_supported, logical(1)))) return(FALSE)
  all(vapply(attributes(x), .ir_literal_supported, logical(1)))
}

.ir_literal <- function(x) {
  if (!.ir_literal_supported(x)) stop("Cannot serialize this R value.", call. = FALSE)
  if (is.double(x) && length(x) == 1L && is.null(attributes(x)) && is.finite(x)) {
    compact <- sprintf("%.15g", x)
    if (identical(as.numeric(compact), x, num.eq = FALSE)) return(compact)
  }
  paste(deparse(x, width.cutoff = 66L,
                control = c("digits17", "keepInteger", "keepNA", "showAttributes")),
        collapse = "\n")
}

.ir_active <- function(records) {
  Filter(function(s) !s$removed, records)
}

.ir_ids <- function(records) vapply(records, "[[", "", "id")

.ir_variable <- function(record) {
  value <- record$args$model_variable %||% record$raw$variable %||%
    names(record$args$restrictions)[1L]
  if (.is_single_string(value)) value else ""
}

.ir_index <- function(records, id) {
  i <- match(id, .ir_ids(records))
  if (length(i) != 1L || is.na(i)) stop("Select an existing step.", call. = FALSE)
  i
}

.ir_step_arguments <- function(record, previous_ids) {
  args <- record$args
  if (identical(record$fun, "edit_smoothing")) {
    i <- match(record$parent, previous_ids)
    if (length(i) != 1L || is.na(i)) {
      stop("Its target smoothing was removed or is no longer earlier in the pipeline.",
           call. = FALSE)
    }
    args <- c(list(step = i), args)
  }
  args
}

.ir_fail <- function(record, i, message) {
  stop("Step ", i, " (", record$fun, if (nzchar(.ir_variable(record))) {
    paste0(", ", .ir_variable(record))
  }, "): ", message, call. = FALSE)
}

.ir_rebuild <- function(original, records, initial = .ir_normalize(original)) {
  active <- .ir_active(records)
  if (identical(active, initial)) return(original)
  ref <- original
  ref$steps <- list()
  ids <- .ir_ids(active)
  actions <- list(add_smoothing = add_smoothing, edit_smoothing = edit_smoothing,
                  add_restriction = add_restriction, add_shrinkage = add_shrinkage,
                  add_rebasing = add_rebasing, add_relativities = add_relativities,
                  add_monotonicity = add_monotonicity)
  for (i in seq_along(active)) {
    record <- active[[i]]
    before <- seq_len(i - 1L)
    if (!is.null(record$problem)) {
      if (!identical(active[seq_len(i)], initial[seq_len(i)])) {
        .ir_fail(record, i, paste(record$problem, "Its preceding steps cannot be changed."))
      }
      ref$steps[[i]] <- record$raw
      next
    }
    ref <- tryCatch({
      candidate <- do.call(actions[[record$fun]],
                           c(list(ref), .ir_step_arguments(record, ids[before])))
      if (length(candidate$steps) != i) {
        stop("This fixed restriction would merge with an earlier one. ",
             "Edit the earlier restriction in Step history instead.")
      }
      if (identical(record$fun, "add_restriction")) {
        supplied <- names(.ir_restriction_vector(record$args$restrictions))
        previous <- record$raw$supplied_levels %||% as.character(record$raw$restrictions[[1L]])
        allowed <- c(record$raw$new_levels, setdiff(supplied, previous))
        new <- setdiff(candidate$steps[[i]]$new_levels, allowed)
        if (length(new)) {
          stop("These restricted levels are no longer available: ", paste(new, collapse = ", "), ".")
        }
      }
      candidate
    }, error = function(e) .ir_fail(record, i, conditionMessage(e)))
  }
  state <- .make_exec_state(ref)
  for (i in seq_along(ref$steps)) {
    state <- tryCatch(.apply_refinement_step(state, ref$steps[[i]]),
                      error = function(e) .ir_fail(active[[i]], i, conditionMessage(e)))
  }
  ref
}

.ir_signature <- function(record) record[c("fun", "args", "parent")]

.ir_same_args <- function(a, b) {
  keys <- sort(names(a))
  identical(keys, sort(names(b))) &&
    isTRUE(all.equal(a[keys], b[keys], tolerance = 0))
}

.ir_status <- function(record, initial) {
  if (record$removed) return("Removed")
  i <- match(record$id, .ir_ids(initial))
  if (is.na(i)) return("Added")
  if (identical(.ir_signature(record), .ir_signature(initial[[i]]))) "Unchanged" else "Modified"
}

.ir_restore_label <- function(record, initial) {
  if (!record$id %in% .ir_ids(initial)) return(NULL)
  switch(.ir_status(record, initial),
         Modified = "Restore original settings", Removed = "Restore step")
}

.ir_revert <- function(records, initial, id) {
  i <- .ir_index(records, id)
  j <- match(id, .ir_ids(initial))
  if (is.na(j)) records[[i]]$removed <- TRUE else records[[i]] <- initial[[j]]
  records
}

.ir_append_only <- function(records, initial) {
  active <- .ir_active(records)
  length(active) >= length(initial) && identical(active[seq_along(initial)], initial) &&
    !any(vapply(active, function(s) !is.null(s$problem), logical(1)))
}

.ir_object_names <- function(model, data, output) {
  values <- list(model = model, data = data, output = output)
  valid <- function(x) {
    .is_single_string(x) && identical(make.names(x), x) &&
      !grepl("^(\\.\\.\\.|\\.\\.[0-9]+)$", x)
  }
  if (!all(vapply(values, valid, logical(1))) || identical(model, data)) {
    stop("Supply valid R variable names and distinct names for the model and data.",
         call. = FALSE)
  }
  values
}

.ir_code <- function(records, model = "model", data = "data", output = "refinement",
                     initial = NULL, append_only = FALSE) {
  names <- .ir_object_names(model, data, output)
  active <- .ir_active(records)
  ids <- .ir_ids(active)
  prefix <- c("# Start with the original fitted model and the portfolio used for refinement.",
              "# Change the object names to match those in your R session.")
  calls <- paste0("insurancerating::prepare_refinement(model = ", names$model,
                 ", data = ", names$data, ")")
  if (append_only) {
    if (is.null(initial) || !.ir_append_only(records, initial)) {
      stop("Existing steps changed; export the complete pipeline.", call. = FALSE)
    }
    prefix <- "# Start with the original refinement already stored in the output object."
    calls <- names$output
  }
  start <- if (append_only) length(initial) else 0L
  issues <- character()
  for (i in seq_along(active)[seq_along(active) > start]) {
    s <- active[[i]]
    if (!is.null(s$problem)) {
      issues <- c(issues, paste0("Step ", i, " (", s$fun, "): ", s$problem))
      calls <- c(calls, paste0("  (function(x) stop(", .ir_literal(utils::tail(issues, 1L)), "))()"))
      next
    }
    args <- .ir_step_arguments(s, ids[seq_len(i - 1L)])
    fields <- vapply(seq_along(args), function(j) {
      paste0("    ", base::names(args)[j], " = ",
             gsub("\n", "\n    ", .ir_literal(args[[j]]), fixed = TRUE))
    }, "")
    calls <- c(calls, paste0("  insurancerating::", s$fun, "(\n",
                             paste(fields, collapse = ",\n"), "\n  )"))
  }
  if (length(issues)) prefix <- c("# INCOMPLETE: this script stops at the first unsupported step.", prefix)
  list(text = paste(c(prefix, paste0(names$output, " <- ",
                                      paste(calls, collapse = " |>\n"))), collapse = "\n"),
       issues = issues)
}

.ir_changes <- function(records, initial) {
  active <- .ir_active(records)
  lines <- unlist(lapply(records, function(s) {
    status <- .ir_status(s, initial)
    old_pos <- match(s$id, .ir_ids(initial))
    new_pos <- match(s$id, .ir_ids(active))
    if (status == "Unchanged" && identical(old_pos, new_pos)) return(NULL)
    where <- if (status == "Added") as.character(new_pos) else {
      if (status == "Removed") as.character(old_pos) else paste(old_pos, "->", new_pos)
    }
    title <- paste0(status, " [", where, "] ", s$fun, " ", .ir_variable(s))
    old <- if (!is.na(old_pos)) initial[[old_pos]]$args else list()
    new <- if (!is.na(new_pos)) s$args else list()
    if (!is.na(old_pos) && !is.null(initial[[old_pos]]$parent)) {
      old$target_step <- initial[[old_pos]]$parent
    }
    if (!is.na(new_pos) && !is.null(s$parent)) new$target_step <- s$parent
    format_arg <- function(x) tryCatch(.ir_literal(x), error = function(e) "<not serializable>")
    changes <- unlist(lapply(union(names(old), names(new)), function(k) {
      if (identical(old[[k]], new[[k]])) return(NULL)
      c(if (k %in% names(old)) paste0("- ", k, " = ", format_arg(old[[k]])),
        if (k %in% names(new)) paste0("+ ", k, " = ", format_arg(new[[k]])))
    }), use.names = FALSE)
    c(title, changes, "")
  }), use.names = FALSE)
  if (!length(lines)) "No committed changes." else paste(lines, collapse = "\n")
}

.ir_history <- function(initial, ref) {
  list(past = list(), current = list(records = initial, ref = ref), future = list())
}

.ir_commit <- function(history, records, ref) {
  if (identical(records, history$current$records)) return(history)
  list(past = c(history$past, list(history$current)),
       current = list(records = records, ref = ref), future = list())
}

.ir_move <- function(history, undo = TRUE) {
  from <- if (undo) "past" else "future"
  to <- if (undo) "future" else "past"
  n <- length(history[[from]])
  if (!n) return(history)
  history[[to]] <- c(history[[to]], list(history$current))
  history$current <- history[[from]][[n]]
  history[[from]][[n]] <- NULL
  history
}
