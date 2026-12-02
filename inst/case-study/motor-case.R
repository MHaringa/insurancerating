# Reproducible analysis for the motor insurance case study. This script is
# sourced by the website chapters, not loaded as part of the package API.
library(insurancerating)
library(dplyr)
library(ggplot2)

motor_portfolio <- function() {
  set.seed(1204)
  n <- 26000L
  base <- tibble(
    policy_id = seq_len(n),
    entry_year = sample(2020:2025, n, TRUE, prob = c(.80, rep(.04, 5))),
    age_at_entry = pmin(88, pmax(18, round(rnorm(n, 46, 17)))),
    vehicle_age_at_entry = sample(0:19, n, TRUE, prob = exp(-(0:19) / 9)),
    region = factor(sample(c("Urban", "Suburban", "Rural", "Coastal", "Island"),
                           n, TRUE, prob = c(.42, .31, .20, .067, .003)),
                    levels = c("Urban", "Suburban", "Rural", "Coastal", "Island")),
    bonus_start = sample(1:8, n, TRUE, prob = c(.09, .15, .21, .20, .16, .13, .054, .006)),
    potential_switch = runif(n),
    vehicle_price = rlnorm(n, log(31000), .43),
    typical_mileage = rlnorm(n, log(12000), .40),
    persistent_risk = rnorm(n, sd = .32)
  )
  bind_rows(lapply(2020:2025, function(calendar_year) {
    base |>
      filter(entry_year <= calendar_year, runif(n()) < .86) |>
      mutate(
        year = calendar_year,
        tenure = year - entry_year,
        driver_age = age_at_entry + tenure,
        vehicle_age = vehicle_age_at_entry + tenure,
        fuel_type = factor(case_when(
          potential_switch < .035 + .017 * (year - 2020) ~ "Electric",
          potential_switch < .17 + .025 * (year - 2020) ~ "Hybrid",
          TRUE ~ "Combustion"
        ), levels = c("Combustion", "Hybrid", "Electric")),
        vehicle_value = round(pmax(2500, pmin(95000, vehicle_price *
          exp(-.055 * vehicle_age) + 13000 * (fuel_type != "Combustion")))),
        annual_mileage = round(typical_mileage * if_else(region == "Urban", .87, 1.12) *
                                 exp(rnorm(n(), sd = .12))),
        # Tier at the start of the observation period, not chosen using
        # the claims generated below. The historic score is held fixed.
        bonus_malus = factor(bonus_start, levels = 1:8),
        exposure = if_else(runif(n()) < .70, 1, runif(n(), .15, 1)),
        rate = exp(-2.68 + .82 * exp(-(driver_age - 18) / 9) +
          .46 * (pmax(driver_age - 68, 0) / 25)^2 +
          .36 * log(annual_mileage / 12000) +
          .17 * log1p(vehicle_value / 22000) +
          .87 * (pmax(vehicle_value - 50000, 0) / 45000)^2 -
          .11 * pmin(bonus_start - 1, 4) + .24 * (bonus_start == 8) -
          .13 * (region == "Rural") +
          .22 * (region == "Island") + .23 * (region == "Suburban" & year >= 2023) +
          .025 * (year - 2020) + persistent_risk),
        nclaims = rpois(n(), exposure * rate),
        severity_mean = 1900 * (1 + vehicle_value / 140000) *
          1.055^(year - 2020),
        amount = rgamma(n(), shape = 1.45 * nclaims, scale = severity_mean / 1.45),
        large_claims = rbinom(n(), nclaims, .007)
      ) |>
      mutate(amount = amount + motor_large_losses(large_claims)) |>
      select(policy_id, year, exposure, nclaims, amount, driver_age,
             vehicle_age, vehicle_value, bonus_malus, region, fuel_type,
             annual_mileage, large_claims)
  }))
}

motor_large_losses <- function(count) {
  rows <- rep.int(seq_along(count), count)
  losses <- numeric(length(count))
  if (length(rows)) {
    extra <- rowsum(rlnorm(length(rows), log(26000), .85), rows, reorder = FALSE)
    losses[as.integer(rownames(extra))] <- extra[, 1L]
  }
  losses
}

motor_age_levels <- c("18-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
motor_value_breaks <- seq(0, 100000, by = 10000)
motor_tariff_breaks <- c(0, 10000, 25000, 45000, 60000, 75000, 85000, 100000)

motor_bands <- function(data) {
  data |>
    mutate(
      age_observed = cut(driver_age, c(18, 25, 30, 40, 50, 60, 70, 80, Inf),
        labels = c("18-24", "25-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+"),
        right = FALSE),
      age_band = cut(driver_age, c(18, 30, 40, 50, 60, 70, 80, Inf),
        labels = motor_age_levels, right = FALSE),
      young_detail = case_when(driver_age < 22 ~ "18-21",
                               driver_age < 30 ~ "22-29",
                               TRUE ~ as.character(age_band)),
      age_detail_fit = factor(young_detail, levels = c("22-29", "18-21", motor_age_levels[-1L])),
      age_tariff = young_detail,
      vehicle_value_band = cut(vehicle_value, motor_value_breaks, include.lowest = TRUE,
                               dig.lab = 8),
      vehicle_age_band = cut(vehicle_age, c(0, 3, 8, 14, Inf), include.lowest = TRUE),
      mileage_band = cut(annual_mileage, c(0, 8000, 14000, 22000, Inf), include.lowest = TRUE)
    )
}

motor_frequency <- function(data) {
  glm(nclaims ~ age_band + vehicle_value_band + vehicle_age_band + bonus_malus +
        region + fuel_type + mileage_band + offset(log(exposure)),
      family = poisson(), data = data)
}

motor_age_multipliers <- function(model, data) {
  age <- update(model, . ~ . - age_band + age_detail_fit, data = data)
  c("18-21" = unname(exp(coef(age)["age_detail_fit18-21"])), "22-29" = 1)
}

motor_specifications <- function(model, data) {
  base <- prepare_refinement(model, data = data)
  value <- base |>
    add_smoothing("vehicle_value_band", "vehicle_value", breaks = motor_tariff_breaks,
                  smoothing = "increasing", k = 6, weights = "exposure")
  # Stress how much differentiation to retain in the thin upper tail.
  edited <- value |>
    edit_smoothing(model_variable = "vehicle_value_band", from = 65000,
                   adjustment = .95, transition = "linear")
  bonus <- add_monotonicity(base, "bonus_malus", direction = "decreasing",
                            weights = "exposure")
  geography <- add_shrinkage(base, "region", credibility = .75, weights = "exposure")
  young <- motor_age_multipliers(model, data)
  split_young <- function(refinement) {
    add_relativities(refinement, model_variable = "age_band", split_variable = "young_detail",
                     relativities = relativities(split_level("18-29", new_levels = young)),
                     exposure = "exposure", normalize = TRUE, output_variable = "age_tariff_detail")
  }
  combined <- value |>
    add_monotonicity("bonus_malus", direction = "decreasing", weights = "exposure") |>
    add_shrinkage("region", credibility = .75, weights = "exposure") |>
    split_young()
  list(value = value, edited = edited, bonus = bonus, geography = geography,
       age = split_young(base), combined = combined, young = young)
}

motor_tariff <- function(model) {
  tab <- rating_table(model, exposure = FALSE)
  mapping <- if ("vehicle_value_smooth" %in% tab$risk_factor) {
    c(vehicle_value_smooth = "vehicle_value")
  }
  as_tariff(tab, segment_sources = mapping, unmatched = "error")
}

motor_newdata <- function(data) mutate(data, age_tariff_detail = age_tariff)

motor_score <- function(tariff, data) {
  add_prediction(motor_newdata(data), tariff, predictions = "expected_count")$expected_count
}

motor_mean_deviance <- function(observed, predicted) {
  mean(poisson()$dev.resids(observed, predicted, rep(1, length(observed))))
}

# Apply the refit's stored lookup tables without using evaluation outcomes.
# This lets calibration_analysis() use the same GLM as the exported tariff.
motor_calibration_data <- function(model, tariff, data) {
  fitted_data <- extract_model_data(model)
  data <- motor_newdata(data)
  intervals <- tariff$intervals[["vehicle_value_smooth"]]
  if (!is.null(intervals)) {
    index <- cut(data$vehicle_value, c(intervals$lower[1L], intervals$upper),
                 labels = FALSE, include.lowest = TRUE)
    data$vehicle_value_smooth <- intervals$level[index]
  }
  pairs <- c(attr(model, "mgd_smt"), attr(model, "mgd_rst"))
  for (pair in pairs) {
    field <- pair[[1L]]
    column <- pair[[2L]]
    if (!all(c(field, column) %in% names(fitted_data)) || !field %in% names(data)) {
      stop("Missing lookup for refinement column: ", column)
    }
    keys <- as.character(fitted_data[[field]])
    values <- fitted_data[[column]]
    stopifnot(!anyDuplicated(unique(data.frame(keys, values))$keys))
    data[[column]] <- values[match(as.character(data[[field]]), keys)]
  }
  stopifnot(!anyNA(predict(model, data, type = "response")))
  data
}

motor_structure <- function(training) {
  age_gam <- risk_factor_gam(training, risk_factor = "driver_age",
    claim_count = "nclaims", exposure = "exposure", round_risk_factor = 2)
  value_gam <- risk_factor_gam(training, risk_factor = "vehicle_value",
    claim_count = "nclaims", exposure = "exposure", round_risk_factor = 2500)
  value_segments <- derive_tariff_segments(value_gam, segmentation_penalty = 8,
    seed = 1205, max_iterations = 500, population_size = 60)
  list(age_gam = age_gam, value_segments = value_segments)
}

motor_rolling <- function(original, training) {
  baseline <- validate_performance(original, training, method = "rolling",
    time = "year", initial = 2, metrics = "deviance", show_progress = FALSE)
  # Rolling validation does not refit refinement specifications. Rebuild all
  # four steps per window, including the locally estimated age multipliers.
  rows <- lapply(seq_len(nrow(baseline)), function(i) {
    history <- filter(training, year <= baseline$train_end[i])
    next_year <- filter(training, year == baseline$test_start[i])
    fit <- motor_frequency(history)
    spec <- motor_specifications(fit, history)$combined
    combined <- motor_tariff(refit(spec, intercept_only = TRUE))
    predictions <- motor_score(combined, next_year)
    original_predictions <- predict(fit, next_year, type = "response")
    tibble(train_start = baseline$train_start[i], train_end = baseline$train_end[i],
           test_year = baseline$test_start[i], records = nrow(next_year),
           Original = baseline$deviance[i] / baseline$n_test[i],
           Combined = motor_mean_deviance(next_year$nclaims, predictions),
           Original_OE = sum(next_year$nclaims) / sum(original_predictions),
           Combined_OE = sum(next_year$nclaims) / sum(predictions))
  })
  bind_rows(rows)
}

motor_metrics <- function(models, tariffs, training, evaluation, predicted_counts,
                          ranking) {
  bind_rows(lapply(names(models), function(name) {
    tariff <- tariffs[[name]]
    counts <- predicted_counts[[name]]
    levels <- tariff$relativities
    bonus <- levels$bonus_malus
    if (is.null(bonus)) bonus <- levels$bonus_malus_monotone
    loss <- ranking$summary[match(name, ranking$summary$Model), ]
    tibble(
      Model = name,
      Training_deviance = motor_mean_deviance(training$nclaims, motor_score(tariff, training)),
      Evaluation_deviance = motor_mean_deviance(evaluation$nclaims, counts),
      Count_OE = sum(evaluation$nclaims) / sum(counts),
      Loss_OE = loss$Observed / loss$Expected,
      Tariff_entries = 1L + sum(lengths(levels)),
      Bonus_reversals = sum(diff(bonus[as.character(1:8)]) > 1e-8),
      Extreme_regions = sum(levels$region > 1.3 | levels$region < 1/1.3),
      Loss_Gini = loss$Gini,
      Normalized_Gini = loss$Normalized_Gini
    )
  }))
}

motor_case_analysis <- function() {
  portfolio <- motor_bands(motor_portfolio())
  training <- filter(portfolio, year < 2025)
  evaluation <- filter(portfolio, year == 2025)
  stopifnot(!anyDuplicated(portfolio[c("policy_id", "year")]),
            all((portfolio$nclaims == 0) == (portfolio$amount == 0)),
            n_distinct(portfolio$year) == 6L)
  structure <- motor_structure(training)
  training <- add_tariff_segments(training, structure$value_segments, name = "value_risk_band")
  evaluation <- add_tariff_segments(evaluation, structure$value_segments, name = "value_risk_band")
  original <- motor_frequency(training)
  learned <- update(original, . ~ . - vehicle_value_band + value_risk_band, data = training)
  severity <- glm(I(amount / nclaims) ~ I(vehicle_value / 10000) + vehicle_age_band + fuel_type,
                  family = Gamma(link = "log"), weights = nclaims,
                  data = filter(training, nclaims > 0))
  specifications <- motor_specifications(original, training)
  models <- list(
    A = original,
    B = refit(specifications$value, intercept_only = TRUE),
    C = refit(specifications$bonus, intercept_only = TRUE),
    D = refit(specifications$geography, intercept_only = TRUE),
    E = refit(specifications$combined, intercept_only = TRUE),
    F = refit(specifications$age, intercept_only = TRUE),
    G = learned
  )
  tariffs <- lapply(models, motor_tariff)
  free_combined <- refit(specifications$combined, intercept_only = FALSE)
  original_severity <- add_prediction(training, severity, predictions = "expected_cost")$expected_cost
  before <- motor_score(tariffs$A, training)
  after <- motor_score(tariffs$E, training)
  level <- sum(before * original_severity) / sum(after * original_severity)
  aligned <- adjust_intercept(models$E, factor = level)
  impact <- audit_refinement(
    aligned, exposure = "exposure", risk_factors = c("region", "vehicle_value_smooth"),
    individual = TRUE, impact_breaks = c(-Inf, -.15, -.10, -.05, 0, .05, .10, .15, Inf),
    impact_thresholds = c(.05, .15)
  )

  boot <- coefficient_stability(original, n_resamples = 60, seed = 1206,
                               show_progress = FALSE)
  period <- coefficient_stability(original, method = "period", period = "year",
                                  show_progress = FALSE)
  overdispersion <- check_overdispersion(original)
  set.seed(1207)
  residuals <- check_residuals(original, n_simulations = 20)
  rolling <- motor_rolling(original, training)

  # The specifications, penalty, interval boundaries and level factor are
  # fixed before any holdout claims are used for scoring.
  eval_severity <- add_prediction(evaluation, severity, predictions = "expected_cost")$expected_cost
  counts <- lapply(tariffs, motor_score, data = evaluation)
  losses <- lapply(counts, function(count) count * eval_severity)
  ranking <- discrimination_analysis(observed = evaluation$amount,
    predicted = losses, exposure = evaluation$exposure, reference = losses$A, n_groups = 10)
  comparison <- motor_metrics(models, tariffs, training, evaluation, counts, ranking)
  e_data <- motor_calibration_data(models$E, tariffs$E, evaluation)
  stopifnot(isTRUE(all.equal(unname(predict(models$E, e_data, type = "response")), counts$E)))
  calibration <- list(
    A = calibration_analysis(original, evaluation, conf_level = .95),
    E = calibration_analysis(models$E, e_data, conf_level = .95),
    original_risk = calibration_analysis(original, evaluation, groups = 5, conf_level = .95),
    combined_risk = calibration_analysis(models$E, e_data, groups = 5, conf_level = .95),
    region = calibration_analysis(models$E, e_data, by = "region", conf_level = .95)
  )

  list(portfolio = portfolio, training = training, evaluation = evaluation,
       structure = structure, specifications = specifications, models = models,
       tariffs = tariffs, severity = severity, boot = boot, period = period,
       overdispersion = overdispersion, residuals = residuals, rolling = rolling,
       free_combined = free_combined, comparison = comparison, ranking = ranking,
       calibration = calibration, impact = impact, level = level,
       training_loss = c(Original = sum(before * original_severity),
                         Combined = sum(after * original_severity),
                         Aligned = sum(after * original_severity) * level))
}

motor_case <- local({
  memory <- NULL
  function(refresh = FALSE) {
    if (!is.null(memory) && !refresh) return(memory)
    directory <- Sys.getenv("INSURANCERATING_CASE_CACHE", unset = "")
    script <- system.file("case-study", "motor-case.R", package = "insurancerating")
    if (nzchar(directory) && nzchar(script)) {
      dir.create(directory, recursive = TRUE, showWarnings = FALSE)
      key <- paste(getRversion(), packageVersion("insurancerating"),
                   tools::md5sum(script)[[1L]], sep = "-")
      file <- file.path(directory, paste0(key, ".rds"))
      if (file.exists(file) && !refresh) {
        memory <<- readRDS(file)
        return(memory)
      }
    }
    memory <<- motor_case_analysis()
    if (exists("file", inherits = FALSE)) {
      temporary <- tempfile(tmpdir = directory)
      saveRDS(memory, temporary, compress = FALSE)
      if (!file.rename(temporary, file)) stop("Could not write the case study cache.")
    }
    memory
  }
})
