# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Predicting adaptation priorities and exposure associations
#
# Save predicted probabilities, exposure changes and comparisons for the tables and figures.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)

# 1. Set the reference values
# # # # # # # # # # # # # # # # # # # #

dom <- c("COA", "FLO", "FOR", "HEA", "DRO", "RAI", "BIO")

# Use the same sample share without forest for both survey sequences
sample_forest <- read_csv(
  file.path(intermediate_dir, "analysis_input.csv.gz"),
  col_select = c(ID, forest_absent)
)
forest_absent_share <- mean(distinct(sample_forest, ID, .keep_all = TRUE)$forest_absent)
labels <- c(
  "Coastal protection", "River flood protection", "Forest protection",
  "Protection from urban heat", "Drought protection", "Soil protection",
  "Biodiversity protection"
)

# Convert utilities to first-choice probabilities across the seven domains
choice_probabilities <- function(utilities) {
  weights <- exp(utilities - max(utilities))  # Keep the numbers small without changing the probabilities
  weights / sum(weights)
}

# For each exposure, list the seven coefficients used to update the domain utilities.
exposure_coefficient_names <- list()
for (exposure in dom) {
  coefficient_names <- paste0("cross_", dom, "_", exposure)
  coefficient_names[dom == exposure] <- paste0("int_", exposure)
  exposure_coefficient_names[[exposure]] <- coefficient_names
}

draw_coefficients <- function(fit, seed) {
  beta <- fit$estimate
  covariance <- fit$robvarcov
  free <- rownames(covariance)

  # Draw 20,000 sets of coefficients for the confidence intervals.
  # Keep fixed coefficients unchanged.
  set.seed(seed)
  draws <- matrix(beta, 20000, length(beta),
    byrow = TRUE,
    dimnames = list(NULL, names(beta))
  )
  draws[, free] <- MASS::mvrnorm(nrow(draws), mu = beta[free], Sigma = covariance)

  draws
}

# 2. Pooled model: BWS first
# # # # # # # # # # # # # #

pooled_model <- readRDS(file.path(model_dir, "pooled.rds"))
# Row 1 holds the fitted coefficients. The other rows hold the draws.
pooled_coefficients <- rbind(pooled_model$estimate, draw_coefficients(pooled_model, 20260923))

# Start with average exposure, average urbanization and the average interview date.
utilities <- pooled_coefficients[, paste0("b_", dom)]
colnames(utilities) <- dom
utilities_without_forest <- utilities
utilities_without_forest[, "FOR"] <- utilities[, "FOR"] + pooled_coefficients[, "abs_FOR"]

# Predict for postcodes with and without forest, then average using their sample shares.
pooled_baseline <-
  (1 - forest_absent_share) * t(apply(utilities, 1, choice_probabilities)) +
  forest_absent_share * t(apply(utilities_without_forest, 1, choice_probabilities))

# Increase each exposure by one standard deviation and recalculate all seven probabilities.
pooled_higher_exposure <- pooled_baseline
for (exposure in dom) {
  utility_change <- pooled_coefficients[, exposure_coefficient_names[[exposure]]]
  higher_with_forest <- utilities + utility_change
  higher_without_forest <- utilities_without_forest
  # Forest loss can increase only in postcodes with forest.
  if (exposure != "FOR") higher_without_forest <- utilities_without_forest + utility_change

  probabilities <-
    (1 - forest_absent_share) * t(apply(higher_with_forest, 1, choice_probabilities)) +
    forest_absent_share * t(apply(higher_without_forest, 1, choice_probabilities))
  pooled_higher_exposure[, exposure] <- probabilities[, exposure]
}

# Each column is the change when that domain's own exposure increases.
pooled_change_pp <- 100 * (pooled_higher_exposure - pooled_baseline)
pooled_change_pct <- 100 * (pooled_higher_exposure / pooled_baseline - 1)
pooled_results <- list(
  first_choice = pooled_baseline,
  probability_change = pooled_change_pp,
  relative_probability_change = pooled_change_pct
)
pooled_rows <- list()
for (metric in names(pooled_results)) {
  results <- pooled_results[[metric]]
  pooled_rows[[metric]] <- data.frame(
    metric = metric, domain = dom, label = labels, estimate = results[1, ],
    lower95 = apply(results[-1, ], 2, quantile, .025),
    upper95 = apply(results[-1, ], 2, quantile, .975)
  )
}
pooled_predictions <- bind_rows(pooled_rows)
write_csv(pooled_predictions, file.path(intermediate_dir, "figure_2_predictions.csv"))

# 3. Pooled model: river flood priority one week later
# # # # # # # # # # # # # # # # # # # # # # # # # # #

# Move the interview date forward by seven days at average exposure.
later_utilities <- utilities
later_utilities[, "FLO"] <- utilities[, "FLO"] + 7 * pooled_coefficients[, "int_VAL"]
later_without_forest <- utilities_without_forest
later_without_forest[, "FLO"] <- later_utilities[, "FLO"]
later_probabilities <-
  (1 - forest_absent_share) * t(apply(later_utilities, 1, choice_probabilities)) +
  forest_absent_share * t(apply(later_without_forest, 1, choice_probabilities))

mean_date <- pooled_baseline[, "FLO"]
seven_days_later <- later_probabilities[, "FLO"]
time_results <- cbind(
  mean_date_pct = 100 * mean_date,
  seven_days_later_pct = 100 * seven_days_later,
  change_pp = 100 * (seven_days_later - mean_date),
  relative_change_pct = 100 * (seven_days_later / mean_date - 1)
)
time_point <- time_results[1, ]
# 4. Models estimated separately for each survey sequence
# # # # # # # # # # # # # # # # # # # # # # # # # # # # #

groups <- c("BWS first", "Coastal choice experiment first")
sequence_models <- list(
  readRDS(file.path(model_dir, "bws_first.rds")),
  readRDS(file.path(model_dir, "bws_coastal_experiment_first.rds"))
)
sequence_rows <- list()

for (i in seq_along(groups)) {
  model <- sequence_models[[i]]
  coefficients <- rbind(model$estimate, draw_coefficients(model, 20260924 + i - 1))

  # Use each group's own constants and exposure coefficients.
  group_utilities <- coefficients[, paste0("b_", dom)]
  colnames(group_utilities) <- dom
  group_without_forest <- group_utilities
  group_without_forest[, "FOR"] <- group_utilities[, "FOR"] + coefficients[, "abs_FOR"]
  group_baseline <-
    (1 - forest_absent_share) * t(apply(group_utilities, 1, choice_probabilities)) +
    forest_absent_share * t(apply(group_without_forest, 1, choice_probabilities))

  group_higher_exposure <- group_baseline
  for (exposure in dom) {
    utility_change <- coefficients[, exposure_coefficient_names[[exposure]]]
    higher_with_forest <- group_utilities + utility_change
    higher_without_forest <- group_without_forest
    if (exposure != "FOR") higher_without_forest <- group_without_forest + utility_change

    probabilities <-
      (1 - forest_absent_share) * t(apply(higher_with_forest, 1, choice_probabilities)) +
      forest_absent_share * t(apply(higher_without_forest, 1, choice_probabilities))
    group_higher_exposure[, exposure] <- probabilities[, exposure]
  }

  group_change_pct <- 100 * (group_higher_exposure / group_baseline - 1)
  results <- cbind(group_baseline, group_change_pct)
  sequence_rows[[i]] <- data.frame(
    metric = rep(c("first_choice", "relative_probability_change"), each = length(dom)),
    domain = dom,
    label = labels,
    group = groups[i],
    estimate = results[1, ],
    lower95 = apply(results[-1, ], 2, quantile, .025),
    upper95 = apply(results[-1, ], 2, quantile, .975)
  )
}
sequence_predictions <- bind_rows(sequence_rows)
write_csv(sequence_predictions, file.path(intermediate_dir, "extended_data_figure_2_predictions.csv"))

# 5. Compare changes in first-choice probabilities reported in the manuscript
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

coast <- filter(sequence_predictions, metric == "first_choice", domain == "COA")
coast_gap <- 100 * (
  coast$estimate[coast$group == "Coastal choice experiment first"] -
    coast$estimate[coast$group == "BWS first"]
)
river_time_change <- unname(time_point["change_pp"])

own_changes <- filter(pooled_predictions, metric == "probability_change")
coast_exposure <- own_changes$estimate[own_changes$domain == "COA"]
river_exposure <- own_changes$estimate[own_changes$domain == "FLO"]

print(time_point)
print(data.frame(
  comparison = c("Coastal protection: coastal experiment first minus BWS first",
                 "River flood protection: mean interview date plus seven days minus mean"),
  change_pp = c(coast_gap, river_time_change),
  corresponding_exposure_change_pp = c(coast_exposure, river_exposure),
  ratio_of_absolute_changes = abs(c(coast_gap, river_time_change)) /
    abs(c(coast_exposure, river_exposure))
), row.names = FALSE)
