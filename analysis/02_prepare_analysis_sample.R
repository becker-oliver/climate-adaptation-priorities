# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Preparing the analysis sample for the BWS models
#
# Read survey.csv, link the postcode indicators from script 01, and
# prepare the variables used in the BWS models.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)

# 1. Prepare the common analysis sample
# # # # # # # # # # # # # # # # # # # #

# Domain abbreviations used in the survey and likelihood, in model order
domains <- c("COA", "FLO", "FOR", "HEA", "DRO", "RAI", "BIO")
sources <- c(
  COA = "coastal_flood_max_depth_near_population_300m_ecfas",
  FLO = "flood_hq100_max_depth_near_population_300m",
  FOR = "forest_loss_share_forest",
  HEA = "heat_hotdays_population_weighted",
  DRO = "drought_intensity_mean_2020_2024_ufz",
  RAI = "kostra_hn_60min_rp100",
  BIO = "globio_biodiversity_impairment_2020",
  URB = "urban_population_share"
)

# Read the responses and the original fields describing each choice task.
task_columns <- c(
  "ID", "plz", "Treat", "interview_days_since_valencia", "b", "w",
  paste0("avail", 1:4),
  as.vector(outer(tolower(domains), 1:5, paste, sep = "_"))
)
survey <- read_csv(
  file.path(data_dir, "survey.csv"),
  col_select = all_of(task_columns),
  col_types = cols(plz = col_character())
)

# Each postcode has one exposure record, which can match several choice tasks
indicator_file <- file.path(intermediate_dir, "postcode_indicators.csv")
indicators <- read_csv(indicator_file, col_types = cols(plz = col_character()))
# Drop respondents whose postcode does not match a mapped postcode area.
dat <- inner_join(survey, indicators, by = "plz")

# Treatment 13 completed the BWS tasks before the coastal experiment
dat$prior_CE <- as.numeric(dat$Treat != 13)

# Keep respondents whose heat indicator covers at least 95% of the local population
dat$heat_eligible <- is.finite(dat$heat_hotdays_population_weighted) &
  dat$heat_population_coverage >= .95
dat <- filter(dat, heat_eligible)

# Standardize the seven exposure indicators and urbanization across respondents
persons <- distinct(dat, ID, .keep_all = TRUE)
sc <- lapply(names(sources), function(field) {
  source <- sources[[field]]
  values <- persons[[source]]
  data.frame(variable = field, source = source, mean = mean(values), sd = sd(values))
})
names(sc) <- names(sources)
for (field in names(sources)) {
  column <- sources[[field]]
  dat[[paste0("exp_", field)]] <- (dat[[column]] - sc[[field]]$mean) / sc[[field]]$sd
}
# Apply the same scaling to the postcode values shown in Fig. 1.
map_exposure <- select(indicators, plz)
for (field in domains) {
  values <- indicators[[sources[[field]]]]
  map_exposure[[field]] <- (values - sc[[field]]$mean) / sc[[field]]$sd
}
map_exposure$HEA[which(indicators$heat_population_coverage < .95)] <- NA_real_
write_csv(map_exposure, file.path(intermediate_dir, "postcode_exposure.csv"))

# Count each respondent once for Extended Data Fig. 1.
coverage <- count(persons, plz)
write_csv(coverage, file.path(intermediate_dir, "postcode_counts.csv"))

# Center interview timing in the estimation sample
time_center <- mean(persons$interview_days_since_valencia)
dat$time_VAL <- dat$interview_days_since_valencia - time_center

# 2. Save the inputs used for estimation
# # # # # # # # # # # # # # # # # # # #

# Keep panel membership but omit the source respondent IDs and postcode column
model_columns <- c(
  "ID", "b", "w", "prior_CE", paste0("avail", 1:4),
  as.vector(outer(tolower(domains), 1:5, paste, sep = "_")),
  paste0("exp_", names(sources)), "time_VAL", "forest_absent"
)
analysis_sample <- select(dat, all_of(model_columns))
analysis_sample$ID <- match(analysis_sample$ID, unique(analysis_sample$ID))
write_csv(analysis_sample, file.path(intermediate_dir, "analysis_input.csv.gz"))
