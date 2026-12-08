# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Estimating the pooled and sequence-specific BWS models
#
# - Uses the analysis input produced by scripts 01 and 02
# - Run the script to estimate all three models in order
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(apollo)
library(readr)

# 1. Read the analysis input
# # # # # # # # # # # # # # #

dat <- read_csv(file.path(intermediate_dir, "analysis_input.csv.gz"))

# 2. Define the best-worst likelihood
# # # # # # # # # # # # # # # # # # #

apollo_probabilities <- function(
  apollo_beta,
  apollo_inputs,
  functionality = "estimate"
) {
  apollo_attach(
    apollo_beta,
    apollo_inputs
  )

  on.exit(
    apollo_detach(
      apollo_beta,
      apollo_inputs
    )
  )

  P_bw <- list()

  # Define respondent-specific utilities for the seven adaptation domains -------------------

  utility_COA <- b_COA + int_COA * exp_COA + order_exp_COA * prior_CE * exp_COA + prior_COA * prior_CE +
    cross_COA_FLO * exp_FLO + cross_COA_FOR * exp_FOR + cross_COA_HEA * exp_HEA +
    cross_COA_DRO * exp_DRO + cross_COA_RAI * exp_RAI + cross_COA_BIO * exp_BIO
  utility_FLO <- b_FLO + int_FLO * exp_FLO + int_VAL * time_VAL + int_FLO_VAL * exp_FLO * time_VAL +
    prior_FLO * prior_CE + cross_FLO_COA * exp_COA + cross_FLO_FOR * exp_FOR + cross_FLO_HEA * exp_HEA +
    cross_FLO_DRO * exp_DRO + cross_FLO_RAI * exp_RAI + cross_FLO_BIO * exp_BIO
  utility_FOR <- b_FOR + int_FOR * exp_FOR + abs_FOR * forest_absent + prior_FOR * prior_CE +
    cross_FOR_COA * exp_COA + cross_FOR_FLO * exp_FLO + cross_FOR_HEA * exp_HEA +
    cross_FOR_DRO * exp_DRO + cross_FOR_RAI * exp_RAI + cross_FOR_BIO * exp_BIO
  utility_HEA <- b_HEA + int_HEA * exp_HEA + urb_HEA * exp_URB + int_HEA_URB * (exp_HEA * exp_URB) +
    prior_HEA * prior_CE + cross_HEA_COA * exp_COA + cross_HEA_FLO * exp_FLO + cross_HEA_FOR * exp_FOR +
    cross_HEA_DRO * exp_DRO + cross_HEA_RAI * exp_RAI + cross_HEA_BIO * exp_BIO
  utility_DRO <- b_DRO + int_DRO * exp_DRO + prior_DRO * prior_CE + cross_DRO_COA * exp_COA +
    cross_DRO_FLO * exp_FLO + cross_DRO_FOR * exp_FOR + cross_DRO_HEA * exp_HEA +
    cross_DRO_RAI * exp_RAI + cross_DRO_BIO * exp_BIO
  utility_RAI <- b_RAI + int_RAI * exp_RAI + prior_RAI * prior_CE + cross_RAI_COA * exp_COA +
    cross_RAI_FLO * exp_FLO + cross_RAI_FOR * exp_FOR + cross_RAI_HEA * exp_HEA +
    cross_RAI_DRO * exp_DRO + cross_RAI_BIO * exp_BIO
  utility_BIO <- b_BIO + int_BIO * exp_BIO + prior_BIO * prior_CE + cross_BIO_COA * exp_COA +
    cross_BIO_FLO * exp_FLO + cross_BIO_FOR * exp_FOR + cross_BIO_HEA * exp_HEA +
    cross_BIO_DRO * exp_DRO + cross_BIO_RAI * exp_RAI

  # Assign the domain utility to each position in the choice set
  # For example, coa_1 is 1 when coastal protection appears in position 1

  V_best <- list()

  V_best[["alt1"]] <-
    utility_COA * coa_1 +
    utility_FLO * flo_1 +
    utility_FOR * for_1 +
    utility_HEA * hea_1 +
    utility_DRO * dro_1 +
    utility_RAI * rai_1 +
    utility_BIO * bio_1

  V_best[["alt2"]] <-
    utility_COA * coa_2 +
    utility_FLO * flo_2 +
    utility_FOR * for_2 +
    utility_HEA * hea_2 +
    utility_DRO * dro_2 +
    utility_RAI * rai_2 +
    utility_BIO * bio_2

  V_best[["alt3"]] <-
    utility_COA * coa_3 +
    utility_FLO * flo_3 +
    utility_FOR * for_3 +
    utility_HEA * hea_3 +
    utility_DRO * dro_3 +
    utility_RAI * rai_3 +
    utility_BIO * bio_3

  V_best[["alt4"]] <-
    utility_COA * coa_4 +
    utility_FLO * flo_4 +
    utility_FOR * for_4 +
    utility_HEA * hea_4 +
    utility_DRO * dro_4 +
    utility_RAI * rai_4 +
    utility_BIO * bio_4

  V_best[["alt5"]] <- ASC_K

  # First choice across the four displayed domains and the no-action option

  mnl_settings_best <- list(
    alternatives = c(
      alt1 = 1,
      alt2 = 2,
      alt3 = 3,
      alt4 = 4,
      alt5 = 5
    ),
    avail = list(
      alt1 = 1,
      alt2 = 1,
      alt3 = 1,
      alt4 = 1,
      alt5 = 1
    ),
    choiceVar = b,
    utilities = V_best,
    componentName = "best"
  )

  P_bw[["choice_best"]] <- apollo_mnl(
    mnl_settings_best,
    functionality
  )

  # Utilities for the worst choice ---------------------------------------

  V_worst <- list()

  V_worst[["alt1"]] <- -mu_worst * (
    utility_COA * coa_1 +
      utility_FLO * flo_1 +
      utility_FOR * for_1 +
      utility_HEA * hea_1 +
      utility_DRO * dro_1 +
      utility_RAI * rai_1 +
      utility_BIO * bio_1
  )

  V_worst[["alt2"]] <- -mu_worst * (
    utility_COA * coa_2 +
      utility_FLO * flo_2 +
      utility_FOR * for_2 +
      utility_HEA * hea_2 +
      utility_DRO * dro_2 +
      utility_RAI * rai_2 +
      utility_BIO * bio_2
  )

  V_worst[["alt3"]] <- -mu_worst * (
    utility_COA * coa_3 +
      utility_FLO * flo_3 +
      utility_FOR * for_3 +
      utility_HEA * hea_3 +
      utility_DRO * dro_3 +
      utility_RAI * rai_3 +
      utility_BIO * bio_3
  )

  V_worst[["alt4"]] <- -mu_worst * (
    utility_COA * coa_4 +
      utility_FLO * flo_4 +
      utility_FOR * for_4 +
      utility_HEA * hea_4 +
      utility_DRO * dro_4 +
      utility_RAI * rai_4 +
      utility_BIO * bio_4
  )

  # If a domain was selected as best, the worst choice is among the other three
  # A no-action response ends the task after the first choice
  mnl_settings_worst <- list(
    alternatives = c(alt1 = 1, alt2 = 2, alt3 = 3, alt4 = 4),
    avail = list(alt1 = avail1, alt2 = avail2, alt3 = avail3, alt4 = avail4),
    choiceVar = w,
    utilities = V_worst,
    rows = b != 5,
    componentName = "worst"
  )

  P_bw[["choice_worst"]] <- apollo_mnl(
    mnl_settings_worst,
    functionality
  )

  # Combine the best and worst choice probabilities for each task.

  P_bw <- apollo_combineModels(
    P_bw,
    apollo_inputs,
    functionality
  )

  # Take product across observations for each respondent -----------------

  P <- apollo_panelProd(
    P_bw,
    apollo_inputs,
    functionality
  )

  # Return the probabilities in the format required by Apollo

  P <- apollo_prepareProb(
    P,
    apollo_inputs,
    functionality
  )

  return(P)
}

# 3. Set the starting values
# # # # # # # # # # # # # # #

# Start the free coefficients at zero. Fix the heat constant at zero
# and the relative scale of the worst choice at one.
starting_values <- c(
  ASC_K = 0,
  b_COA = 0, b_FLO = 0, b_FOR = 0, b_HEA = 0, b_DRO = 0, b_RAI = 0, b_BIO = 0,
  int_COA = 0, int_FLO = 0, int_FOR = 0, int_HEA = 0, int_DRO = 0, int_RAI = 0, int_BIO = 0,
  int_VAL = 0, int_FLO_VAL = 0, mu_worst = 1, abs_FOR = 0, urb_HEA = 0, int_HEA_URB = 0,
  prior_COA = 0, prior_FLO = 0, prior_FOR = 0, prior_HEA = 0,
  prior_DRO = 0, prior_RAI = 0, prior_BIO = 0, order_exp_COA = 0,
  cross_COA_FLO = 0, cross_COA_FOR = 0, cross_COA_HEA = 0,
  cross_COA_DRO = 0, cross_COA_RAI = 0, cross_COA_BIO = 0,
  cross_FLO_COA = 0, cross_FLO_FOR = 0, cross_FLO_HEA = 0,
  cross_FLO_DRO = 0, cross_FLO_RAI = 0, cross_FLO_BIO = 0,
  cross_FOR_COA = 0, cross_FOR_FLO = 0, cross_FOR_HEA = 0,
  cross_FOR_DRO = 0, cross_FOR_RAI = 0, cross_FOR_BIO = 0,
  cross_HEA_COA = 0, cross_HEA_FLO = 0, cross_HEA_FOR = 0,
  cross_HEA_DRO = 0, cross_HEA_RAI = 0, cross_HEA_BIO = 0,
  cross_DRO_COA = 0, cross_DRO_FLO = 0, cross_DRO_FOR = 0,
  cross_DRO_HEA = 0, cross_DRO_RAI = 0, cross_DRO_BIO = 0,
  cross_RAI_COA = 0, cross_RAI_FLO = 0, cross_RAI_FOR = 0,
  cross_RAI_HEA = 0, cross_RAI_DRO = 0, cross_RAI_BIO = 0,
  cross_BIO_COA = 0, cross_BIO_FLO = 0, cross_BIO_FOR = 0,
  cross_BIO_HEA = 0, cross_BIO_DRO = 0, cross_BIO_RAI = 0
)
fixed_parameters <- c("b_HEA", "mu_worst")
# Let baseline priorities and the link between coastal exposure and
# coastal protection vary by survey order.
sequence_terms <- c(
  "prior_COA", "prior_FLO", "prior_FOR", "prior_HEA",
  "prior_DRO", "prior_RAI", "prior_BIO", "order_exp_COA"
)

apollo_initialise()
apollo_control <- list(
  modelDescr = "Sequential best-worst model with a terminal no-action response",
  indivID = "ID",
  outputDirectory = model_dir,
  seed = 1234
)

# 4. Estimate the pooled model
# # # # # # # # # # # # # # # #

database <- as.data.frame(dat)
apollo_beta <- starting_values
apollo_fixed <- fixed_parameters
apollo_control$modelName <- "bws_pooled"

apollo_inputs <- apollo_validateInputs()
pooled_model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

saveRDS(pooled_model, file.path(model_dir, "pooled.rds"))

# 5. Estimate the BWS-first model
# # # # # # # # # # # # # # # # #

database <- as.data.frame(dat[dat$prior_CE == 0, ])  # Keep only respondents who did the BWS tasks first
apollo_beta <- starting_values
# Each sequence model estimates its own constants and exposure coefficients.
# The sequence terms are fixed at zero in both separate fits.
apollo_fixed <- c(fixed_parameters, sequence_terms)
apollo_control$modelName <- "bws_first"

apollo_inputs <- apollo_validateInputs()
bws_first_model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

saveRDS(bws_first_model, file.path(model_dir, "bws_first.rds"))

# 6. Estimate the coastal-experiment-first model
# # # # # # # # # # # # # # # # # # # # # # # # #

database <- as.data.frame(dat[dat$prior_CE == 1, ])  # Keep only respondents who did the coastal experiment first
apollo_beta <- starting_values
apollo_fixed <- c(fixed_parameters, sequence_terms)
apollo_control$modelName <- "bws_coastal_experiment_first"

apollo_inputs <- apollo_validateInputs()
coastal_first_model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

saveRDS(coastal_first_model, file.path(model_dir, "bws_coastal_experiment_first.rds"))
