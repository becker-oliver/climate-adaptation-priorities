# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Supplementary Table 1. Pooled BWS model estimates
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)

# Read the model fitted to both survey groups.
model <- readRDS(file.path(model_dir, "pooled.rds"))
fixed_parameters <- model$apollo_fixed

domains <- c(
  COA = "Coastal protection", FLO = "River flood protection",
  FOR = "Forest protection", HEA = "Protection from urban heat",
  DRO = "Drought protection", RAI = "Soil protection",
  BIO = "Biodiversity protection"
)
dom <- names(domains)

exposures <- setNames(c("coastal flood exposure", "river flood exposure", "forest degradation",
                        "heat exposure", "drought exposure", "extreme rainfall",
                        "biodiversity impairment"), dom)
# Pair each adaptation domain with the six exposures for the other domains.
pairs <- filter(expand.grid(exposure = dom, domain = dom, stringsAsFactors = FALSE),
                domain != exposure)

# Set the row order and labels for the table.
labels <- bind_rows(
  data.frame(section = "Baseline utility coefficients", parameter = c("ASC_K", paste0("b_", dom)),
             label = c("No-action alternative", unname(domains))),
  data.frame(section = "Own-domain exposure coefficients", parameter = paste0("int_", dom),
             label = unname(domains)),
  data.frame(section = "Cross-domain exposure coefficients",
             parameter = paste0("cross_", pairs$domain, "_", pairs$exposure),
             label = paste(domains[pairs$domain], "×", exposures[pairs$exposure])),
  data.frame(section = "Additional utility terms",
             parameter = c("abs_FOR", "urb_HEA", "int_HEA_URB", "int_VAL", "int_FLO_VAL"),
             label = c("Forest protection × forest absence", "Protection from urban heat × urbanization",
                       "Heat exposure × urbanization",
                       "River flood protection × centered interview day",
                       "River flood protection × exposure × centered interview day")),
  data.frame(section = "Sequence effects",
             parameter = c(paste0("prior_", dom), "order_exp_COA"),
             label = c(unname(domains), "Coastal exposure × coastal experiment first"))
)

# Report estimates, robust standard errors, z-values and p-values.
supplement <- labels |>
  mutate(
    estimate = unname(model$estimate[parameter]),
    fixed = parameter %in% fixed_parameters,
    robust_se = if_else(fixed, NA_real_, unname(model$robse[parameter])),
    z = estimate / robust_se,
    p = 2 * pnorm(-abs(z))
  ) |>
  select(section, label, parameter, estimate, robust_se, z, p, fixed)

write_csv(supplement, file.path(tables_dir, "Supplementary_Table_1.csv"))
