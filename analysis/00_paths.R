# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Set the folders used by the analysis scripts
#
# Run this once from the replication folder before running the analysis.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

data_dir <- "data"
indicator_dir <- file.path(data_dir, "indicators")
boundary_file <- file.path(data_dir, "plz-5stellig.geojson")

output_dir <- "output"
intermediate_dir <- file.path(output_dir, "intermediate")
model_dir <- file.path(output_dir, "models")
tables_dir <- file.path(output_dir, "tables")
figures_dir <- file.path(output_dir, "figures")

for (folder in c(intermediate_dir, model_dir, tables_dir, figures_dir)) {
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
}
