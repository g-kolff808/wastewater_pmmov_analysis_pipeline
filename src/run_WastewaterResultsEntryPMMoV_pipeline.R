###############################################################################
# Wastewater PMMoV Processing Pipeline
#
# This script orchestrates the full preprocessing pipeline for the
# WastewaterResultsEntryPMMoV dataset. It sequentially executes the following
# stages:
#
#   1. Standardization:
#        - Harmonises column names, units, and formats
#        - Produces a standardized PMMoV dataset
#
#   2. Cleaning:
#        - Corrects known date errors
#        - Removes rows with missing or invalid values
#        - Removes duplicate dates per site
#        - Excludes biased aggregate locations and sparsely sampled sites
#        - Augments the dataset with copies_per_day_per_person
#        - Retains only complete observations
#
#   3. Quality Control (QC):
#        - Applies site-level inclusion criteria based on:
#            * temporal coverage
#            * sampling frequency
#            * sampling regularity
#            * regional site availability
#        - Outputs a QC-filtered dataset suitable for analysis
#
#   4. Normalization:
#        - Applies PMMoV-based normalization methods
#        - Produces normalized SARS-CoV-2 wastewater signals
#
#   5. Final augmentation:
#        - Joins copies_per_day_per_person from ww_data_all.csv
#        - Produces the final normalized PMMoV dataset
#
# Each stage is implemented as a standalone R script and is executed in order.
# The pipeline stops immediately if any stage fails.
#
# This script should be run from the project root directory.
#
# Outputs are written to the datasets/ directory by each stage-specific script.
###############################################################################

cat("Starting Wastewater PMMoV processing pipeline...\n\n")

pipeline_scripts <- file.path("src", c(
  "standardization_WastewaterResultsEntryPMMoV.R",
  "cleaning_WastewaterResultsEntryPMMoV.R",
  "qc_WastewaterResultsEntryPMMoV.R",
  "PMMoV_norm.R",
  "calculate_copies_per_person_per_day.R"
)
)

for (script in pipeline_scripts) {
  cat("Running:", script, "...\n")
  
  if (!file.exists(script)) {
    stop("Pipeline halted: script not found -> ", script)
  }
  
  tryCatch(
    {
      source(script, echo = TRUE)
      cat("Completed:", script, "\n\n")
    },
    error = function(e) {
      stop(
        "Pipeline halted due to error in ", script, ":\n",
        conditionMessage(e)
      )
    }
  )
}

cat("Pipeline completed successfully.\n")

