# Main entry point for the Swiss Statistical Society survey analyses.
# Run this file from the repository root after restoring the R environment.
# The public configuration uses synthetic survey responses only.

source("src/01_config.R")
source("src/02_cleaning.R")
source("src/03_helpers.R")
source("src/03b_table_helpers.R")
source("src/06_tables.R")
source("src/07_tables_derived_variables.R")
source("src/04_plots_basic.R")
source("src/05_plots_advanced.R")
source("src/08_word_generation.R")
source("src/09_publication_extras.R")
