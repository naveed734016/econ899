#====================================================================
# ECON899: Master Replication Program
#====================================================================

# USER SETTING: Change this path only

PROJECT_ROOT = "C:/University/Fall26/ECON899/Github/econ899"

# Set project root for all subsequent programs

Sys.setenv(ECON899_ROOT = PROJECT_ROOT)

CODE_DIR = file.path(PROJECT_ROOT, "code")

setwd(PROJECT_ROOT)

# Execution order

programs = c(
  "data_cleaning_program.R",
  "data_cleaning_program2.R",
  "robustness_program.R",
  "data_analysis_program01.R",
  "appendix.R"
)

# Check that all programs exist

stopifnot(
  all(file.exists(file.path(CODE_DIR, programs)))
)

# Run each program in a separate R session

for (program in programs) {
  
  message("Running: ", program)
  
  status = system2(
    file.path(R.home("bin"), "Rscript"),
    args = c("--vanilla", shQuote(file.path(CODE_DIR, program)))
  )
  
  if (status != 0) {
    stop("Replication failed in: ", program)
  }
  
  message("Completed: ", program)
}

message("Replication completed successfully.")