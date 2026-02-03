# run_all.R
# Master script to run the full analysis pipeline
# Usage: Rscript run_all.R
# Don't call library(here) just yet as it'll create package conflicts

# Setup logging
dir.create("logs", showWarnings = FALSE)
log_file <- file.path(
  "logs",
  paste0("run_all_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log")
)
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE) # split=TRUE sends output to both console and file
sink(log_con, type = "message", append = TRUE)
on.exit(
  {
    sink(type = "message")
    sink()
    close(log_con)
    message("Log saved to ", log_file)
  },
  add = TRUE
)

message("Running analysis pipeline...")
message("Log file: ", log_file)

# Sequential data preparation (scripts 01-02 must run in order)
source(here::here("R", "01_export_clean_ces.R"))
message("Finished 01_export_clean_ces.R")

source(here::here("R", "02_ideological_incongruence.R"))
message("Finished 02_ideological_incongruence.R")

# Parallel execution of independent analysis scripts (03-05)
# These all depend only on ces_final.Rda from script 02
library(parallel)

# Detect available cores (use n-1 to leave one for system)
n_cores <- min(3, detectCores() - 1)

if (n_cores > 1 && !interactive()) {
  # Parallel execution for batch mode
  message("Running scripts 03-05 in parallel with ", n_cores, " cores...")

  cl <- makeCluster(n_cores)

  # Export necessary environment
  clusterExport(cl, varlist = character(0))

  # Run scripts in parallel
  scripts <- c(
    here::here("R", "03_determinants.R"),
    here::here("R", "04_issue_level_incongruence.R"),
    here::here("R", "05_appendix.R")
  )

  parLapply(cl, scripts, function(script) {
    tryCatch(
      {
        source(script)
        message("Finished ", basename(script))
      },
      error = function(e) {
        message("Error in ", basename(script), ": ", e$message)
      }
    )
  })

  stopCluster(cl)
  message("Parallel execution complete.")
} else {
  # Sequential execution for interactive mode or single core
  message("Running scripts 03-05 sequentially...")
  source(here::here("R", "03_determinants.R"))
  message("Finished 03_determinants.R")

  source(here::here("R", "04_issue_level_incongruence.R"))
  message("Finished 04_issue_level_incongruence.R")

  source(here::here("R", "05_appendix.R"))
  message("Finished 05_appendix.R")
}
