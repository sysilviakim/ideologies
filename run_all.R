# run_all.R
# Master script to run the full analysis pipeline
# Don't call library(here) just yet as it'll create package conflicts

source(here::here("R", "01_export_clean_ces.R"))
source(here::here("R", "02_ideological_incongruence.R"))
source(here::here("R", "03_determinants.R"))
source(here::here("R", "04_strucchange_and_overtime.R"))
source(here::here("R", "05_issue_level_incongruence.R"))
source(here::here("R", "06_appendix.R"))
