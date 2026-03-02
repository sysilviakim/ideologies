renv::init()
install.packages("devtools")
install.packages("remotes")
library(remotes)
install_github(
  "sysilviakim/Kmisc", INSTALL_opts = c("--no-multiarch"), dependencies = TRUE
)
install_github(
  "wch/extrafont", INSTALL_opts = c("--no-multiarch"), dependencies = TRUE
)
install_github(
  "wch/fontcm", INSTALL_opts = c("--no-multiarch"), dependencies = TRUE
)
Kmisc::proj_skeleton()

# Install typically used libraries
install.packages("plyr")
install.packages("tidyverse")
install.packages("here")
install.packages("assertthat")
install.packages("janitor")
install.packages("xtable")
install.packages("styler")

# Project specific libraries
install.packages("stargazer")

renv::snapshot()