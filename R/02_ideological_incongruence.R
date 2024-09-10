source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_succinct.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

# Is supporting/opposing this issue
# Dem/liberal leaning or Rep/conservative leaning? =============================
ces_final <- ces_succinct %>%
  map(
    ~ .x %>%
      mutate(
        ## Repeal entire Affordable Care Act
        health_repeal_aca = if_else(
          health_repeal_aca == "Support", "Rep", "Dem"
        ),
        ## Ban assault rifles
        gun_ban_rifles = if_else(
          gun_ban_rifles == "Support", "Dem", "Rep"
        ),
        ## Obtain concealed-carry permit easily
        gun_concealed_carry = if_else(
          gun_concealed_carry == "Support", "Rep", "Dem"
        ),
        ## Unconditionally allow abortion
        abortion_unconditional = if_else(
          abortion_unconditional == "Support", "Dem", "Rep"
        ),
        ## Only in emergency situation ---> check?
        abortion_emergency = if_else(
          abortion_emergency == "Support", "Rep", "Dem"
        ),
        ## Prohibit all after 20w ---> check?
        abortion_20weeks = if_else(
          abortion_20weeks == "Support", "Rep", "Dem"
        ),
        ## Allow employers to decline coverage of abortions in insurance
        abortion_insurance = if_else(
          abortion_insurance == "Support", "Rep", "Dem"
        ),
        ## Prohibit the expenditure of funds by federal law for any abortion
        abortion_expenditure = if_else(
          abortion_expenditure == "Support", "Rep", "Dem"
        ),
        ## Regulate carbon dioxide emissions
        environment_emissions = if_else(
          environment_emissions == "Support", "Dem", "Rep"
        ),
        ## Require that each state use a minimum amount of renewable fuels
        environment_renewable = if_else(
          environment_renewable == "Support", "Dem", "Rep"
        ),
        ## Strengthen the EPA's enforcement of the Clean Air Act/Clean Water Act
        environment_clean = if_else(
          environment_clean == "Support", "Dem", "Rep"
        ),
        ## Raise the average fuel efficiency for all cars/trucks
        environment_efficiency = if_else(
          environment_efficiency == "Support", "Dem", "Rep"
        )
      ) %>%
      ## Now turn Dem to 1 and Rep to 0
      mutate(
        across(
          matches(
            paste0(
              "abortion|affirmative|environment|marriage|gun|health|",
              "immigration|military|gun|police|tax|trade"
            )
          ),
          ~ if_else(.x == "Dem", 1, 0)
        )
      )
  )

# Average per issue area =======================================================
ces_final <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        ## Only one variable
        health = rowMeans(select(., matches("^health_")), na.rm = TRUE),
        gun = rowMeans(select(., matches("^gun_")), na.rm = TRUE),
        abortion = rowMeans(select(., matches("^abortion_")), na.rm = TRUE),
        environment =
          rowMeans(select(., matches("^environment_")), na.rm = TRUE),
      ) %>%
      select(-matches("^health_|^gun_|^abortion_|^environment_"))
  )

ces_final %>%
  map_dbl(~ mean(.$health, na.rm = TRUE))
ces_final %>%
  map_dbl(~ mean(.$gun, na.rm = TRUE))
ces_final %>%
  map_dbl(~ mean(.$abortion, na.rm = TRUE))
ces_final %>%
  map_dbl(~ mean(.$environment, na.rm = TRUE))

# Define mismatch/incongruity ==================================================
ces_final <- ces_final %>%
  map(
    ~ .x %>%
      ## Deal with only partisans
      ## filter(ideo7 %in% c("Not sure", "Middle of the Road")) %>%
      ## Symbolic Dem or Rep: create ideo
      mutate(
        operational = case_when(
          rowMeans(
            select(., matches("^health$|^gun$|^abortion$|^environment$")),
            na.rm = TRUE
          ) >= 0.5 ~ "Liberal",
          rowMeans(
            select(., matches("^health$|^gun$|^abortion$|^environment$")),
            na.rm = TRUE
          ) < 0.5 ~ "Conservative"
        ),
        incongruity = if_else(symbolic != operational, 1, 0)
      )
  )

## Descriptives? Roughly 16-20%
ces_final %>%
  map(~ round(prop.table(table(.x$incongruity)), digits = 2))

ces_final %>%
  map(~ round(prop.table(table(.x$incongruity, .x$pid2)), digits = 2))

## Conditional probability statements?
temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid2", "Democrat"))

# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 12.5%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 13%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 9%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 7.3%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 8.5%

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid2", "Republican"))

# Cond. on pid2 == Republican, Pr(incongruity == 1) is 14.2%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 15%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 15.9%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 16.2%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 16.3%

save(ces_final, file = here("data", "tidy", "ces_final.Rda"))
