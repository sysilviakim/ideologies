source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_succinct.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

# Is supporting/opposing this issue
# Dem/liberal leaning or Rep/conservative leaning? =============================
ces_final <- ces_succinct %>%
  imap(
    ~ {
      out <- .x %>%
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
          ## Prohibit publishing IDs
          gun_background_check = if_else(
            gun_background_check == "Support", "Rep", "Dem"
          ),
          ## Increase border patrol
          immigration_patrol = if_else(
            immigration_patrol == "Support", "Rep", "Dem"
          ),
          ## Grant legal status to illegal immigrants or their children
          immigration_legal = if_else(
            immigration_legal == "Support", "Dem", "Rep"
          ),
          ## Unconditionally allow abortion
          abortion_unconditional = if_else(
            abortion_unconditional == "Support", "Dem", "Rep"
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
        )
      
      if (.y != "yr2014") {
        out <- out %>%
          mutate(
            ## Raise minimum wage
            minimum_wage = if_else(
              minimum_wage == "Support", "Dem", "Rep"
            )
          )
      }
      
      out <- out %>%
        ## Now turn Dem to 1 and Rep to 0
        mutate(
          across(
            matches(
              paste0(
                "abortion|affirmative|environment|marriage|gun|health|",
                "immigration|military|gun|police|tax|trade|wage"
              )
            ),
            ~ if_else(.x == "Dem", 1, 0)
          )
        ) %>%
        ## Create ID per survey
        mutate(ID = str_pad(row_number(), pad = "0", width = 5)) %>%
        select(ID, everything())
      return(out)
    }
  )

# PCA ==========================================================================
ces_pca <- ces_final %>%
  map(
    ~ .x %>%
      select(
        ## 5 issue areas, 13 separate survey questions
        ID, matches("^health_|^gun_|^abortion_|^environment_|^immigration_")
      ) %>%
      list(
        data = na.omit(.[-1]),
        pca = prcomp(na.omit(.[-1]), scale. = TRUE, center = TRUE)
      )
  )

## Discard 2014, use also minimum wage
ces_pca_v2 <- ces_final[-1] %>%
  map(
    ~ .x %>%
      select(
        ## 5 issue areas, 13 separate survey questions
        ID,
        matches(
          "^health_|^gun_|^abortion_|^environment_|^immigration_|^minimum_wage"
        )
      ) %>%
      list(
        data = na.omit(.[-1]),
        pca = prcomp(na.omit(.[-1]), scale. = TRUE, center = TRUE)
      )
  )

# Average per issue area =======================================================
ces_final <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        health =
          rowMeans(select(., matches("^health_")), na.rm = TRUE),
        gun =
          rowMeans(select(., matches("^gun_")), na.rm = TRUE),
        immigration =
          rowMeans(select(., matches("^immigration_")), na.rm = TRUE),
        abortion =
          rowMeans(select(., matches("^abortion_")), na.rm = TRUE),
        environment =
          rowMeans(select(., matches("^environment_")), na.rm = TRUE),
      ) %>%
      select(-matches("^health_|^gun_|^abortion_|^environment_|^immigration_"))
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
            select(
              .,
              matches("^health$|^gun$|^immigration$|^abortion$|^environment$")
            ),
            na.rm = TRUE
          ) >= 0.5 ~ "Liberal",
          rowMeans(
            select(
              .,
              matches("^health$|^gun$|^immigration$|^abortion$|^environment$")
            ),
            na.rm = TRUE
          ) < 0.5 ~ "Conservative"
        ),
        incongruity = if_else(symbolic != operational, 1, 0)
      )
  )
save(ces_final, file = here("data", "tidy", "ces_final.Rda"))

# Over-time trends =============================================================
ces_final %>%
  map(~ mean(.x$incongruity, na.rm = TRUE))

# Compare incongruity with individual issue areas ==============================
ces_final %>%
  map(
    ~ .x %>%
      group_by(incongruity) %>%
      summarise(
        health = mean(health, na.rm = TRUE),
        gun = mean(gun, na.rm = TRUE),
        immigration = mean(immigration, na.rm = TRUE),
        abortion = mean(abortion, na.rm = TRUE),
        environment = mean(environment, na.rm = TRUE),
        total_number = n()
      )
  )

## Sanity check, two issue areas (we have 6C2 = fifteen combinations)
temp <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        two_issues_mismatch = case_when(
          (health >= 0.5 & gun < 0.5) | (health < 0.5 & gun >= 0.5) ~ 1,
          (health < 0.5 & gun < 0.5) | (health >= 0.5 & gun >= 0.5) ~ 0
        )
      ) %>%
      {pretty_condprob(., "incongruity", 1, "two_issues_mismatch", 1)
       pretty_condprob(., "incongruity", 1, "two_issues_mismatch", 0)}
  )

# Cond. on two_issues_mismatch == 1, Pr(incongruity == 1) is 17.4%
# Cond. on two_issues_mismatch == 0, Pr(incongruity == 1) is 10.5%
# Cond. on two_issues_mismatch == 1, Pr(incongruity == 1) is 18.9%
# Cond. on two_issues_mismatch == 0, Pr(incongruity == 1) is 10%
# Cond. on two_issues_mismatch == 1, Pr(incongruity == 1) is 18.4%
# Cond. on two_issues_mismatch == 0, Pr(incongruity == 1) is 10.9%
# Cond. on two_issues_mismatch == 1, Pr(incongruity == 1) is 15%
# Cond. on two_issues_mismatch == 0, Pr(incongruity == 1) is 8.3%
# Cond. on two_issues_mismatch == 1, Pr(incongruity == 1) is 16%
# Cond. on two_issues_mismatch == 0, Pr(incongruity == 1) is 8.7%