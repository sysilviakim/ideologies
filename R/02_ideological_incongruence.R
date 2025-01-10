source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_succinct.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))
base_match <- "^health$|^gun$|^immigration$|^abortion$|^environment$"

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
          # gun_background_check = if_else(
          #   gun_background_check == "Support", "Rep", "Dem"
          # ),
          ## Increase border patrol
          # immigration_patrol = if_else(
          #   immigration_patrol == "Support", "Rep", "Dem"
          # ),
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
# ces_pca <- ces_final %>%
#   map(
#     ~ .x %>%
#       select(
#         ## 5 issue areas, 13 separate survey questions
#         ID, matches(gsub("\\$", "", base_match))
#       ) %>%
#       list(
#         data = na.omit(.[-1]),
#         pca = prcomp(na.omit(.[-1]), scale. = TRUE, center = TRUE)
#       )
#   )
# 
# ## Discard 2014, use also minimum wage
# ces_pca_v2 <- ces_final[-1] %>%
#   map(
#     ~ .x %>%
#       select(
#         ## 5 issue areas, 13 separate survey questions
#         ID,
#         matches(paste0(gsub("\\$", "", base_match), "|minimum_wage"))
#       ) %>%
#       list(
#         data = na.omit(.[-1]),
#         pca = prcomp(na.omit(.[-1]), scale. = TRUE, center = TRUE)
#       )
#   )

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
        # minwage =
        #   rowMeans(select(., matches("^minimum_wage")), na.rm = TRUE)
      ) # %>%
    # select(-matches(gsub("\\$", "_", base_match)))
  )

ces_final %>%
  map_dbl(~ mean(.$health, na.rm = TRUE))
ces_final %>%
  map_dbl(~ mean(.$gun, na.rm = TRUE))
ces_final %>%
  map_dbl(~ mean(.$immigration, na.rm = TRUE))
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
        operational_score =
          rowMeans(select(., matches(base_match)), na.rm = TRUE),
        operational = case_when(
          operational_score >= 0.5 ~ "Liberal",
          operational_score < 0.5 ~ "Conservative"
        ),
        incongruity = if_else(symbolic != operational, 1, 0),
        incongruity_pid = case_when(
          operational_score >= 0.5 & pid3 == "Republican" |
            operational_score < 0.5 & pid3 == "Democrat" ~ 1,
          operational_score >= 0.5 & pid3 == "Democrat" |
            operational_score < 0.5 & pid3 == "Republican" ~ 0
        ),
        ## Version 2 that includes minimum wage
        operational_score_v2 = rowMeans(
          select(., matches(paste0(base_match, "|^minimum_wage"))),
          na.rm = TRUE
        ),
        operational_v2 = case_when(
          operational_score_v2 >= 0.5 ~ "Liberal",
          operational_score_v2 < 0.5 ~ "Conservative"
        ),
        incongruity_v2 = if_else(symbolic != operational_v2, 1, 0),
        incongruity_pid_v2 = case_when(
          operational_score_v2 >= 0.5 & pid3 == "Republican" |
            operational_score_v2 < 0.5 & pid3 == "Democrat" ~ 1,
          operational_score_v2 >= 0.5 & pid3 == "Democrat" |
            operational_score_v2 < 0.5 & pid3 == "Republican" ~ 0
        )
      )
  )
save(ces_final, file = here("data", "tidy", "ces_final.Rda"))

# Over-time trends =============================================================
ces_final %>%
  map_dbl(~ mean(.x$incongruity, na.rm = TRUE))

## Draw line plot of averages with 95% confidence interval and errorbar of p
## Four versions
p <- overtime_viz(ces_final, "incongruity")
pdf(here("fig", "incongruity_over_time.pdf"), width = 5, height = 3)
print(p)
dev.off()

p <- overtime_viz(ces_final, "incongruity_v2")
pdf(here("fig", "incongruity_over_time_v2.pdf"), width = 4, height = 3)
print(p)
dev.off()

p <- overtime_viz(ces_final, "incongruity_pid")
pdf(here("fig", "incongruity_pid_over_time.pdf"), width = 5, height = 3)
print(p)
dev.off()

p <- overtime_viz(ces_final, "incongruity_pid_v2")
pdf(here("fig", "incongruity_pid_over_time_v2.pdf"), width = 5, height = 3)
print(p)
dev.off()

## Time trends by partisanship
p <- overtime_viz(ces_final, "incongruity", "pid3")
pdf(here("fig", "incongruity_over_time_by_pid3.pdf"), width = 5, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "incongruity_v2", "pid3")
pdf(here("fig", "incongruity_over_time_by_pid3_v2.pdf"), width = 4, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "incongruity_pid", "pid3")
pdf(here("fig", "incongruity_pid_over_time_by_pid3.pdf"), width = 5, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "incongruity_pid_v2", "pid3")
pdf(here("fig", "incongruity_pid_over_time_by_pid3_v2.pdf"), width = 5, height = 4)
print(p)
dev.off()

# Compare incongruity with individual issue areas ==============================
p_list <- area_diff_viz(ces_final, "incongruity")
pdf(here("fig", "incongruity_diff_by_area.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

p_list <- area_diff_viz(ces_final, "incongruity_v2")
pdf(here("fig", "incongruity_diff_by_area_v2.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

p_list <- area_diff_viz(ces_final, "incongruity_pid")
pdf(here("fig", "incongruity_pid_diff_by_area.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

p_list <- area_diff_viz(ces_final, "incongruity_pid_v2")
pdf(here("fig", "incongruity_pid_diff_by_area_v2.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

# Conditional probabilities ====================================================
## Some interesting patterns
## Liberal + support repealing the Affordable Care Act
ces_final %>%
  map(
    ~ {
      .x %>%
        group_by(symbolic) %>%
        filter(!is.na(symbolic)) %>%
        summarise(
          health = mean(health, na.rm = TRUE),
          gun = mean(gun, na.rm = TRUE),
          immigration = mean(immigration, na.rm = TRUE),
          abortion = mean(abortion, na.rm = TRUE),
          environment = mean(environment, na.rm = TRUE),
          minimum_wage = if (any("minimum_wage" %in% names(.x))) {
            mean(minimum_wage, na.rm = TRUE)
          } else {
            NA
          }
        )
    }
  )

## Sanity check
temp <- ces_final %>%
  imap(
    ~ {
      message(paste0("For year ", gsub("yr", "", .y), ": "))
      pretty_condprob(.x, "health_repeal_aca", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "gun_ban_rifles", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "gun_concealed_carry", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "immigration_legal", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "abortion_unconditional", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "abortion_insurance", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "abortion_expenditure", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_emissions", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_renewable", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_clean", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_efficiency", 0, "symbolic", "Liberal")
      if (.y != "yr2014") {
        pretty_condprob(.x, "minimum_wage", 0, "symbolic", "Liberal")
      }
      message("")
    }
  )

## Align by issue areas to see over-time trends
temp <- c(
  "health_repeal_aca", "gun_ban_rifles", "gun_concealed_carry",
  "immigration_legal", "abortion_unconditional", "abortion_insurance",
  "abortion_expenditure", "environment_emissions", "environment_renewable",
  "environment_clean", "environment_efficiency", "minimum_wage"
) %>%
  map(
    ~ {
      message("For ", .x, ":")
      if (.x == "minimum_wage") {
        ces_final[-1] %>%
          map(
            function(x) pretty_condprob(x, .x, 0, "symbolic", "Liberal")
          )
      } else {
        ces_final %>%
          map(
            function(x) pretty_condprob(x, .x, 0, "symbolic", "Liberal")
          )
      }
      message("")
    }
  )
