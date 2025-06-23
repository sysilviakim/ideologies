source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_succinct.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))
base_match <- "^health$|^gun$|^immigration$|^abortion$|^environment$"
## load(here("data", "tidy", "ces_final.Rda"))

# Is supporting/opposing this issue
# Dem/liberal leaning or Rep/conservative leaning? =============================
ces_temp <- ces_succinct %>%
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

# Average per issue area =======================================================
ces_additive <- ces_temp %>%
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
          rowMeans(select(., matches("^environment_")), na.rm = TRUE)
      )
  )

ces_additive %>%
  map_dbl(~ mean(.$health, na.rm = TRUE))
ces_additive %>%
  map_dbl(~ mean(.$gun, na.rm = TRUE))
ces_additive %>%
  map_dbl(~ mean(.$immigration, na.rm = TRUE))
ces_additive %>%
  map_dbl(~ mean(.$abortion, na.rm = TRUE))
ces_additive %>%
  map_dbl(~ mean(.$environment, na.rm = TRUE))
ces_additive[-1] %>%
  map_dbl(~ mean(.$minimum_wage, na.rm = TRUE))

# Define mismatch/incongruence based on additive index =========================
ces_additive <- ces_additive %>%
  map(
    ~ .x %>%
      mutate(
        ## Additive
        operational_score =
          rowMeans(select(., matches(base_match)), na.rm = TRUE),
        operational = case_when(
          operational_score >= 0.5 ~ "Liberal",
          operational_score < 0.5 ~ "Conservative"
        ),
        inc_additive = if_else(symbolic != operational, 1, 0),
        inc_additive_pid = case_when(
          operational_score >= 0.5 & pid3 == "Republican" |
            operational_score < 0.5 & pid3 == "Democrat" ~ 1,
          operational_score >= 0.5 & pid3 == "Democrat" |
            operational_score < 0.5 & pid3 == "Republican" ~ 0
        ),
        ## Version 2 of additive that includes minimum wage
        operational_score_v2 = rowMeans(
          select(., matches(paste0(base_match, "|^minimum_wage"))),
          na.rm = TRUE
        ),
        operational_v2 = case_when(
          operational_score_v2 >= 0.5 ~ "Liberal",
          operational_score_v2 < 0.5 ~ "Conservative"
        ),
        inc_additive_v2 = if_else(symbolic != operational_v2, 1, 0),
        inc_additive_pid_v2 = case_when(
          operational_score_v2 >= 0.5 & pid3 == "Republican" |
            operational_score_v2 < 0.5 & pid3 == "Democrat" ~ 1,
          operational_score_v2 >= 0.5 & pid3 == "Democrat" |
            operational_score_v2 < 0.5 & pid3 == "Republican" ~ 0
        )
      )
  )

# IRT ==========================================================================
## MCMCpack too large data, use mirt
# ces_irt <- ces_additive %>%
#   bind_rows(.id = "year") %>%
#   select(
#     ID, year,
#     ## health, gun, immigration, abortion, environment
#     matches(paste0(setdiff(issue_areas, "minimum_wage"), collapse = "|"))
#   ) %>%
#   list(
#     data = na.omit(.),
#     irt = mirt(
#       na.omit(.[-c(1, 2)]), 1, itemtype = "Rasch",
#       method = "EM", verbose = TRUE
#     )
#   )

## hierarchical
ces_irt <- ces_additive %>%
  bind_rows(.id = "year") %>%
  select(
    ID, year,
    matches(paste0(setdiff(issue_areas, "minimum_wage"), collapse = "|"))
  )

temp <- ces_irt[-c(1, 2)]
model <- '
  # First order
  Health = 1,
  Gun = 2-3
  Abortion = 4-6
  Environment = 7-10
  Immigration = 11
  
  # Second order
  category = c(Health, Gun, Abortion, Environmen,t Immigration)
'
mod <- mirt.model(model)
fit <- bfactor(temp, mod, itemtype = "2PL", QMC = TRUE)
bfactor_fscores <- fscores(fit, full.scores.SE = TRUE, QMC = TRUE)

# ces_irt$data %>%
#   group_by(year) %>% 
#   ## count the number of rows where all is zero
#   summarise(
#     full_dem = sum(rowSums(across(matches(paste0(issue_areas, collapse = "|")))) == 0),
#     full_rep = sum(rowSums(across(matches(paste0(issue_areas, collapse = "|")))) == 1)
#   )

ces_irt <- bind_cols(
  ces_irt,
  as_tibble(bfactor_fscores)
) %>%
  select(ID, year, G, SE_G)

## Final dataframe
ces_final <- ces_additive %>%
  imap(
    ~ left_join(.x, ces_irt %>% filter(year == .y), by = "ID") %>%
      select(ID, year, G, SE_G, operational_score, everything()) 
  )
  
save(ces_final, file = here("data", "tidy", "ces_final.Rda"))

# Over-time trends =============================================================
ces_final %>%
  map_dbl(~ mean(.x$inc_additive, na.rm = TRUE))

## Additives -------------------------------------------------------------------
## Draw line plot of averages with 95% confidence interval and errorbar of p
## Four versions
p <- overtime_viz(ces_final, "inc_additive")
pdf(here("fig", "inc_additive_over_time.pdf"), width = 4, height = 3)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_additive_v2")
pdf(here("fig", "inc_additive_over_time_v2.pdf"), width = 4, height = 3)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_additive_pid")
pdf(here("fig", "inc_additive_pid_over_time.pdf"), width = 4, height = 3)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_additive_pid_v2")
pdf(here("fig", "inc_additive_pid_over_time_v2.pdf"), width = 4, height = 3)
print(p)
dev.off()

## Time trends by partisanship
p <- overtime_viz(ces_final, "inc_additive", "pid3")
pdf(here("fig", "inc_additive_over_time_by_pid3.pdf"), width = 4, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_additive_v2", "pid3")
pdf(here("fig", "inc_additive_over_time_by_pid3_v2.pdf"), width = 4, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_additive_pid", "pid3")
pdf(here("fig", "inc_additive_pid_over_time_by_pid3.pdf"), width = 4, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_additive_pid_v2", "pid3")
pdf(here("fig", "inc_additive_pid_over_time_by_pid3_v2.pdf"), width = 4, height = 4)
print(p)
dev.off()

## IRT -------------------------------------------------------------------------
overtime_viz(ces_final, "SE_G") + scale_y_continuous(limits = c(0.25, 0.75))
overtime_viz(ces_final, "SE_G", "pid3") + scale_y_continuous(limits = c(0.25, 0.75))

# Compare inc_additive with individual issue areas ==============================
p_list <- area_diff_viz(ces_final, "inc_additive")
pdf(here("fig", "inc_additive_diff_by_area.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

p_list <- area_diff_viz(ces_final, "inc_additive_v2")
pdf(here("fig", "inc_additive_diff_by_area_v2.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

p_list <- area_diff_viz(ces_final, "inc_additive_pid")
pdf(here("fig", "inc_additive_pid_diff_by_area.pdf"), width = 8, height = 6)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 3, ncol = 2))
dev.off()

p_list <- area_diff_viz(ces_final, "inc_additive_pid_v2")
pdf(here("fig", "inc_additive_pid_diff_by_area_v2.pdf"), width = 8, height = 6)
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
temp <- issue_areas %>%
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

temp <- issue_areas %>%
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

temp <- issue_areas %>%
  map(
    ~ {
      message("For ", .x, ":")
      if (.x == "minimum_wage") {
        ces_final[-1] %>%
          map(
            function(x) {
              x <- x %>% filter(pid3 == "Democrat")
              pretty_condprob(x, .x, 0, "inc_additive", 0)
              pretty_condprob(x, .x, 0, "inc_additive", 1)
            }
          )
      } else {
        ces_final %>%
          map(
            function(x) {
              x <- x %>% filter(pid3 == "Democrat")
              pretty_condprob(x, .x, 0, "inc_additive", 0)
              pretty_condprob(x, .x, 0, "inc_additive", 1)
            }
          )
      }
      message("")
    }
  )

temp <- issue_areas %>%
  map(
    ~ {
      message("For ", .x, ":")
      if (.x == "minimum_wage") {
        ces_final[-1] %>%
          map(
            function(x) {
              x <- x %>% filter(pid3 == "Republican")
              pretty_condprob(x, .x, 1, "inc_additive", 0)
              pretty_condprob(x, .x, 1, "inc_additive", 1)
            }
          )
      } else {
        ces_final %>%
          map(
            function(x) {
              x <- x %>% filter(pid3 == "Republican")
              pretty_condprob(x, .x, 1, "inc_additive", 0)
              pretty_condprob(x, .x, 1, "inc_additive", 1)
            }
          )
      }
      message("")
    }
  )

