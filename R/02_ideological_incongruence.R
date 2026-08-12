source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_succinct.Rda"))
load(here("data", "tidy", "crosswalk.Rda"))
base_match <- "^health$|^gun$|^immigration$|^abortion$|^environment$"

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
          # abortion_insurance = if_else(
          #   abortion_insurance == "Support", "Rep", "Dem"
          # ),
          ## Prohibit the expenditure of funds by federal law for any abortion
          # abortion_expenditure = if_else(
          #   abortion_expenditure == "Support", "Rep", "Dem"
          # ),
          ## Regulate carbon dioxide emissions
          environment_emissions = if_else(
            environment_emissions == "Support", "Dem", "Rep"
          ),
          ## Require that each state use a minimum amount of renewable fuels
          environment_renewable = if_else(
            environment_renewable == "Support", "Dem", "Rep"
          ),
          ## Strengthen EPA's enforcement of Clean Air Act/Clean Water Act
          environment_clean = if_else(
            environment_clean == "Support", "Dem", "Rep"
          )
          ## Raise the average fuel efficiency for all cars/trucks
          # environment_efficiency = if_else(
          #   environment_efficiency == "Support", "Dem", "Rep"
          # )
        )

      # if (.y != "yr2014") {
      #   out <- out %>%
      #     mutate(
      #       ## Raise minimum wage
      #       minimum_wage = if_else(
      #         minimum_wage == "Support", "Dem", "Rep"
      #       )
      #     )
      # }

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
        select(
          ID,
          matches("^health_"), matches("^gun_"), matches("^immigration_"),
          matches("^abortion_"), matches("^environment_"),
          everything()
        ) %>%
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
          pure = case_when(
            rowSums(across(all_of(issue_selected))) == length(issue_selected) ~ 1,
            rowSums(across(all_of(issue_selected))) == 0 ~ -1,
            TRUE ~ 0
          )
        )
      return(out)
    }
  )

ces_temp %>% map(~ table(.x$pure))

# IRT ==========================================================================
ces_irt <- ces_temp %>%
  map(~ .x %>% select(ID, matches(paste0(issue_selected, collapse = "|")))) %>%
  bind_rows(.id = "year") %>%
  select(ID, year, matches(paste0(issue_selected, collapse = "|")))

temp <- ces_irt[-c(1, 2)]

## The test too short (8 items) for bfactor
## Originally used SE_G from bfactor but not appropriate metric for consistency
## Use Drasgow Levine Williams 1985 instead? mirt::personfit output is...

# model <- '
#   # First order
#   Health = 1,
#   Gun = 2-3
#   Abortion = 4
#   Environment = 5-7
#   Immigration = 8
#
#   # Second order
#   category = c(Health, Gun, Abortion, Environment, Immigration)
# '
# mod <- mirt.model(model)
# fit <- bfactor(temp, mod, itemtype = "2PL", QMC = TRUE)
# bfactor_fscores <- fscores(fit, full.scores.SE = TRUE, QMC = TRUE)

## MCMCpack too large; allocate vector issue
# set.seed(1234)
# fit <- MCMCirt1d(
#   as.matrix(temp),
#   mcmc = 10000,
#   burnin = 2000,
#   store.item = TRUE,
#   verbose = 100,
#   seed = 1234
# )

## No imputation; pairwise
## Short test; use lzstar, but also estimate lz for robustness checks
lz_out <- PerFit.PFS(
  as.matrix(temp),
  method = c("lz", "lzstar"), simplified = FALSE
)
save(lz_out, file = here("data", "tidy", "ces_irt_lz.Rda"))

## Compute test information for downstream use
fit <- mirt(as.matrix(temp), 1, itemtype = "2PL")
tif_theta <- testinfo(fit, Theta = lz_out[[2]]$Ability)

ces_irt <- bind_cols(
  ces_irt,
  tibble(
    lz = lz_out[[1]]$PFscores$PFscores,
    lzstar = lz_out[[2]]$PFscores$PFscores,
    ability_lz = lz_out[[1]]$Ability,
    ability_lzstar = lz_out[[2]]$Ability,
    tif_theta = tif_theta
  )
) %>%
  select(
    ID, year, tif_theta, ## F1, SE_F1, F1_map, SE_F1_map,
    contains("lz"), contains("ability")
  )

## Final dataframe
ces_final <- ces_temp %>%
  imap(
    ~ left_join(.x, ces_irt %>% filter(year == .y), by = "ID") %>%
      mutate(
        ## Negative value of PFscores
        negative_lz = -lz,
        negative_lzstar = -lzstar,
        ## Flagged with threshold
        inc_lz = if_else(lz < -1.645, 1, 0),
        inc_lzstar = if_else(lzstar < -1.645, 1, 0)
      ) %>%
      select(ID, year, everything())
  )

## Density: much more clustered, compared to mirt estimates?
p_list <- ces_final %>%
  map(
    ~ .x %>%
      filter(!is.na(pid3)) %>%
      ggplot(aes(x = ability_lzstar, color = pid3, fill = pid3)) +
      geom_histogram(
        aes(y = after_stat(density)),
        alpha = 0.3,
        position = "identity",
        bins = 50
      ) +
      # geom_density(alpha = 0.3) +
      labs(
        x = "",
        ## IRT Scores for Operational Ideology
        y = "Density"
      ) +
      theme_minimal() +
      scale_color_manual(values = pid3_color) +
      scale_fill_manual(values = pid3_color) +
      theme(
        text = element_text(family = "Times New Roman"), # <--- 폰트 패밀리 명시
        plot.title = element_text(family = "Times New Roman"),
        legend.position = "bottom") +
      ggtitle(paste0("Year: ", gsub("yr", "", unique(.x$year))))
  )

pdf(here("fig", "irt_density.pdf"), width = 7, height = 5)
print(Kmisc::grid_arrange_shared_legend(list = p_list, nrow = 2, ncol = 3))
dev.off()

# Latent class =================================================================
ces_lca <- ces_final %>%
  map(
    ~ .x %>%
      select(
        health_repeal_aca, gun_ban_rifles,
        gun_concealed_carry, immigration_legal,
        abortion_unconditional, ## abortion_insurance, abortion_expenditure,
        environment_emissions, environment_renewable,
        environment_clean, ## environment_efficiency,
        ID, pid7, ideo7, age, gender, educ,
        race, income, religion, newsint, state,
        symbolic, pid3, pure ## No pid2; otherwise, Independents all dropped
      ) %>%
      ## na.omit conditions on the demographic covariates even though
      ## lca_basic uses only the eight policy items; this drops 32--89
      ## respondents per wave (0.1--0.2% of the policy+symbolic-complete
      ## sample, mostly income/newsint nonresponse). Documented in SI
      ## app:lca-selection.
      na.omit() %>%
      mutate(across(health_repeal_aca:environment_clean, ~ .x + 1)) %>%
      mutate(across(health_repeal_aca:state, ~ as.integer(as.numeric(.x))))
  )

set.seed(1234)
lca_basic <- ces_lca %>%
  map(
    ~ poLCA(
      cbind(
        health_repeal_aca, gun_ban_rifles,
        gun_concealed_carry, immigration_legal,
        abortion_unconditional, ## abortion_insurance, abortion_expenditure,
        environment_emissions, environment_renewable,
        environment_clean ## , environment_efficiency
      ) ~ 1,
      data = .x,
      nclass = 2
    )
  )

set.seed(1234)
lca_covariates <- ces_lca %>%
  map(
    ~ poLCA(
      cbind(
        health_repeal_aca, gun_ban_rifles,
        gun_concealed_carry, immigration_legal,
        abortion_unconditional, ## abortion_insurance, abortion_expenditure,
        environment_emissions, environment_renewable,
        environment_clean ## , environment_efficiency
      ) ~
        ## pid7?
        age + gender + educ + race + income +
        religion + newsint + state,
      data = .x,
      nclass = 2
    )
  )

ces_lca <- ces_lca %>%
  ## Paste predclass from both lca runs
  ## use mutate
  imap(
    ~ {
      out <- .x %>%
        mutate(
          predclass_basic = lca_basic[[.y]]$predclass,
          predclass_covariates = lca_covariates[[.y]]$predclass
        ) %>%
        mutate(across(health_repeal_aca:environment_clean, ~ .x - 1))

      assert_that(out %>% filter(pure == 1) %>% nrow() > 0)
      assert_that(out %>% filter(pure == -1) %>% nrow() > 0)

      anchor_basic <- anchor_lca_class(out$predclass_basic, out$pure)
      anchor_covariates <- anchor_lca_class(out$predclass_covariates, out$pure)

      ## If pure == 1 and predclass_basic == 1, then
      ## create predbasic_label "Liberal"
      ## Vice versa

      out <- out %>%
        mutate(
          operational_basic = case_when(
            predclass_basic == anchor_basic ~ "Liberal",
            predclass_basic != anchor_basic ~ "Conservative"
          ),
          operational_covariates = case_when(
            predclass_covariates == anchor_covariates ~ "Liberal",
            predclass_covariates != anchor_covariates ~ "Conservative"
          ),
          inc_lca_basic = case_when(
            symbolic != operational_basic ~ 1,
            symbolic == operational_basic ~ 0
          ),
          inc_lca_covariates = case_when(
            symbolic != operational_covariates ~ 1,
            symbolic == operational_covariates ~ 0
          ),
          pid2 = case_when(
            ## grepl("Democrat", pid7) ~ "Democrat",
            pid7 %in% c(1, 2, 3) ~ "Democrat",
            ## grepl("Republican", pid7) ~ "Republican"
            pid7 %in% c(5, 6, 7) ~ "Republican"
          )
        )
    }
  )
save(ces_lca, file = here("data", "tidy", "ces_lca.Rda"))

## add necessary variables
ces_final <- map(ces_final, ~ .x %>% mutate(ID = as.integer(ID)))
ces_final <- map2(
  ces_final, ces_lca,
  ~ left_join(
    .x,
    .y %>%
      select(
        ID,
        inc_lca_basic, operational_basic, predclass_basic,
        inc_lca_covariates, operational_covariates, predclass_covariates
      ),
    by = "ID"
  )
)
save(ces_final, file = here("data", "tidy", "ces_final.Rda"))

## Sanity check: pure vs. all metrics
ces_final %>%
  map(
    ~ .x %>%
      group_by(pure) %>%
      summarise(
        ability_lz = mean(ability_lz), ability_lzstar = mean(ability_lzstar),
        inc_lz = mean(inc_lz, na.rm = TRUE),
        inc_lzstar = mean(inc_lzstar, na.rm = TRUE),
        negative_lz = mean(negative_lz, na.rm = TRUE),
        negative_lzstar = mean(negative_lzstar, na.rm = TRUE),
        inc_lca_basic = mean(inc_lca_basic, na.rm = TRUE),
        inc_lca_covariates = mean(inc_lca_covariates, na.rm = TRUE)
      )
  )

# Over-time trends =============================================================
## Within operational ideology (pid3 versions for main paper and SI)
p <- overtime_viz(ces_final, "inc_lz", "pid3", nudge_y = 0.004) +
  scale_y_continuous(limits = c(0, 0.015))
pdf(here("fig", "inc_pf_lz_pid3.pdf"), width = 7, height = 4)
print(p)
dev.off()

p <- overtime_viz(ces_final, "inc_lzstar", "pid3", nudge_y = 0) +
  scale_y_continuous(
    limits = c(-0.005, 0.1),
    labels = function(x) formatC(x, 3, format = "f")
  )
pdf(here("fig", "inc_pf_lzstar_pid3.pdf"), width = 5.2, height = 3.0)
print(p)
dev.off()

## Negative lzstar (continuous measure) for SI robustness
p <- overtime_viz(
  ces_final, "negative_lzstar", "pid3",
  y_label = "Incongruence Intensity (-lz*)"
) +
  scale_y_continuous(limits = c(-2, 0))
pdf(here("fig", "inc_pf_lzstar_negative_pid3.pdf"), width = 7, height = 4)
print(p)
dev.off()

## Symbolic-operational (pid3 version for main paper)
p <- overtime_viz(
  ces_final, "inc_lca_basic", "pid3",
  digits = 3, negative_adjust = TRUE
)
pdf(here("fig", "inc_lca_basic_pid3.pdf"), width = 5.2, height = 3.0)
print(p)
dev.off()

## Partisan-operational incongruence (pid2 vs operational ideology) ------------
## For SI appendix: mismatch between partisanship and LCA-derived ideology
ces_final <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        inc_lca_party = case_when(
          pid2 == "Democrat" & operational_basic == "Conservative" ~ 1,
          pid2 == "Republican" & operational_basic == "Liberal" ~ 1,
          pid2 == "Democrat" & operational_basic == "Liberal" ~ 0,
          pid2 == "Republican" & operational_basic == "Conservative" ~ 0,
          TRUE ~ NA_real_
        )
      )
  )

p <- overtime_viz(
  ces_final, "inc_lca_party", "pid2",
  digits = 2, negative_adjust = TRUE
)
pdf(here("fig", "inc_lca_party_pid2.pdf"), width = 7, height = 4)
print(p)
dev.off()

# Structural break analysis ====================================================
## Within-operational (inc_lzstar) ---------------------------------------------
p_bp <- overtime_viz(ces_final, "inc_lzstar", "pid2", nudge_y = 0.004)

### Republicans
df <- p_bp$data %>%
  filter(pid2 == "Republican") %>%
  rename(y = inc_lzstar)
summary(lm(y ~ year, data = df)) ## Significant at 0.01 level
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)
summary(bp)
breakdates(bp)
if (!all(is.na(breakpoints(bp)$breakpoints))) {
  confint(bp)
  df$year[breakpoints(bp)$breakpoints] ## 2020
}

### Democrats
df <- p_bp$data %>%
  filter(pid2 == "Democrat") %>%
  rename(y = inc_lzstar)
summary(lm(y ~ year, data = df))
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)
summary(bp)
breakdates(bp)
if (!all(is.na(breakpoints(bp)$breakpoints))) { ## No breakpoints
  confint(bp)
  df$year[breakpoints(bp)$breakpoints]
}

## Symbolic-operational (inc_lca_basic) ----------------------------------------
p_bp <- overtime_viz(
  ces_final, "inc_lca_basic", "pid2",
  digits = 2, negative_adjust = TRUE
)

### Republicans
df <- p_bp$data %>%
  filter(pid2 == "Republican") %>%
  rename(y = inc_lca_basic)
summary(lm(y ~ year, data = df)) ## Significant at 0.1 level
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)
summary(bp)
breakdates(bp)
if (!all(is.na(breakpoints(bp)$breakpoints))) {
  confint(bp)
  df$year[breakpoints(bp)$breakpoints] ## 2016
}

### Democrats
df <- p_bp$data %>%
  filter(pid2 == "Democrat") %>%
  rename(y = inc_lca_basic)
summary(lm(y ~ year, data = df)) ## Significant at 0.05 level
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)
summary(bp)
breakdates(bp)
if (!all(is.na(breakpoints(bp)$breakpoints))) {
  confint(bp)
  df$year[breakpoints(bp)$breakpoints] ## 2016
}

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
          environment = mean(environment, na.rm = TRUE)
          # minimum_wage = if (any("minimum_wage" %in% names(.x))) {
          #   mean(minimum_wage, na.rm = TRUE)
          # } else {
          #   NA
          # }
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
      ## pretty_condprob(.x, "abortion_insurance", 0, "symbolic", "Liberal")
      ## pretty_condprob(.x, "abortion_expenditure", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_emissions", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_renewable", 0, "symbolic", "Liberal")
      pretty_condprob(.x, "environment_clean", 0, "symbolic", "Liberal")
      ## pretty_condprob(.x, "environment_efficiency", 0, "symbolic", "Liberal")
      # if (.y != "yr2014") {
      #   pretty_condprob(.x, "minimum_wage", 0, "symbolic", "Liberal")
      # }
      message("")
    }
  )

temp <- ces_final %>%
  imap(
    ~ {
      message(paste0("For year ", gsub("yr", "", .y), ": "))
      pretty_condprob(.x, "health_repeal_aca", 0, "symbolic", "Conservative")
      pretty_condprob(.x, "gun_ban_rifles", 0, "symbolic", "Conservative")
      pretty_condprob(.x, "gun_concealed_carry", 0, "symbolic", "Conservative")
      pretty_condprob(.x, "immigration_legal", 0, "symbolic", "Conservative")
      pretty_condprob(
        .x, "abortion_unconditional", 0, "symbolic", "Conservative"
      )
      ## pretty_condprob(
      ##   .x, "abortion_insurance", 0, "symbolic", "Conservative"
      ## )
      ## pretty_condprob(
      ##   .x, "abortion_expenditure", 0, "symbolic", "Conservative"
      ## )
      pretty_condprob(
        .x, "environment_emissions", 0, "symbolic", "Conservative"
      )
      pretty_condprob(
        .x, "environment_renewable", 0, "symbolic", "Conservative"
      )
      pretty_condprob(
        .x, "environment_clean", 0, "symbolic", "Conservative"
      )
      ## pretty_condprob(
      ##   .x, "environment_efficiency", 0, "symbolic", "Conservative"
      ## )
      # if (.y != "yr2014") {
      #   pretty_condprob(.x, "minimum_wage", 0, "symbolic", "Conservative")
      # }
      message("")
    }
  )

## Align by issue areas to see over-time trends
temp <- issue_selected %>%
  map(
    ~ {
      message("For ", .x, ":")
      if (.x == "minimum_wage") {
        ces_final[-c(1, 6)] %>%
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

temp <- issue_selected %>%
  map(
    ~ {
      message("For ", .x, ":")
      if (.x == "minimum_wage") {
        ces_final[-c(1, 6)] %>%
          map(
            function(x) pretty_condprob(x, .x, 0, "symbolic", "Conservative")
          )
      } else {
        ces_final %>%
          map(
            function(x) pretty_condprob(x, .x, 0, "symbolic", "Conservative")
          )
      }
      message("")
    }
  )

## Correlations and spot checks
set.seed(1234)
ces_final[[6]] %>%
  filter(!is.na(symbolic)) %>%
  filter(!is.na(operational_basic)) %>%
  select(
    ID, pid3,
    inc_lz, inc_lzstar, symbolic,
    inc_lca_basic, operational_basic,
    inc_lca_covariates, operational_covariates,
    health_repeal_aca:environment_clean
  ) %>%
  sample_n(30) %>%
  arrange(desc(inc_lca_basic), inc_lzstar) %>%
  print(width = 1e6, n = 50)

## Are LCA outputs with and without covariates highly correlated?
## (Not sign invariant)
ces_final %>%
  map_dbl(
    ~ cor(
      .x$predclass_basic, .x$predclass_covariates,
      use = "pairwise.complete.obs"
    )
  )

## Are LCA outputs with and without covariates correlated with IRT scores?
ces_final %>%
  map_dbl(
    ~ cor(
      .x$predclass_basic, .x$ability_lz,
      use = "pairwise.complete.obs"
    )
  )

ces_final %>%
  map_dbl(
    ~ cor(
      .x$predclass_basic, .x$ability_lzstar,
      use = "pairwise.complete.obs"
    )
  )

ces_final %>%
  map_dbl(
    ~ cor(
      .x$predclass_covariates, .x$ability_lz,
      use = "pairwise.complete.obs"
    )
  )

ces_final %>%
  map_dbl(
    ~ cor(
      .x$predclass_covariates, .x$ability_lzstar,
      use = "pairwise.complete.obs"
    )
  )

## FYI lz and lzstar IRT scores are the same
ces_final %>%
  map_dbl(
    ~ cor(
      .x$ability_lzstar, .x$ability_lz,
      use = "pairwise.complete.obs"
    )
  )

## Are within-operational and symbolic-operational incongruences correlated?
ces_final %>%
  map_dbl(
    ~ cor(
      .x$inc_lca_basic, .x$inc_lz,
      use = "pairwise.complete.obs"
    )
  )

ces_final %>%
  map_dbl(
    ~ cor(
      .x$inc_lca_basic, .x$inc_lzstar,
      use = "pairwise.complete.obs"
    )
  )

ces_final %>%
  map_dbl(
    ~ cor(
      .x$inc_lca_covariates, .x$inc_lz,
      use = "pairwise.complete.obs"
    )
  )

ces_final %>%
  map_dbl(
    ~ cor(
      .x$inc_lca_covariates, .x$inc_lzstar,
      use = "pairwise.complete.obs"
    )
  )
