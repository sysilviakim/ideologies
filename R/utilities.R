# Libraries ====================================================================
library(MASS) ## prevent select conflict

## Tidyverse
library(plyr)
library(tidyverse)
library(readxl)
library(haven)
library(forcats)

## Others
library(MCMCpack)
library(janitor)
library(lmtest)
library(sandwich)
library(scales)
library(stargazer)
library(here)
library(assertthat)
library(mirt)
library(hIRT)
library(poLCA)
library(broom)
library(showtext)
library(nnet)
library(ggeffects)
library(kableExtra)
library(xtable)

## Non-CRAN
library(Kmisc)

# Custom settings ==============================================================
font_family <- "Times New Roman"

pid3_color <- c(
  "Democrat" = "#67a9cf",
  "Republican" = "#b2182b",
  "Independent" = "darkgray",
  ## Ideologies
  "Liberal" = "#67a9cf",
  "Conservative" = "#b2182b",
  "Moderate" = "grey50"
)

## originally...
issue_areas <- c(
  "health_repeal_aca", "gun_ban_rifles", "gun_concealed_carry",
  "immigration_legal", "abortion_unconditional", "abortion_insurance",
  "abortion_expenditure", "environment_emissions", "environment_renewable",
  "environment_clean", "environment_efficiency", "minimum_wage"
)

## deleted some after adding 2024
issue_selected <- setdiff(
  issue_areas,
  c(
    "minimum_wage", "abortion_insurance",
    "abortion_expenditure", "environment_efficiency"
  )
)

issue_labels <- c(
  health_repeal_aca      = "Repeal ACA",
  gun_ban_rifles         = "Ban assault rifles",
  gun_concealed_carry    = "Concealed carry",
  immigration_legal      = "Legal status for immigrants",
  abortion_unconditional = "Abortion choice",
  environment_emissions  = "Regulate CO2 emissions",
  environment_renewable  = "Renewable energy mandate",
  environment_clean      = "Strengthen Clean Air/Water"
)

analysis_years <- seq(2014, 2024, 2)

key_terms <- c(
  # incongruence
  "Within-operational incongruence",
  "Symbolic-operational incongruence",
  # Partisanship
  "Democrat", "Republican", "Independent",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",

  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",

  # Gender
  "Woman", "Other gender",

  # Age
  "Age",

  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",

  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",

  # Religion
  "Catholic", "Jewish", "Other religion",

  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",

  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

sum_terms <- c(
  # incongruence
  "Within-operational incongruence",
  "Symbolic-operational incongruence",
  # Partisanship
  "Democrat", "Republican", "Independent",
  "Leaning partisan", "Not very strong partisan", "Strong partisan"
)

# Custom functions =============================================================
## Coefficient renaming
rename_lmterm <- function(df) {
  df %>%
    mutate(term = case_when(
      term == "inc_lzstar" ~ "Within-operational incongruence",
      term == "inc_lz" ~ "Within-operational incongruence",
      term == "inc_lca_basic" ~ "Symbolic-operational incongruence",
      term == "inc_lca_covariates" ~ "Symbolic-operational incongruence",
      term == "inc_lzstar:pid3Republican" ~
        "Within-operational incongruence x Repulican",
      term == "inc_lzstar:pid3Democrat" ~
        "Within-operational incongruence x Democrat",
      term == "inc_lzstar:pid3Independent" ~
        "Within-operational incongruence x Independent",
      term == "inc_lz:pid3Republican" ~
        "Within-operational incongruence x Repulican",
      term == "inc_lz:pid3Democrat" ~
        "Within-operational incongruence x Democrat",
      term == "inc_lz:pid3Independent" ~
        "Within-operational incongruence x Independent",
      term == "inc_lca_basic:pid3Republican" ~
        "Symbolic-operational incongruence x Repulican",
      term == "inc_lca_basic:pid3Democrat" ~
        "Symbolic-operational incongruence x Democrat",
      term == "inc_lca_basic:pid3Independent" ~
        "Symbolic-operational incongruence x Independent",
      term == "inc_lca_covariates:pid3Republican" ~
        "Symbolic-operational incongruence x Repulican",
      term == "inc_lca_covariates:pid3Democrat" ~
        "Symbolic-operational incongruence x Democrat",
      term == "inc_lca_covariates:pid3Independent" ~
        "Symbolic-operational incongruence x Independent",
      term == "pid3Republican:inc_lca_basic" ~
        "Symbolic-operational incongruence x Repulican",
      term == "pid3Democrat:inc_lca_basic" ~
        "Symbolic-operational incongruence x Democrat",
      term == "pid3Independent:inc_lca_basic" ~
        "Symbolic-operational incongruence x Independent",
      term == "pid3Republican" ~ "Republican",
      term == "pid3Democrat" ~ "Democrat",
      term == "pid3Independent" ~ "Independent",
      term == "pid_strengthStrong" ~ "Strong partisan",
      term == "pid_strengthNot very strong" ~ "Not very strong partisan",
      term == "pid_strengthLean" ~ "Leaning partisan",
      term == "pid_strengthIndependent" ~ "Independent",
      term == "genderWoman" ~ "Woman",
      term == "genderOther" ~ "Other gender",
      term == "raceBlack" ~ "Black",
      term == "raceHispanic/Latino" ~ "Hispanic/Latino",
      term == "raceAsian" ~ "Asian",
      term == "raceOther" ~ "Other race",
      term == "educNo HS" ~ "No High school",
      term == "educHigh school graduate" ~ "High school graduate",
      term == "educSome college" ~ "Some college",
      term == "educ2-year" ~ "2-year",
      term == "educ4-year" ~ "4-year",
      term == "educPost-grad" ~ "Post-grad",
      term == "religionProtestant" ~ "Protestant",
      term == "religionCatholic" ~ "Catholic",
      term == "religionJewish" ~ "Jewish",
      term == "religionOther" ~ "Other religion",
      term == "newsintMost of the time" ~ "News interest: most of the time",
      term == "newsintSome of the time" ~ "News interest: some of the time",
      term == "newsintOnly now and then" ~ "News interest: only now and then",
      term == "newsintHardly at all" ~ "News interest: hardly at all",
      term == "newsintDon't know" ~ "News interest: don't know",
      term == "media_tvwatched" ~ "Media: TV",
      term == "media_tvNot" ~ "Did not watch TV past 24 hours",
      term == "media_newspaperread" ~ "Media: Newspaper",
      term == "media_newspaperNot" ~ "Did not read newspaper past 24 hours",
      term == "income50k to 100k" ~ "Income: 50k to 100k",
      term == "income100k to 150k" ~ "Income: 100k to 150k",
      term == "income150k or more" ~ "Income: 150k or more",
      term == "incomePrefer not to say" ~ "Income: Prefer not to say",
      term == "age" ~ "Age",
      TRUE ~ term
    ))
}

## Over-time plot wrapper
overtime_viz <- function(dl, var, subgroup = NULL, ymax = 0.4,
                         nudge_y = -0.02, digits = NULL,
                         negative_adjust = FALSE, y_label = "Proportion") {
  if (grepl("_v2", var)) {
    ## Don't plot 2014 but keep it in the x-axis
    dl <- dl[-1]
  }

  if (is.null(subgroup)) {
    p <- dl %>%
      map_dfr(
        ~ .x %>%
          ungroup() %>%
          summarise(
            !!as.name(var) := mean(!!as.name(var), na.rm = TRUE),
            n = n()
          ),
        .id = "year"
      ) %>%
      mutate(year = as.numeric(gsub("yr", "", year))) %>%
      ggplot(., aes(x = year, y = !!as.name(var)))
  } else if (subgroup %in% c("pid3", "pid2", "symbolic")) {
    p <- dl %>%
      map_dfr(
        ~ .x %>%
          group_by(!!as.name(subgroup)) %>%
          summarise(
            !!as.name(var) := mean(!!as.name(var), na.rm = TRUE),
            n = n()
          ),
        .id = "year"
      ) %>%
      mutate(year = as.numeric(gsub("yr", "", year))) %>%
      filter(!is.na(!!as.name(subgroup)))
    if (grepl("pid", var)) {
      p <- p %>%
        filter(!!as.name(subgroup) != "Independent") %>%
        mutate(
          !!as.name(subgroup) := factor(
            pid3,
            levels = c("Democrat", "Republican")
          )
        )
    }

    p <- p %>%
      ggplot(
        ., aes(
          x = year, y = !!as.name(var), group = !!as.name(subgroup),
          color = !!as.name(subgroup), fill = !!as.name(subgroup),
          shape = !!as.name(subgroup)
        )
      )
  }

  p <- p +
    geom_line() +
    geom_point() +
    ## geom_smooth with lighter color
    geom_smooth(
      method = "lm",
      color = "gray",
      fill = "lightgray",
      linetype = "dashed"
    ) +
    geom_errorbar(
      aes(
        ymin = !!as.name(var) -
          1.96 * sqrt(!!as.name(var) * (1 - !!as.name(var)) / n),
        ymax = !!as.name(var) +
          1.96 * sqrt(!!as.name(var) * (1 - !!as.name(var)) / n)
      ),
      width = 0.2
    ) +
    labs(
      x = "Year",
      y = y_label
    ) +
    geom_text(
      aes(label = formatC(!!as.name(var), 3, format = "f")),
      # hjust = 0,
      vjust = 0,
      # nudge_x = 0.1,
      nudge_y = nudge_y,
      family = "CM Roman",
      show.legend = FALSE
    ) +
    scale_y_continuous(limits = c(0, ymax), breaks = seq(0, ymax, 0.1)) +
    theme_bw() +
    theme_minimal() +
    scale_x_continuous(
      limits = range(analysis_years), breaks = analysis_years
    )

  if (!is.null(digits)) {
    if (!is.numeric(digits)) {
      stop("`digits` must be numeric.")
    }
    scaleFUN <- function(x) sprintf(paste0("%.", digits, "f"), x)
    p <- p +
      scale_y_continuous(
        limits = c(0, ymax),
        breaks = seq(0, ymax, 0.1),
        labels = scaleFUN
      )
  }

  if (isTRUE(negative_adjust)) {
    ## For y-axis labels, add one space
    if (!is.null(digits)) {
      scaleFUN2 <- function(x) sprintf(paste0(" %.", digits, "f"), x)
      p <- p +
        scale_y_continuous(
          limits = c(0, ymax),
          breaks = seq(0, ymax, 0.1),
          labels = scaleFUN2
        )
    }
  }

  if (!is.null(subgroup)) {
    if (subgroup %in% c("pid3", "pid2", "symbolic")) {
      p <- p +
        scale_color_manual(values = pid3_color) +
        scale_fill_manual(values = pid3_color) +
        labs(color = "", fill = "", shape = "") +
        theme(legend.title = element_blank())
    }
  }
  return(pdf_default(p) + theme(legend.position = "bottom"))
}

## Variable order
order_vec <- c(
  ## main var
  "Within-operational incongruence",
  "Symbolic-operational incongruence",
  "Democrat",
  "Republican",
  "Independent",
  "Within-operational incongruence x Republican",
  "Within-operational incongruence x Independent",
  "Symbolic-operational incongruence x Republican",
  "Symbolic-operational incongruence x Independent",

  ## Controls
  "Strong partisan",
  "Not very strong partisan",
  "Leaning partisan",
  "Independent",
  "News interest: most of the time",
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  "Woman", "Other gender",
  "Age",
  "Black", "Hispanic/Latino", "Asian", "Other race",
  "No High school", "High school graduate", "Some college",
  "2-year", "4-year", "Post-grad",
  "Protestant", "Catholic", "Jewish", "Other religion",
  "Did not watch TV past 24 hours",
  "Did not read newspaper past 24 hours",
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

#' Extract coefficient estimates with confidence intervals from model list
#'
#' @param model_list List of models with $model and $se_robust components
#' @param rename_terms If TRUE, apply rename_lmterm() to term names
#' @param filter_terms Optional character vector of terms to keep
#' @param exclude_intercept If TRUE, remove intercept from results
#' @return Tibble with term, estimate, conf.low, conf.high, year columns
extract_model_coefs <- function(
  model_list,
  rename_terms = TRUE,
  filter_terms = NULL,
  exclude_intercept = TRUE
) {
  coef_data <- imap_dfr(
    model_list,
    ~ {
      coefs <- coef(.x$model)
      se <- .x$se_robust
      tibble(
        term = names(coefs),
        estimate = coefs,
        conf.low = coefs - qnorm(0.975) * se,
        conf.high = coefs + qnorm(0.975) * se,
        year = gsub("yr", "", .y)
      )
    }
  )

  if (exclude_intercept) {
    coef_data <- coef_data %>% filter(term != "(Intercept)")
  }

  if (rename_terms) {
    coef_data$term <- tibble(term = coef_data$term) %>%
      rename_lmterm() %>%
      .$term
  }

  if (!is.null(filter_terms)) {
    coef_data <- coef_data %>%
      filter(term %in% filter_terms) %>%
      filter(!is.na(term)) %>%
      mutate(term = factor(term, levels = rev(filter_terms)))
  }

  coef_data
}

#' Post-process fitted models with robust standard errors
#'
#' Takes a list of fitted lm models and returns a standardized list with
#' renamed coefficients and robust standard errors.
#'
#' @param model_list List of fitted lm objects (named by year)
#' @return List with $model (renamed coefficients) and $se_robust components
postprocess_models <- function(model_list) {
  model_list %>%
    imap(~ {
      names(.x$coefficients) <- tibble(term = names(.x$coefficients)) %>%
        rename_lmterm() %>%
        .$term
      .x
    }) %>%
    imap(~ {
      # svyglm models already have proper variance estimation from survey
      # package so skip vcovHC for them
      if (inherits(.x, "svyglm")) {
        list(
          model = .x,
          se_robust = summary(.x)$coefficients[, "Std. Error"]
        )
      } else {
        robust_vcov <- vcovHC(.x, type = "HC0")
        list(
          model = .x,
          se_robust = coeftest(.x, vcov = robust_vcov)[, "Std. Error"]
        )
      }
    })
}

#' Generate stargazer summary table with common defaults
#'
#' @param data Matrix or data frame to display
#' @param outfile Output filename (in tab/ directory)
#' @param digits Number of decimal places (default 1)
stargazer_summary <- function(data, outfile, digits = 1) {
  stargazer(
    data,
    summary = FALSE,
    rownames = TRUE,
    digits = digits,
    float = FALSE,
    no.space = TRUE,
    header = FALSE,
    out = here("tab", outfile)
  )
}

#' Generate stargazer regression table with common defaults
#'
#' @param model_list List of models with $model and $se_robust components
#' @param dep_var_caption Caption for dependent variable
#' @param outfile Output filename (in tab/ directory)
#' @param coef_order Optional coefficient ordering vector (default order_vec)
#' @param include_se Whether to include robust standard errors (default TRUE)
stargazer_regression <- function(
  model_list,
  dep_var_caption,
  outfile,
  coef_order = order_vec,
  include_se = TRUE
) {
  models <- model_list %>% map("model")
  se_list <- if (include_se) model_list %>% map("se_robust") else NULL

  stargazer(
    models,
    se = se_list,
    column.labels = as.character(analysis_years),
    dep.var.caption = dep_var_caption,
    dep.var.labels.include = FALSE,
    omit = c("^state", "Constant"),
    digits = 3,
    float = FALSE,
    omit.stat = c("ser", "f"),
    model.numbers = FALSE,
    star.cutoffs = c(0.05, 0.01, 0.001),
    header = FALSE,
    no.space = TRUE,
    order = coef_order,
    out = here("tab", outfile)
  )
}

