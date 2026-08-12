# Libraries ====================================================================
library(MASS) ## prevent select conflict

## Tidyverse
library(plyr)
library(tidyverse)
library(readxl)
library(haven)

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
library(poLCA)
library(showtext)
library(kableExtra)
library(xtable)
library(PerFit)
library(strucchange)
library(survey)
library(coda)
library(ggrepel)

## Non-CRAN
library(Kmisc)

# Custom settings ==============================================================
here <- here::here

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

#' Anchor a poLCA latent class label by majority vote among pure liberals
#'
#' poLCA class numbering is arbitrary (label switching across runs/waves).
#' The class containing respondents whose responses are all liberal-coded
#' (`pure == 1`) is labeled "Liberal." A single-respondent anchor could
#' silently flip every downstream incongruence rate if that one respondent
#' were misclassified, so anchor by majority vote and fail loudly unless
#' the vote is near-unanimous.
#'
#' @param predclass Integer vector of poLCA predicted classes.
#' @param pure Vector with 1 = all responses liberal-coded.
#' @param threshold Minimum share of pure liberals in the anchor class.
#' @return The integer class label to be read as "Liberal."
anchor_lca_class <- function(predclass, pure, threshold = 0.99) {
  votes <- predclass[!is.na(pure) & pure == 1]
  assert_that(length(votes) > 0, msg = "No pure-liberal respondents to anchor on")
  anchor <- as.integer(names(which.max(table(votes))))
  assert_that(
    mean(votes == anchor) >= threshold,
    msg = "LCA anchor contested: pure-liberal respondents split across classes"
  )
  anchor
}

## Over-time plot wrapper
overtime_viz <- function(dl, var, subgroup = NULL, ymax = 0.4,
                         nudge_y = 0.004, digits = NULL,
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
            ## n must be the CI denominator: complete cases on `var` only,
            ## not the raw group size (var can be structurally missing,
            ## e.g., inc_lca_basic for symbolic moderates)
            n = sum(!is.na(!!as.name(var))),
            !!as.name(var) := mean(!!as.name(var), na.rm = TRUE)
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
            ## Complete cases on `var` only; see note above
            n = sum(!is.na(!!as.name(var))),
            !!as.name(var) := mean(!!as.name(var), na.rm = TRUE)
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
            !!as.name(subgroup),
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
    geom_text_repel(
      aes(label = formatC(!!as.name(var), 3, format = "f")),
      direction = "y",
      nudge_y = 0.002,
      force = 24,
      box.padding = 0.2,
      point.padding = 0.2,
      family = "CM Roman",
      segment.color = NA,
      max.overlaps = Inf,
      show.legend = FALSE
    ) +
    scale_y_continuous(limits = c(0, ymax), breaks = seq(0, ymax, 0.1)) +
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

#' Safely call confint on a breakpoints object; no-op if no breaks found
#'
#' @param bp A breakpoints object from strucchange::breakpoints()
safe_confint <- function(bp) {
  bps <- breakpoints(bp)$breakpoints
  if (length(bps) > 0 && !all(is.na(bps))) {
    confint(bp)
  } else {
    message("No breakpoints found")
  }
}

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

## Covariates displayed in the succinct determinants coefficient plots
## (main text and SI); full models appear in the appendix tables. The
## group column drives visual grouping (facet gaps) in plot_coef_summary.
## Deliberate exclusions: "News interest: don't know" (tiny cell whose CI
## spans the panel), age (per-year continuous scale is invisible next to
## dummy coefficients), "Other gender" (asked only from 2022), and
## religion/media/income (small or duplicative of news interest).
det_coefplot_terms <- tibble::tribble(
  ~term, ~group,
  "Independent", "Partisanship",
  "Republican", "Partisanship",
  "Strong partisan", "Partisanship",
  "Not very strong partisan", "Partisanship",
  "News interest: some of the time", "News interest",
  "News interest: only now and then", "News interest",
  "News interest: hardly at all", "News interest",
  "High school graduate", "Education",
  "Some college", "Education",
  "2-year", "Education",
  "4-year", "Education",
  "Post-grad", "Education",
  "Woman", "Demographics",
  "Black", "Demographics",
  "Hispanic/Latino", "Demographics",
  "Asian", "Demographics",
  "Other race", "Demographics"
)

#' Succinct determinants coefficient plot
#'
#' Filters extracted coefficients to the summary terms and renders the
#' dot-and-CI plot shared by the main-text and SI (weighted) versions,
#' so the two cannot drift apart stylistically.
#'
#' @param coef_data Tibble from extract_model_coefs()
#' @param terms Tibble with term and group columns, top to bottom
#'   (default det_coefplot_terms)
#' @return ggplot object
plot_coef_summary <- function(coef_data, terms = det_coefplot_terms) {
  coef_data %>%
    filter(!is.na(term)) %>%
    inner_join(terms, by = "term") %>%
    mutate(
      term = factor(term, levels = rev(terms$term)),
      group = factor(group, levels = unique(terms$group))
    ) %>%
    ggplot(aes(x = estimate, y = term, color = year, shape = year)) +
    facet_grid(rows = vars(group), scales = "free_y", space = "free_y") +
    scale_color_viridis_d(direction = -1, end = 0.85) +
    geom_vline(
      xintercept = 0, linetype = "dotted", color = "black", linewidth = 1
    ) +
    geom_point(position = position_dodge(width = 0.6)) +
    geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
      height = 0.2,
      position = position_dodge(width = 0.6),
      orientation = "y"
    ) +
    scale_x_continuous(
      labels = function(x) formatC(x, digits = 3, format = "f")
    ) +
    labs(x = "Coefficient Estimate", y = NULL, color = NULL, shape = NULL) +
    theme_minimal(base_size = 18) +
    theme(
      text = element_text(family = "Times New Roman"),
      legend.position = "bottom",
      # The long covariate labels shrink the panel and would shift a
      # panel-anchored legend right, clipping "2024"; anchor the legend to
      # the full canvas instead (needs ggplot2 >= 3.5).
      legend.location = "plot",
      legend.text = element_text(size = 13),
      # Blank strips + panel spacing turn the row facets into visual
      # gaps between covariate groups rather than labeled panels.
      strip.text = element_blank(),
      panel.spacing.y = unit(1, "lines"),
      legend.box.spacing = unit(0.15, "cm"),
      legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
      # r must fit the half-width of the last x-axis label, which overhangs
      # the panel edge; 8pt left "0.075" flush with the canvas (clipped in
      # some viewers) at any export width.
      plot.margin = margin(t = 5.5, r = 20, b = 2, l = 5.5)
    ) +
    guides(color = guide_legend(nrow = 1))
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

# System Serif Font Setting ====================================================
## Register system Times New Roman font for showtext PDF exports
sys_name <- Sys.info()["sysname"]

font_path <- case_when(
  sys_name == "Darwin"  ~ "/System/Library/Fonts/Supplemental/Times New Roman.ttf",
  sys_name == "Windows" ~ "C:/Windows/Fonts/times.ttf",
  TRUE                  ~ "Times New Roman.ttf"
)

if (file.exists(font_path)) {
  # Register font aliases (excluding default reserved name 'serif')
  font_add("Times New Roman", regular = font_path)
  font_add("CM Roman", regular = font_path) # overtime_viz & ggplot theme match
  showtext_auto()
}
