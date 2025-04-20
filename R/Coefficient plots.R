library(broom)
library(dplyr)
library(purrr)
library(ggplot2)
library(lmtest)
library(sandwich)
library(forcats)

# Choose the variables: pid and partisan strength
target_vars <- c("Republican", "Independent",
                 "Leaning partisan", "Not very strong partisan", "Strong partisan")

# Extract coefficients
extract_coef_df <- function(lm_list, var_labels) {
  imap_dfr(lm_list, function(mod, year) {
    ct <- coeftest(mod$model, vcov = vcovHC(mod$model, type = "HC0"))
    tidy_df <- tidy(ct, conf.int = TRUE) %>%
      filter(term %in% var_labels) %>%
      mutate(
        year = gsub("yr", "", year),
        term = factor(term, levels = var_labels)
      )
    return(tidy_df)
  })
}

coef_data <- extract_coef_df(lm_incongruity, target_vars)

## Visualization
p <- ggplot(coef_data, aes(x = year, y = estimate, color = term, group = term)) +
  geom_point(position = position_dodge(width = 0.5), size = 2.5) +
  geom_line(position = position_dodge(width = 0.5)) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.5), width = 0.2
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(
    x = "Year",
    y = "Coefficient Estimate (95% CI)",
    color = "Variable"
  ) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "top"
  )

# 5. 출력
print(p)

# 6. 저장 (선택)
ggsave("fig/coefplot_incongruity.pdf", 
       plot = p, width = 7, 
       height = 4.5, 
       device = cairo_pdf
       )

## Turnout===========================================================
# Extract coefficients

target_vars <- c(
  "Incongruity",
  "Incongruity x Independent",
  "Incongruity x Republican"
)

extract_coef_df <- function(lm_list, var_labels) {
  imap_dfr(lm_list, function(mod, year) {
    ct <- coeftest(mod$model, vcov = vcovHC(mod$model, type = "HC0"))
    tidy_df <- tidy(ct, conf.int = TRUE) %>%
      filter(term %in% var_labels) %>%
      mutate(
        year = gsub("yr", "", year),
        term = factor(term, levels = var_labels)
      )
    return(tidy_df)
  })
}

coef_turnout <- extract_coef_df(lm_turnout, target_vars)

## Visualization
p_turnout <- ggplot(coef_turnout, aes(x = year, y = estimate, color = term, group = term)) +
  geom_point(position = position_dodge(width = 0.5), size = 2.5) +
  geom_line(position = position_dodge(width = 0.5)) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.5), width = 0.2
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(
    x = "Year",
    y = "Coefficient Estimate (95% CI)",
    color = "Variable"
  ) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "top"
  )


ggsave(
  filename = here::here("fig", "coefplot_turnout_interaction.pdf"),
  plot = p_turnout,
  width = 7,
  height = 4.5,
  device = cairo_pdf
)
