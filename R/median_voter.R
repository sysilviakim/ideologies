source(here::here("R", "utilities.R"))
# Run 08_turnout.R first to get lm_turnout
source(here::here("R", "08_turnout.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))
# Median voter predicted probability==========================================
predict_turnout_by_incongruity <- function(year_name, model, data) {
  # Conditions for Median voter
  median_profile <- data %>%
    filter(
      race == "White",
      gender == "Man",
      income == "50k to 100k",
      religion == "Protestant"
    ) %>%
    summarise(
      pid3 = "Independent",
      pid_strength = "Not very strong",
      newsint = names(which.max(table(newsint))),
      gender = "Man",
      age = median(age, na.rm = TRUE),
      race = "White",
      educ = names(which.max(table(educ))),
      religion = "Protestant",
      media_tv = names(which.max(table(media_tv))),
      media_newspaper = names(which.max(table(media_newspaper))),
      state = names(which.max(table(state))),
      income = "50k to 100k"
    )

  # incongruity: 0 or 1
  profiles <- bind_rows(
    mutate(median_profile, incongruity = 0),
    mutate(median_profile, incongruity = 1)
  )

  # Predicted probability
  pred <- predict(model, newdata = profiles, type = "response")

  tibble(
    year = gsub("yr", "", year_name),
    incongruity = c("Congruent", "Incongruent"),
    predicted_turnout = pred
  )
}

# Throughout the whole period
predicted_turnout_by_year <- imap_dfr(
  lm_turnout,
  ~ predict_turnout_by_incongruity(.y, .x$model, ces_final[[.y]])
)

# Results
predicted_turnout_by_year

## 2014 Congruent               0.870
## 2014 Incongruent             0.768
## 2016 Congruent               0.920
##  2016 Incongruent             0.829
##  2018 Congruent               0.905
##  2018 Incongruent             0.842
##  2020 Congruent               0.941
##  2020 Incongruent             0.869
##  2022 Congruent               0.888
##  2022 Incongruent             0.783

# Visualization================================================================
predicted_turnout_by_year <- predicted_turnout_by_year %>%
  mutate(year = as.integer(year))

p <- ggplot(
  predicted_turnout_by_year,
  aes(x = factor(year), y = predicted_turnout, fill = incongruity)
) +
  geom_col(position = position_dodge(width = 0.6), width = 0.5) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_fill_manual(
    values = c("green", "red")
  ) +
  labs(
    x = "Year",
    y = "Predicted Probability of Turnout",
    fill = NULL
  ) +
  theme_minimal(base_size = 11, base_family = "Times New Roman") +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.text.x = element_text(angle = 0, vjust = 0.5)
  )
ggsave(
  filename = here("fig", "turnout_by_incongruity_bar.pdf"),
  plot = p,
  width = 5,
  height = 3,
  device = cairo_pdf
)
