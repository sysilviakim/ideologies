# This script requires objects from 08_turnout.R
source(here::here("R", "08_turnout.R"))
load(here::here("data", "tidy", "ces_succinct.Rda"))

## predicted prob and CI
get_reference_row <- function(df) {
  df %>%
    filter(
      gender == "Man",
      race == "White",
      income == "50k to 100k",
      religion == "Protestant"
    ) %>%
    slice(1)
}

extract_preds_ci <- function(mod, data, year) {
  base_row <- get_reference_row(data)

  combos <- expand.grid(
    incongruity = c(0, 1),
    pid3 = c("Democrat", "Independent", "Republican"),
    stringsAsFactors = FALSE
  )

  preds <- combos %>%
    mutate(
      newdata = pmap(
        list(incongruity, pid3),
        function(inc, party) {
          base_row %>%
            mutate(
              incongruity = inc,
              pid3 = party
            )
        }
      ),
      fit = map_dbl(newdata, ~ predict(mod$model, newdata = .x, se.fit = TRUE)$fit),
      se = map_dbl(newdata, ~ predict(mod$model, newdata = .x, se.fit = TRUE)$se.fit),
      predicted_turnout = fit,
      conf.low = fit - 1.96 * se,
      conf.high = fit + 1.96 * se,
      year = as.factor(year),
      incongruity_label = ifelse(incongruity == 0, "Congruent", "Incongruent")
    ) %>%
    select(year, pid3, incongruity, incongruity_label, predicted_turnout, conf.low, conf.high)

  return(preds)
}

## for every year
pred_df <- map2_dfr(
  lm_turnout,
  names(lm_turnout),
  ~ extract_preds_ci(.x, ces_succinct[[.y]], gsub("yr", "", .y))
)

## marginal plot
p <- ggplot(pred_df, aes(
  x = factor(incongruity_label, levels = c("Congruent", "Incongruent")),
  y = predicted_turnout,
  group = pid3,
  color = pid3,
  fill = pid3
)) +
  geom_line(aes(group = pid3), position = position_dodge(width = 0.3)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.3)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
    alpha = 0.2,
    position = position_dodge(width = 0.3), color = NA
  ) +
  facet_wrap(~year, nrow = 2) +
  labs(
    x = "Incongruity",
    y = "Predicted Turnout",
    title = "Predicted Turnout by Incongruity and Party ID (CES 2014–2022)",
    color = "Party ID",
    fill = "Party ID"
  ) +
  scale_y_continuous(limits = c(0.7, 0.95)) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    legend.position = "top",
    plot.title = element_text(hjust = 0.5)
  )


ggsave(
  filename = here("fig", "predicted_turnout_marginal_facet.pdf"),
  plot = p,
  width = 10,
  height = 6,
  device = cairo_pdf
)
