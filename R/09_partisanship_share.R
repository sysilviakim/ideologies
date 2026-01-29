source(here::here("R", "utilities.R"))
load(here("data", "tidy", "ces_final.Rda"))
load(here("data", "tidy", "ces_succinct.Rda"))

# Setup & Data Prep ---------------------------------------------------------
df_full <- ces_succinct %>%
  bind_rows(.id = "year_label") %>%
  mutate(year = as.numeric(gsub("yr", "", year_label)))

# Define Colors (Keep consistency)
pid3_color <- c(
  "Democrat" = "#67a9cf",
  "Republican" = "#b2182b",
  "Independent" = "darkgray"
)

ideo_colors <- c(
  "Conservative" = "#b2182b",
  "Moderate" = "grey50",
  "Liberal" = "#67a9cf"
)
font_family <- "serif"
# 1. Figure A: Partisan Share Over Time (True Composition) --------------------
partisan_trend_full <- df_full %>%
  filter(!is.na(pid3)) %>%
  count(year, pid3) %>%
  group_by(year) %>%
  mutate(
    share = n / sum(n),
    se = sqrt((share * (1 - share)) / n),
    lower = share - 1.96 * se,
    upper = share + 1.96 * se
  ) %>%
  ungroup()

p_partisan_share <- ggplot(
  partisan_trend_full,
  aes(x = year, y = share, color = pid3, group = pid3, shape = pid3)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)),
    vjust = -1.5, size = 3, show.legend = FALSE, family = font_family
  ) +
  scale_color_manual(values = pid3_color) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 0.6)
  ) +
  scale_x_continuous(breaks = seq(2014, 2024, 2)) +
  labs(x = "Year", y = "Proportion", color = NULL, shape = NULL) +
  theme_bw() +
  theme(text = element_text(family = font_family), legend.position = "bottom")

print(p_partisan_share)
ggsave(here("fig", "partisan_share_full.pdf"), p_partisan_share, width = 6.5, height = 4)


# 2. Figure B: Republican Ideology --------------------------------------------
rep_ideo_trend_full <- df_full %>%
  filter(pid3 == "Republican") %>%
  mutate(
    ideo_cat = case_when(
      grepl("Liberal", ideo7) ~ "Liberal",
      grepl("Conservative", ideo7) ~ "Conservative",
      grepl("Moderate|Middle", ideo7) ~ "Moderate",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(ideo_cat)) %>%
  count(year, ideo_cat) %>%
  group_by(year) %>%
  mutate(
    share = n / sum(n),
    se = sqrt((share * (1 - share)) / n),
    lower = share - 1.96 * se,
    upper = share + 1.96 * se
  ) %>%
  ungroup()

p_rep_sorting <- ggplot(
  rep_ideo_trend_full,
  aes(x = year, y = share, color = ideo_cat, group = ideo_cat, shape = ideo_cat)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)),
    vjust = -1.5, size = 3, show.legend = FALSE, family = font_family
  ) +
  scale_color_manual(values = ideo_colors) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_x_continuous(breaks = seq(2014, 2024, 2)) +
  labs(
    x = "Year", y = "Proportion (within Republicans)",
    color = NULL, shape = NULL
  ) +
  theme_bw() +
  theme(
    text = element_text(family = font_family),
    legend.position = "bottom"
  )

print(p_rep_sorting)
ggsave(
  here("fig", "rep_sorting_full.pdf"), p_rep_sorting,
  width = 6.5, height = 4
)


# 3. Figure C: Democrat Ideology ----------------------------------------------
dem_ideo_trend_full <- df_full %>%
  filter(pid3 == "Democrat") %>%
  mutate(
    ideo_cat = case_when(
      grepl("Liberal", ideo7) ~ "Liberal",
      grepl("Conservative", ideo7) ~ "Conservative",
      grepl("Moderate|Middle", ideo7) ~ "Moderate",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(ideo_cat)) %>%
  count(year, ideo_cat) %>%
  group_by(year) %>%
  mutate(
    share = n / sum(n),
    se = sqrt((share * (1 - share)) / n),
    lower = share - 1.96 * se,
    upper = share + 1.96 * se
  ) %>%
  ungroup()

p_dem_sorting <- ggplot(
  dem_ideo_trend_full,
  aes(x = year, y = share, color = ideo_cat, group = ideo_cat, shape = ideo_cat)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)),
    vjust = -1.5, size = 3, show.legend = FALSE, family = font_family
  ) +
  scale_color_manual(values = ideo_colors) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_x_continuous(breaks = seq(2014, 2024, 2)) +
  labs(
    x = "Year", y = "Proportion (within Democrats)",
    color = NULL, shape = NULL
  ) +
  theme_bw() +
  theme(
    text = element_text(family = font_family),
    legend.position = "bottom"
  )

print(p_dem_sorting)
ggsave(
  here("fig", "dem_sorting_full.pdf"), p_dem_sorting,
  width = 6.5, height = 4
)
