source(here::here("R", "utilities.R"))
## For each party, among those flagged as incongruent,
## what % hold the ideologically "inconsistent" position on each issue?
load(here("data", "tidy", "ces_final.Rda"))

# The pooled heatmaps run viridis in reverse, so the darkest purple marks the
# highest (most salient) share. Labels on cells above this percentage need
# white type to stay legible against that dark fill.
HEATMAP_WHITE_CUT <- 50

# Within-operational Incongruence ==============================================

# Define cross-pressured value by party:
#   Republicans holding liberal position (1) = incongruent
#   Democrats holding conservative position (0) = incongruent
cross_pressure_val <- c("Republican" = 1, "Democrat" = 0)

# 8 distinguishable shapes for issues (ggplot default only handles 6)
issue_shapes <- c(16, 17, 15, 18, 3, 4, 8, 1)

## Setup -----------------------------------------------------------------------
issue_by_party <- cross_pressure_val %>%
  imap(
    ~ {
      target_val <- .x
      party_name <- .y
      ces_final %>%
        map_dfr(
          function(df) {
            df %>%
              filter(pid3 == party_name, inc_lzstar == 1) %>%
              summarise(
                n = n(),
                across(
                  all_of(issue_selected),
                  ~ mean(.x == target_val, na.rm = TRUE) * 100
                )
              )
          },
          .id = "year"
        ) %>%
        mutate(year = gsub("yr", "", year))
    }
  )

# For convenience
rep_issue <- issue_by_party$Republican
dem_issue <- issue_by_party$Democrat

## Reshape for Visualization ---------------------------------------------------
issue_long <- issue_by_party %>%
  imap_dfr(
    ~ {
      .x %>%
        select(-n) %>%
        pivot_longer(-year, names_to = "issue", values_to = "pct") %>%
        mutate(party = .y, issue_label = issue_labels[issue])
    }
  ) %>%
  mutate(
    year = as.numeric(year),
    issue_label = factor(issue_label, levels = issue_labels),
    party = factor(party, levels = c("Democrat", "Republican"))
  )

rep_long <- issue_long %>% filter(party == "Republican")
dem_long <- issue_long %>% filter(party == "Democrat")

## By-year visualization -------------------------------------------------------
p1 <- ggplot(
  issue_long,
  aes(
    x = year, y = pct,
    color = issue_label, group = issue_label, shape = issue_label
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~party) +
  scale_x_continuous(breaks = analysis_years) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  scale_color_viridis_d(option = "D", end = 0.9) +
  scale_shape_manual(values = issue_shapes) +
  labs(
    # title = "Which Issues Drive Incongruence?",
    x = "Year",
    y = "Among incongruent partisans,\n% holding cross-pressured position",
    color = "Issue",
    shape = "Issue"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "CM Roman"),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", family = "CM Roman"),
    strip.text = element_text(face = "bold", size = 12, family = "CM Roman")
  ) +
  guides(color = guide_legend(nrow = 2), shape = guide_legend(nrow = 2))

pdf(
  file = here("fig", "issue_inc_lzstar_over_time.pdf"),
  width = 7.9, height = 5
)
print(Kmisc::pdf_default(p1) + theme(legend.position = "bottom"))
dev.off()

## Pooled-year visualization ---------------------------------------------------
issue_avg <- issue_long %>%
  group_by(party, issue_label) %>%
  summarise(pct_mean = mean(pct), pct_sd = sd(pct), .groups = "drop")

p2 <- ggplot(
  issue_avg,
  aes(x = party, y = issue_label, fill = pct_mean)
) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(
    aes(
      label = sprintf("%.0f%%", pct_mean),
      color = pct_mean > HEATMAP_WHITE_CUT
    ),
    size = 4, family = "CM Roman", show.legend = FALSE
  ) +
  scale_color_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
  scale_fill_viridis_c(limits = c(0, 100), direction = -1) +
  labs(
    # title = "Issue-Level Drivers of Within-operational Incongruence",
    # subtitle = "Among incongruent, % holding cross-pressured position (2014-2024)",
    x = NULL,
    y = NULL,
    fill = "Percent"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    text = element_text(family = "CM Roman"),
    plot.title = element_text(face = "bold", family = "CM Roman"),
    panel.grid = element_blank(),
    legend.position = "right"
  )

pdf(
  file = here("fig", "issue_inc_lzstar_pooled_heatmap.pdf"),
  width = 6, height = 4
)
print(Kmisc::pdf_default(p2))
dev.off()

# Symbolic-Operational Incongruence ============================================

# Among those flagged as inc_lca_basic == 1 (symbolic != operational),
# what % hold the "wrong" position on each issue given their self-ID?
#   Self-ID Conservatives who are incongruent: holding liberal position (1)
#   Self-ID Liberals who are incongruent: holding conservative position (0)

## Setup -----------------------------------------------------------------------
cross_pressure_symbolic <- c("Conservative" = 1, "Liberal" = 0)

issue_by_symbolic <- cross_pressure_symbolic %>%
  imap(
    ~ {
      target_val <- .x
      ideo_name <- .y
      ces_final %>%
        map_dfr(
          function(df) {
            df %>%
              filter(symbolic == ideo_name, inc_lca_basic == 1) %>%
              summarise(
                n = n(),
                across(
                  all_of(issue_selected),
                  ~ mean(.x == target_val, na.rm = TRUE) * 100
                )
              )
          },
          .id = "year"
        ) %>%
        mutate(year = gsub("yr", "", year))
    }
  )

## Reshape for Visualization ---------------------------------------------------
issue_long_symbolic <- issue_by_symbolic %>%
  imap_dfr(
    ~ {
      .x %>%
        select(-n) %>%
        pivot_longer(-year, names_to = "issue", values_to = "pct") %>%
        mutate(symbolic = .y, issue_label = issue_labels[issue])
    }
  ) %>%
  mutate(
    year = as.numeric(year),
    issue_label = factor(issue_label, levels = issue_labels),
    symbolic = factor(symbolic, levels = c("Liberal", "Conservative"))
  )

## By-year visualization -------------------------------------------------------
p3 <- ggplot(
  issue_long_symbolic,
  aes(
    x = year, y = pct,
    color = issue_label, group = issue_label, shape = issue_label
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~symbolic) +
  scale_x_continuous(breaks = analysis_years) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  scale_color_viridis_d(option = "D", end = 0.9) +
  scale_shape_manual(values = issue_shapes) +
  labs(
    x = "Year",
    y = paste0(
      "Among symbolic-operational incongruent,",
      "\n% holding cross-pressured position"
    ),
    color = "Issue",
    shape = "Issue"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "CM Roman"),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", family = "CM Roman"),
    strip.text = element_text(face = "bold", size = 12, family = "CM Roman")
  ) +
  guides(color = guide_legend(nrow = 2), shape = guide_legend(nrow = 2))

pdf(
  file = here("fig", "issue_inc_lca_over_time.pdf"),
  width = 7.9, height = 5
)
print(Kmisc::pdf_default(p3) + theme(legend.position = "bottom"))
dev.off()

## Pooled-year visualization ---------------------------------------------------
issue_avg_symbolic <- issue_long_symbolic %>%
  group_by(symbolic, issue_label) %>%
  summarise(pct_mean = mean(pct), pct_sd = sd(pct), .groups = "drop")

p4 <- ggplot(
  issue_avg_symbolic,
  aes(x = symbolic, y = issue_label, fill = pct_mean)
) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(
    aes(
      label = sprintf("%.0f%%", pct_mean),
      color = pct_mean > HEATMAP_WHITE_CUT
    ),
    size = 4, family = "CM Roman", show.legend = FALSE
  ) +
  scale_color_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
  scale_fill_viridis_c(limits = c(0, 100), direction = -1) +
  labs(
    # title = "Issue-Level Drivers of Symbolic-Operational Incongruence",
    # subtitle =
    #  "Among incongruent, % holding cross-pressured position (2014-2024)",
    x = NULL,
    y = NULL,
    fill = "Percent"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    text = element_text(family = "CM Roman"),
    plot.title = element_text(face = "bold", family = "CM Roman"),
    panel.grid = element_blank(),
    legend.position = "right"
  )

pdf(
  file = here("fig", "issue_inc_lca_pooled_heatmap.pdf"),
  width = 6, height = 4
)
print(Kmisc::pdf_default(p4))
dev.off()

# Summary Statistics ===========================================================
rep_summary <- rep_long %>%
  group_by(issue_label) %>%
  summarise(pct_mean = mean(pct), .groups = "drop") %>%
  arrange(desc(pct_mean))

## Republicans
for (i in 1:3) {
  cat(sprintf(
    "  %d. %s: %.1f%% (range: %.1f%% - %.1f%%)\n",
    i, rep_summary$issue_label[i],
    rep_summary$pct_mean[i],
    min(rep_long$pct[rep_long$issue_label == rep_summary$issue_label[i]]),
    max(rep_long$pct[rep_long$issue_label == rep_summary$issue_label[i]])
  ))
}

dem_summary <- dem_long %>%
  group_by(issue_label) %>%
  summarise(pct_mean = mean(pct), .groups = "drop") %>%
  arrange(desc(pct_mean))

## Democrats
for (i in 1:3) {
  cat(sprintf(
    "  %d. %s: %.1f%% (range: %.1f%% - %.1f%%)\n",
    i, dem_summary$issue_label[i],
    dem_summary$pct_mean[i],
    min(dem_long$pct[dem_long$issue_label == dem_summary$issue_label[i]]),
    max(dem_long$pct[dem_long$issue_label == dem_summary$issue_label[i]])
  ))
}
