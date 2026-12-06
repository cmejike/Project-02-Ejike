# =============================================================================
# 03_fig_alluvial.R  -  Figure 2 (Research question 2)
# How do individual symptoms move between present, absent, and missing
# over time since infection?
#
# Input : data/processed/symptom_states.csv
# Output: images/fig2_alluvial.png       participants who reported each symptom
#                                         at days 90-180 (resolution view)
#         images/fig2_alluvial_all.png   everyone eligible at days 90-180
#                                         (also shows symptoms appearing later)
# Self-learned element: ggalluvial (lodes form, stratum ordering)
# =============================================================================

library(tidyverse)
library(here)
library(ggalluvial)
source(here("scripts", "fig_theme.R"))

states <- read_csv(here("data", "processed", "symptom_states.csv"), show_col_types = FALSE)

window_levels  <- c("Days 90-180", "Days 181-365", "Days 366-548")
# Ordered from slowest to fastest to resolve (see Figure 3)
symptom_levels <- c("Anxiety", "Gastrointestinal symptoms", "Fatigue", "Cough",
                    "Loss of smell or taste")

caption_text <- paste(
  "Present = reported on any survey in the window; Absent = every answered survey in the window reports it absent;",
  "\nMissing = no answered survey in the window. Follow-up ends at reinfection. Arizona CoVHORT, 2020-2026."
)

# Shared plot: one row per participant (alluvium) x window (axis); y weight
# 1/n makes each panel show shares, so symptoms of different sizes compare.
draw_alluvial <- function(lodes, state_levels, state_colors, title, subtitle) {
  ggplot(lodes, aes(x = window, stratum = state, alluvium = record_id,
                    y = share, fill = state)) +
    geom_flow(stat = "flow", alpha = 0.45, width = 0.3, aes.flow = "forward") +
    geom_stratum(width = 0.3, color = PAL$bg, linewidth = 0.3) +
    facet_wrap(~ symptom_label, ncol = 5, labeller = label_wrap_gen(22)) +
    scale_fill_manual(values = setNames(state_colors, state_levels),
                      breaks = state_levels, name = NULL) +
    scale_x_discrete(labels = c("90-\n180", "181-\n365", "366-\n548")) +
    scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.25)) +
    labs(title = title, subtitle = subtitle,
         x = "Days since index infection", y = "Share of participants",
         caption = caption_text) +
    theme_lc() +
    theme(panel.grid.major.x = element_blank())
}

add_panel_info <- function(lodes, show_n = TRUE) {
  lodes |>
    group_by(symptom) |>
    mutate(n_symptom = n_distinct(record_id), share = 1 / n_symptom) |>
    ungroup() |>
    mutate(symptom = factor(symptom, levels = symptom_levels),
           symptom_label = if (show_n) paste0(symptom, " (n = ", scales::comma(n_symptom), ")")
                           else as.character(symptom),
           symptom_label = fct_reorder(symptom_label, as.integer(symptom)),
           window = factor(window, levels = window_levels))
}

# ---- Version A: participants who reported the symptom at days 90-180 ---------
# Their paths show resolution, persistence, recurrence, and dropout [B1].
qualifying <- states |>
  filter(window == "Days 90-180", state == "Present") |>
  distinct(record_id, symptom)

levels_a <- c("Present", "Absent", "Missing", "Censored at reinfection")
lodes_a <- states |>
  semi_join(qualifying, by = c("record_id", "symptom")) |>
  filter(window %in% window_levels) |>
  mutate(state = if_else(str_starts(state, "Absent"), "Absent", state),
         state = factor(state, levels = levels_a)) |>
  add_panel_info()

fig2 <- draw_alluvial(
  lodes_a, levels_a, c(PAL$present, PAL$absent, PAL$missing, PAL$censored),
  title = "Where symptoms reported at 3-6 months go over the next year",
  subtitle = "Participants who reported each symptom at days 90-180, followed to days 366-548"
)
save_fig(fig2, "fig2_alluvial.png", width = 12.5, height = 5.4)

# ---- Version B: everyone eligible at days 90-180 -----------------------------
# Keeps people who never had the symptom, so symptoms that appear later show up.
levels_b <- c("Present", "Absent, previously present", "Absent, never present",
              "Missing", "Censored at reinfection")
lodes_b <- states |>
  filter(window %in% window_levels) |>
  mutate(state = factor(state, levels = levels_b)) |>
  add_panel_info(show_n = FALSE)

fig2_all <- draw_alluvial(
  lodes_b, levels_b,
  c(PAL$present, PAL$absent, PAL$absent_lt, PAL$missing, PAL$censored),
  title = "Symptom states of everyone eligible at 3-6 months",
  subtitle = paste0("All ", scales::comma(n_distinct(lodes_b$record_id)), " participants eligible at days 90-180, including those who never reported the symptom")
) + guides(fill = guide_legend(nrow = 2))
save_fig(fig2_all, "fig2_alluvial_all.png", width = 15, height = 6)

# ---- Table views and the "new symptoms" count -------------------------------
lodes_a |>
  count(symptom, window, state) |>
  group_by(symptom, window) |>
  mutate(cell = paste0(n, " (", scales::percent(n / sum(n), accuracy = 1), ")")) |>
  ungroup() |>
  select(symptom, state, window, cell) |>
  pivot_wider(names_from = window, values_from = cell, values_fill = "0") |>
  print(n = Inf, width = 200)

# Participants absent at days 90-180 who report the symptom in a later window
new_later <- states |>
  group_by(record_id, symptom) |>
  filter(any(window == "Days 90-180" & str_starts(state, "Absent"))) |>
  summarise(new_later = any(window %in% c("Days 181-365", "Days 366-548") &
                              state == "Present"), .groups = "drop") |>
  group_by(symptom) |>
  summarise(absent_at_90_180 = n(), reported_later = sum(new_later),
            share = scales::percent(mean(new_later), accuracy = 0.1))
print(new_later)
