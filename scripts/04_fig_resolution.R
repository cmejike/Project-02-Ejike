# =============================================================================
# 04_fig_resolution.R  -  Figure 3 (Research question 3)
# Do symptoms differ in how quickly they resolve, and does that differ by
# vaccination status or infection year?
#
# Input : data/processed/resolution.csv, data/processed/surveys_index.csv
# Output: images/fig3_ranking.png              every symptom with >= MIN_QUALIFY
#                                              participants, both rules
#         images/fig3a_resolution_rules.png    four symptoms over time, both rules
#         images/fig3b_resolution_vaccination.png
#         images/fig3c_resolution_year.png
#
# "Not yet resolved" in a window = among participants who reported the symptom
# at days 90-180 and are still observed (an answered survey in the window, or
# already resolved before it), the share whose symptom has not resolved by the
# window's end.
# =============================================================================

library(tidyverse)
library(here)
source(here("scripts", "fig_theme.R"))

MIN_QUALIFY <- 100   # symptoms need >= 100 participants reporting them at days 90-180
MIN_N       <- 20    # drop any point based on fewer than 20 participants

FOCUS <- c("Fatigue", "Shortness of breath", "Loss of smell or taste",
           "Gastrointestinal symptoms")

resolution <- read_csv(here("data", "processed", "resolution.csv"), show_col_types = FALSE)
surveys    <- read_csv(here("data", "processed", "surveys_index.csv"), show_col_types = FALSE)

windows <- tibble(window = factor(c("90-180", "181-365", "366-548"),
                                  levels = c("90-180", "181-365", "366-548")),
                  start = c(90, 181, 366), end = c(180, 365, 548))

# Which participants answered each symptom item in each window?
answered <- surveys |>
  select(record_id, days_from_infection, all_of(unique(resolution$item))) |>
  pivot_longer(-c(record_id, days_from_infection), names_to = "item", values_to = "value") |>
  filter(!is.na(value), record_id %in% resolution$record_id) |>
  crossing(windows) |>
  filter(days_from_infection >= start, days_from_infection <= end) |>
  distinct(record_id, item, window)

rules <- c(lenient_day = "Lenient: absent on one survey",
           strict_day  = "Strict: absent on two surveys, 60+ days apart")

status <- resolution |>
  pivot_longer(c(lenient_day, strict_day), names_to = "rule", values_to = "confirm_day") |>
  mutate(rule = factor(rules[rule], levels = rules)) |>
  crossing(windows) |>
  left_join(mutate(answered, in_window = TRUE), by = c("record_id", "item", "window")) |>
  mutate(resolved_before = !is.na(confirm_day) & confirm_day < start,
         observed = resolved_before | coalesce(in_window, FALSE),
         resolved_by_end = !is.na(confirm_day) & confirm_day <= end) |>
  filter(observed)

summarise_unresolved <- function(data, ...) {
  data |>
    group_by(symptom, rule, window, ...) |>
    summarise(n = n(), unresolved = mean(!resolved_by_end), .groups = "drop") |>
    filter(n >= MIN_N)
}

rule_colors <- setNames(c(PAL$absent, PAL$present), rules)
caption_text <- paste(
  "Among participants who reported the symptom at days 90-180 and were still observed in each window.",
  "\nPoints based on fewer than", MIN_N, "participants are not shown. Follow-up ends at reinfection.",
  "Arizona CoVHORT, 2020-2026."
)

# ---- Figure 3: symptoms with >= MIN_QUALIFY participants, strict rule --------
# Share RESOLVED, so time reads left to right: everyone starts unresolved at
# days 90-180 (0% resolved); the arrow runs from days 181-365 to days 366-548.
qualifying_n <- count(resolution, symptom, late_item, name = "n_qualifying")
keep <- qualifying_n |> filter(n_qualifying >= MIN_QUALIFY)

ranking <- status |>
  filter(str_starts(rule, "Strict"), window %in% c("181-365", "366-548"),
         symptom %in% keep$symptom) |>
  group_by(symptom, window) |>
  summarise(n = n(), resolved = mean(resolved_by_end), .groups = "drop") |>
  filter(n >= MIN_N) |>
  left_join(keep, by = "symptom") |>
  mutate(label = paste0(symptom, if_else(late_item, " *", ""), "  (", n_qualifying, ")")) |>
  pivot_wider(id_cols = c(symptom, label, n_qualifying),
              names_from = window, values_from = resolved, names_prefix = "r_") |>
  arrange(desc(`r_366-548`)) |>                     # slowest to resolve at the top
  mutate(label = factor(label, levels = label))

top_row <- levels(ranking$label)[nlevels(ranking$label)]
time_labels <- tibble(
  x = c(ranking$`r_181-365`[ranking$label == top_row], ranking$`r_366-548`[ranking$label == top_row]),
  label = c("Days 181-365", "Days 366-548"),
  color = c(PAL$ramp[1], PAL$ramp[4])
)

fig3 <- ggplot(ranking, aes(y = label)) +
  geom_segment(aes(x = `r_181-365`, xend = `r_366-548`, yend = label),
               color = PAL$ramp[1], linewidth = 0.8) +
  geom_point(aes(x = `r_181-365`), color = PAL$ramp[1], size = 2.6) +
  geom_point(aes(x = `r_366-548`), color = PAL$ramp[4], size = 3) +
  geom_text(aes(x = `r_366-548`, label = scales::percent(`r_366-548`, accuracy = 1)),
            hjust = -0.5, size = 4.2, color = PAL$ink) +
  annotate("text", x = time_labels$x, y = nlevels(ranking$label) + 0.9,
           label = time_labels$label, color = time_labels$color,
           size = 4.2, fontface = "bold") +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1.07), breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.6))) +
  labs(
    title = "Tinnitus, anxiety, joint pain and GI symptoms are the slowest to resolve",
    subtitle = paste("Share resolved by days 181-365 and by days 366-548, among participants who reported",
                     "\nthe symptom at days 90-180. Resolved = absent on two consecutive surveys 60+ days apart."),
    x = "Resolved", y = NULL,
    caption = paste0("Symptoms reported by at least ", MIN_QUALIFY,
                     " participants at days 90-180 (number in brackets).\n",
                     "Among participants still observed in each window. Follow-up ends at reinfection.\n",
                     "* Added to the checklist in late 2020, so participants infected earlier were not asked. ",
                     "Arizona CoVHORT, 2020-2026.")
  ) +
  theme_lc(base_size = 14) +
  theme(panel.grid.major.y = element_blank(), plot.caption.position = "plot",
        axis.text.y = element_text(color = PAL$ink, size = 13))
save_fig(fig3, "fig3_ranking.png", width = 10, height = 8.2)

# ---- Figure 3 (heatmap): share still symptomatic, strict rule ---------------
# Rows = symptoms with >= MIN_QUALIFY participants; columns = windows, so time
# reads left to right. Everyone starts symptomatic at days 90-180 (100%).
heat <- status |>
  filter(str_starts(rule, "Strict"), symptom %in% keep$symptom) |>
  group_by(symptom, window) |>
  summarise(n = n(), unresolved = mean(!resolved_by_end), .groups = "drop") |>
  filter(n >= MIN_N) |>
  left_join(keep, by = "symptom") |>
  mutate(label = paste0(symptom, if_else(late_item, " *", ""), "  (", n_qualifying, ")"),
         column = factor(window, levels = c("90-180", "181-365", "366-548"),
                         labels = c("Days 90-180", "Days 181-365", "Days 366-548")))

heat_order <- heat |>
  filter(window == "366-548") |>
  arrange(unresolved) |>
  pull(label)
heat <- heat |> mutate(label = factor(label, levels = heat_order))

fig3_heat <- ggplot(heat, aes(x = column, y = label, fill = unresolved)) +
  geom_tile(color = PAL$bg, linewidth = 1.2) +
  geom_text(aes(label = scales::percent(unresolved, accuracy = 1),
                color = unresolved > 0.55), size = 3.6) +
  scale_fill_gradient(low = "#fbeee6", high = "#a6401c", limits = c(0, 1),
                      labels = scales::percent, name = "Still symptomatic") +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = PAL$ink), guide = "none") +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title = "Tinnitus, anxiety, joint pain and GI symptoms linger longest",
    subtitle = paste("Share whose symptom had not yet resolved, among participants who reported it at days 90-180.",
                     "\nResolved = absent on two consecutive surveys at least 60 days apart."),
    x = NULL, y = NULL,
    caption = paste0("Symptoms reported by at least ", MIN_QUALIFY,
                     " participants at days 90-180 (number in brackets).\n",
                     "Among participants still observed in each window. Follow-up ends at reinfection.\n",
                     "* Added to the checklist in late 2020, so participants infected earlier were not asked. ",
                     "Arizona CoVHORT, 2020-2026.")
  ) +
  theme_lc() +
  theme(panel.grid.major = element_blank(), legend.position = "right",
        legend.justification = "center", plot.caption.position = "plot",
        axis.text.y = element_text(color = PAL$ink, size = 11),
        axis.text.x = element_text(color = PAL$ink, size = 11, face = "bold"))
save_fig(fig3_heat, "fig3_heatmap.png", width = 9, height = 8.5)

# ---- Shared settings for the line charts ------------------------------------
line_layers <- function() {
  list(
    geom_line(linewidth = 0.7),
    geom_point(size = 2.4),
    scale_y_continuous(labels = scales::percent, limits = c(0, 1), breaks = seq(0, 1, 0.25)),
    facet_wrap(~ factor(symptom, levels = FOCUS), ncol = 4),
    labs(x = "Days since index infection", y = "Not yet resolved", color = NULL),
    theme_lc(),
    theme(panel.grid.major.x = element_blank())
  )
}

# ---- Figure 3a: both rules over time, four symptoms -------------------------
fig3a_data <- status |> filter(symptom %in% FOCUS) |> summarise_unresolved()
fig3a <- ggplot(fig3a_data, aes(x = window, y = unresolved, color = rule, group = rule)) +
  line_layers() +
  scale_color_manual(values = rule_colors) +
  labs(title = "The stricter rule leaves far more symptoms unresolved",
       subtitle = "Share not yet resolved by the end of each window, under two resolution rules",
       caption = caption_text)
save_fig(fig3a, "fig3a_resolution_rules.png", width = 11, height = 4.8)

# ---- Figure 3b: by vaccination (strict rule) ---------------------------------
fig3b_data <- status |>
  filter(symptom %in% FOCUS, str_starts(rule, "Strict"), !is.na(vaccinated)) |>
  summarise_unresolved(vaccinated)
fig3b <- ggplot(fig3b_data, aes(x = window, y = unresolved, color = vaccinated, group = vaccinated)) +
  line_layers() +
  scale_color_manual(values = c("Not vaccinated" = PAL$present, "Vaccinated" = PAL$absent)) +
  labs(title = "Symptom resolution by vaccination status before infection",
       subtitle = "Share not yet resolved by the end of each window (strict rule)",
       caption = caption_text)
save_fig(fig3b, "fig3b_resolution_vaccination.png", width = 11, height = 4.8)

# ---- Figure 3c: by infection year (strict rule) ------------------------------
year_levels <- c("2020", "2021", "2022", "2023-2026")
fig3c_data <- status |>
  filter(symptom %in% FOCUS, str_starts(rule, "Strict"), !is.na(onset_year_group)) |>
  summarise_unresolved(onset_year_group) |>
  mutate(onset_year_group = factor(onset_year_group, levels = year_levels))
fig3c <- ggplot(fig3c_data, aes(x = window, y = unresolved, color = onset_year_group,
                                group = onset_year_group)) +
  line_layers() +
  scale_color_manual(values = setNames(PAL$ramp, year_levels), drop = FALSE) +
  labs(title = "Symptom resolution by year of infection",
       subtitle = "Share not yet resolved by the end of each window (strict rule); infection year is a proxy for variant era",
       caption = caption_text)
save_fig(fig3c, "fig3c_resolution_year.png", width = 11, height = 4.8)

# ---- Table view ----------------------------------------------------------------
ranking |>
  mutate(across(starts_with("r_"), \(x) scales::percent(x, accuracy = 1))) |>
  select(symptom, n_qualifying, `Resolved by 181-365` = `r_181-365`,
         `Resolved by 366-548` = `r_366-548`) |>
  print(n = Inf, width = 200)
