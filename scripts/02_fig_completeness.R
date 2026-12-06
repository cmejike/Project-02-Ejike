# =============================================================================
# 02_fig_completeness.R  -  Figure 1 (Research question 1)
# How complete are symptom data across the post-infection windows, and how much
# do missing surveys and changes in which symptoms were asked limit what can be
# followed?
#
# Input : data/processed/participants.csv, data/processed/surveys_index.csv,
#         data/processed/item_start.csv
# Output: images/fig1a_followup.png    missing surveys, by window
#         images/fig1b_checklist.png   when each symptom joined the checklist
# =============================================================================

library(tidyverse)
library(here)
source(here("scripts", "fig_theme.R"))

participants <- read_csv(here("data", "processed", "participants.csv"), show_col_types = FALSE) |>
  filter(has_onset1)
surveys    <- read_csv(here("data", "processed", "surveys_index.csv"), show_col_types = FALSE)
item_start <- read_csv(here("data", "processed", "item_start.csv"), show_col_types = FALSE)

# ---- Figure 1a: who answered a survey in each window -------------------------
windows <- tibble(
  window = factor(c("Days 90-180", "Days 181-365", "Days 366-548"),
                  levels = c("Days 366-548", "Days 181-365", "Days 90-180")),
  start = c(90, 181, 366), end = c(180, 365, 548)
)

surveyed <- surveys |>
  crossing(windows) |>
  filter(days_from_infection >= start, days_from_infection <= end) |>
  distinct(record_id, window) |>
  mutate(has_survey = TRUE)

status_levels <- c("Answered a survey", "No survey", "Reinfected before window")
status <- participants |>
  select(record_id, days_to_reinf) |>
  crossing(windows) |>
  left_join(surveyed, by = c("record_id", "window")) |>
  mutate(status = case_when(
    coalesce(has_survey, FALSE)                    ~ "Answered a survey",
    !is.na(days_to_reinf) & days_to_reinf <= start ~ "Reinfected before window",
    TRUE                                           ~ "No survey"
  ),
  status = factor(status, levels = rev(status_levels)))

plot_a <- status |>
  count(window, status) |>
  group_by(window) |>
  mutate(pct = n / sum(n)) |>
  ungroup() |>
  mutate(label = if_else(pct >= 0.06,
                         paste0(scales::percent(pct, accuracy = 1), "\n(", scales::comma(n), ")"), ""),
         text_col = if_else(status == "Answered a survey", "white", PAL$ink))

fig1a <- ggplot(plot_a, aes(x = pct, y = window, fill = status)) +
  geom_col(width = 0.65, color = PAL$bg, linewidth = 0.6) +
  geom_text(aes(label = label, color = text_col),
            position = position_stack(vjust = 0.5), size = 3.6, lineheight = 0.9) +
  scale_fill_manual(values = c("Answered a survey" = PAL$absent, "No survey" = PAL$missing,
                               "Reinfected before window" = PAL$present),
                    breaks = status_levels, name = NULL) +
  scale_color_identity() +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.01))) +
  labs(
    title = "Only about half of infected participants answered a survey in each window",
    subtitle = paste0("The ", scales::comma(nrow(participants)),
                      " participants with a recorded first infection, by days since infection"),
    x = "Share of participants", y = NULL,
    caption = "Answered a survey = at least one survey in the window. Arizona CoVHORT, 2020-2026."
  ) +
  theme_lc() +
  theme(panel.grid.major.y = element_blank(), plot.caption.position = "plot")
save_fig(fig1a, "fig1a_followup.png", width = 10, height = 4.2)

# ---- Figure 1b: how many symptoms the checklist covered over time ------------
# A step line: the number of checklist symptoms that could be reported by each
# date. Start dates are the first date anyone reported the symptom [B8 stand-in].
steps <- item_start |>
  count(item_start, name = "added") |>
  arrange(item_start) |>
  mutate(on_checklist = cumsum(added))
last_date <- max(item_start$last_survey)
steps <- bind_rows(steps, tibble(item_start = last_date, added = 0,
                                 on_checklist = max(steps$on_checklist)))

n_at <- function(date) max(steps$on_checklist[steps$item_start <= as.Date(date)])
notes <- tibble(
  x = as.Date(c("2021-01-15", "2021-01-15", "2023-11-15")),
  y = c(13, 32, n_at("2023-12-31") + 1),
  label = c(paste0(n_at("2020-09-30"), " symptoms by September 2020\nfatigue, shortness of breath, GI,\nloss of smell or taste, headache..."),
            paste0("+", n_at("2020-12-31") - n_at("2020-09-30"), " in late 2020\nbrain fog, tinnitus, joint pain,\ndizziness, heart rate changes..."),
            paste0("+", n_at("2023-12-31") - n_at("2021-12-31"), " in late 2023\npost-exertional malaise, depression,\nmood swings, tingling...")),
  vjust = c(1, 0, 0)
)

fig1b <- ggplot(steps, aes(x = item_start, y = on_checklist)) +
  geom_step(color = PAL$absent, linewidth = 1.2) +
  geom_point(data = filter(steps, added > 0), color = PAL$absent, size = 1.8) +
  geom_text(data = notes, aes(x = x, y = y, label = label, vjust = vjust),
            hjust = 0, size = 3.5, lineheight = 0.95, color = PAL$ink) +
  scale_x_date(breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "year"),
               date_labels = "%Y", limits = as.Date(c("2020-03-01", "2026-12-31")),
               expand = expansion(mult = c(0, 0.01))) +
  scale_y_continuous(limits = c(0, 50), breaks = seq(0, 40, 10),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(
    title = "Symptoms were added to the checklist over time",
    subtitle = "Symptoms participants could report, by date. People infected earlier were never asked about later additions.",
    x = NULL, y = "Symptoms in the extract",
    caption = paste("Counts the 41 symptom items in this extract; the full survey checklist has more options, some combined here.",
                    "\nDates = first time anyone reported the symptom, a stand-in for when it was added (the study team's dates are pending).",
                    "\nThree other symptoms were added singly in 2021 and 2025. Arizona CoVHORT, 2020-2026.")
  ) +
  theme_lc() +
  theme(panel.grid.major.x = element_blank(), plot.caption.position = "plot")
save_fig(fig1b, "fig1b_checklist.png", width = 10, height = 5.2)

# ---- Table views ----------------------------------------------------------------
status |> count(window, status) |> pivot_wider(names_from = window, values_from = n) |> print()
print(steps)
