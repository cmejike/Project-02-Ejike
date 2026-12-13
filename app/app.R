# =============================================================================
# LC Symptom Explorer  -  app/app.R
# A one-page Shiny explorer of the Project 2 figures. Pick a symptom, a
# resolution rule and the spacing between symptom-free surveys; the figures
# redraw with the same definitions as scripts 01-04 (Aim 1 decisions log).
#
# Run from the project root (after scripts 01-04):  shiny::runApp("app")
# Reads only the processed, de-identified files in data/processed/.
# =============================================================================

library(shiny)
library(bslib)
library(tidyverse)
library(ggalluvial)

# ---- Data (paths relative to the project root) ------------------------------
root <- if (file.exists("data/processed/participants.csv")) "." else ".."
participants <- read_csv(file.path(root, "data/processed/participants.csv"), show_col_types = FALSE)
surveys      <- read_csv(file.path(root, "data/processed/surveys_index.csv"), show_col_types = FALSE)
items        <- read_csv(file.path(root, "data/processed/item_start.csv"), show_col_types = FALSE)
addResourcePath("figs", normalizePath(file.path(root, "images")))

MIN_QUALIFY <- 100   # symptoms need >= 100 participants at days 90-180
MIN_N       <- 20    # hide shares based on fewer than 20 participants

PAL <- list(ink = "#2b2622", muted = "#6b5e55", grid = "#efe6dc", bg = "#fffdf9",
            present = "#d9653b", absent = "#1f7fa6", missing = "#ece5dc",
            censored = "#7a6a5e", light = "#7fb6d0", dark = "#0f4560", accent = "#b5532f")

windows <- tibble(window = c("90-180", "181-365", "366-548"),
                  start = c(90, 181, 366), end = c(180, 365, 548))

# Cohort: first infection, eligible at days 90-180 (study team's definition)
cohort <- participants |> filter(has_onset1, elig_90_180 == 1)

# Answered surveys, long format: one row per participant x symptom x survey
answered <- surveys |>
  filter(record_id %in% cohort$record_id) |>
  select(record_id, days_from_infection, all_of(items$item)) |>
  pivot_longer(-c(record_id, days_from_infection), names_to = "item", values_to = "value") |>
  filter(!is.na(value)) |>
  left_join(select(items, item, symptom), by = "item") |>
  arrange(symptom, record_id, days_from_infection)

# Qualifying = reported at days 90-180 [B1]; keep symptoms with enough people
qualifying <- answered |>
  filter(value == 1, days_from_infection >= 90, days_from_infection <= 180) |>
  group_by(symptom, record_id) |>
  summarise(q_day = min(days_from_infection), .groups = "drop")
symptom_n <- count(qualifying, symptom, name = "n") |> filter(n >= MIN_QUALIFY) |> arrange(desc(n))
answered   <- answered |> filter(symptom %in% symptom_n$symptom)
qualifying <- qualifying |> filter(symptom %in% symptom_n$symptom)

# ---- Resolution rules (same logic as scripts/01_clean_data.R) ---------------
find_resolution <- function(days, value, q_day, min_gap) {
  d <- days[days > q_day]; v <- value[days > q_day]
  lenient <- if (any(v == 0)) d[which(v == 0)[1]] else NA_real_
  strict <- NA_real_; i <- 1
  while (i <= length(v)) {
    if (v[i] == 0) {
      j <- i
      while (j < length(v) && v[j + 1] == 0) j <- j + 1
      ok <- which(d[i:j] - d[i] >= min_gap & seq_along(i:j) >= 2)
      if (length(ok) > 0) { strict <- d[i:j][ok[1]]; break }
      i <- j + 1
    } else i <- i + 1
  }
  c(lenient = lenient, strict = strict)
}

# Which windows each participant answered each symptom in
answered_windows <- answered |>
  crossing(windows) |>
  filter(days_from_infection >= start, days_from_infection <= end) |>
  distinct(symptom, record_id, window)

resolution_shares <- function(min_gap) {
  res <- answered |>
    inner_join(qualifying, by = c("symptom", "record_id")) |>
    group_by(symptom, record_id) |>
    summarise(r = list(find_resolution(days_from_infection, value, first(q_day), min_gap)),
              .groups = "drop") |>
    mutate(lenient = map_dbl(r, "lenient"), strict = map_dbl(r, "strict")) |>
    select(-r) |>
    pivot_longer(c(lenient, strict), names_to = "rule", values_to = "confirm_day")
  res |>
    crossing(windows) |>
    left_join(mutate(answered_windows, in_window = TRUE), by = c("symptom", "record_id", "window")) |>
    mutate(resolved_before = !is.na(confirm_day) & confirm_day < start,
           observed = resolved_before | coalesce(in_window, FALSE),
           resolved = !is.na(confirm_day) & confirm_day <= end) |>
    filter(observed) |>
    group_by(symptom, rule, window) |>
    summarise(n = n(), resolved = mean(resolved), .groups = "drop") |>
    filter(n >= MIN_N)
}

# ---- Symptom states per window for the alluvial [B1, D1] ---------------------
symptom_states <- function(sym) {
  q <- qualifying |> filter(symptom == sym)
  answered |>
    filter(symptom == sym, record_id %in% q$record_id) |>
    crossing(windows) |>
    filter(days_from_infection >= start, days_from_infection <= end) |>
    group_by(record_id, window) |>
    summarise(present = any(value == 1), .groups = "drop") |>
    right_join(crossing(record_id = q$record_id, windows), by = c("record_id", "window")) |>
    left_join(select(cohort, record_id, days_to_reinf), by = "record_id") |>
    mutate(state = case_when(
      is.na(present) & !is.na(days_to_reinf) & days_to_reinf <= start ~ "Censored at reinfection",
      is.na(present) ~ "Missing",
      present        ~ "Present",
      TRUE           ~ "Absent"),
      state  = factor(state, levels = c("Present", "Absent", "Missing", "Censored at reinfection")),
      window = factor(window, levels = windows$window))
}

theme_app <- theme_minimal(base_size = 14) +
  theme(text = element_text(color = PAL$ink), axis.text = element_text(color = PAL$muted),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = PAL$grid, linewidth = 0.3),
        legend.position = "top", legend.justification = "left",
        plot.background = element_rect(fill = PAL$bg, color = NA),
        panel.background = element_rect(fill = PAL$bg, color = NA))

# ---- UI -----------------------------------------------------------------------
app_theme <- bs_theme(
  version = 5, bg = "#f7f1e8", fg = PAL$ink, primary = PAL$accent,
  base_font = font_collection("Inter", "system-ui", "sans-serif"),
  heading_font = font_collection("Fraunces", "Georgia", "serif"),
  "card-bg" = PAL$bg, "card-border-color" = "#eadfd3", "border-radius" = "14px"
)

stat_card <- function(id, label) {
  card(card_body(
    div(textOutput(id, inline = TRUE), style = "font-family: Georgia, serif; font-size: 2rem; font-weight: 600;"),
    div(label, style = paste0("color:", PAL$muted, "; font-size: 0.85rem;"))
  ))
}

ui <- page_sidebar(
  theme = app_theme,
  title = div(style = "padding: 6px 8px;",
    div("ARIZONA COVHORT · LONG COVID",
        style = paste0("font-size: 0.75rem; letter-spacing: 0.08em; font-weight: 600; color:", PAL$accent, ";")),
    div("LC Symptom Explorer", style = "font-family: Georgia, serif; font-size: 1.7rem; font-weight: 600;"),
    div("How individual symptoms persist, resolve and go missing after infection",
        style = paste0("font-size: 0.95rem; color:", PAL$muted, ";"))
  ),
  sidebar = sidebar(
    width = 310, bg = PAL$bg,
    selectInput("symptom", "Symptom", choices = symptom_n$symptom, selected = "Fatigue"),
    radioButtons("rule", "Resolution rule",
                 choices = c("Lenient: absent on one survey" = "lenient",
                             "Strict: absent on two consecutive surveys" = "strict"),
                 selected = "strict"),
    sliderInput("gap", "Minimum spacing (strict rule)", min = 0, max = 90, value = 60,
                step = 15, post = " days"),
    div(paste0("Symptoms reported by at least ", MIN_QUALIFY,
               " participants at days 90-180. Shares based on fewer than ", MIN_N,
               " participants are hidden. Descriptive only."),
        style = paste0("font-size: 0.8rem; color:", PAL$muted,
                       "; background: #f7f1e8; border-radius: 10px; padding: 10px 12px;"))
  ),
  navset_pill(
    nav_panel("Transitions",
      layout_columns(col_widths = c(4, 4, 4),
        stat_card("n_q", "reported it at days 90-180"),
        stat_card("still", "still reporting it at days 366-548"),
        stat_card("miss", "missing at days 366-548")),
      card(card_header(textOutput("alluvial_title")), plotOutput("alluvial", height = "430px"),
           card_footer("Present = reported on any survey in the window. Missing = no answered survey. Follow-up ends at reinfection."))
    ),
    nav_panel("Resolution",
      layout_columns(col_widths = c(6, 6),
        stat_card("res_181", "resolved by days 181-365"),
        stat_card("res_366", "resolved by days 366-548")),
      card(card_header(textOutput("dot_title")), plotOutput("dots", height = "560px"),
           card_footer("Among participants who reported the symptom at days 90-180 and were still observed. The selected symptom is highlighted."))
    ),
    nav_panel("Data completeness",
      card(tags$img(src = "figs/fig1a_followup.png", style = "width:100%; max-width: 1000px;")),
      card(tags$img(src = "figs/fig1b_checklist.png", style = "width:100%; max-width: 1000px;"))
    ),
    nav_panel("Definitions",
      card(card_body(
        tags$ul(
          tags$li(tags$b("Time zero: "), "the first recorded infection. Surveys are grouped into windows of days 90-180, 181-365 and 366-548."),
          tags$li(tags$b("Present in a window: "), "reported on any survey in that window (decision B1)."),
          tags$li(tags$b("Strict resolution: "), "absent on two consecutive answered surveys, the second at least the chosen number of days after the first; a missed survey does not break the sequence (B3, B6)."),
          tags$li(tags$b("Lenient resolution: "), "absent on one survey (sensitivity rule, F1)."),
          tags$li(tags$b("Reinfection: "), "follow-up ends at the last survey before a reinfection (D1)."),
          tags$li(tags$b("Symptoms not asked: "), "a 0 before anyone ever reported a symptom is treated as missing, a stand-in until the study team's recoding logic arrives.")
        ),
        p("Data: de-identified extract of the Arizona CoVHORT, 2020-2026.",
          style = paste0("color:", PAL$muted, "; font-size: 0.85rem;"))
      ))
    )
  )
)

# ---- Server ---------------------------------------------------------------------
server <- function(input, output, session) {
  shares <- reactive(resolution_shares(input$gap)) |> bindCache(input$gap)
  states <- reactive(symptom_states(input$symptom)) |> bindCache(input$symptom)

  observe({
    updateSliderInput(session, "gap",
                      label = if (input$rule == "lenient") "Minimum spacing (strict rule only)"
                              else "Minimum spacing (strict rule)")
  })

  # Transitions tab
  pct_state <- function(st) {
    s <- states() |> filter(window == "366-548")
    scales::percent(mean(s$state == st), accuracy = 1)
  }
  output$n_q   <- renderText(scales::comma(n_distinct(states()$record_id)))
  output$still <- renderText(pct_state("Present"))
  output$miss  <- renderText(pct_state("Missing"))
  output$alluvial_title <- renderText(paste0("Where ", tolower(input$symptom),
                                             " reported at 3-6 months goes over the next year"))
  output$alluvial <- renderPlot({
    st <- states()
    ggplot(st, aes(x = window, stratum = state, alluvium = record_id, fill = state)) +
      geom_flow(alpha = 0.45, width = 0.3) +
      geom_stratum(width = 0.3, color = PAL$bg, linewidth = 0.3) +
      scale_fill_manual(values = c(PAL$present, PAL$absent, PAL$missing, PAL$censored),
                        drop = FALSE, name = NULL) +
      scale_x_discrete(labels = paste("Days", windows$window)) +
      labs(x = NULL, y = "Participants") +
      theme_app + theme(panel.grid.major.x = element_blank())
  }, bg = PAL$bg)

  # Resolution tab
  sel <- reactive(shares() |> filter(rule == input$rule))
  res_for <- function(w) {
    v <- sel() |> filter(symptom == input$symptom, window == w) |> pull(resolved)
    if (length(v)) scales::percent(v, accuracy = 1) else "n < 20"
  }
  output$res_181 <- renderText(res_for("181-365"))
  output$res_366 <- renderText(res_for("366-548"))
  output$dot_title <- renderText(if (input$rule == "strict")
    paste0("Share resolved under the strict rule, ", input$gap, "+ days between surveys")
    else "Share resolved under the lenient rule")
  output$dots <- renderPlot({
    d <- sel() |>
      filter(window != "90-180") |>
      select(symptom, window, resolved) |>
      pivot_wider(names_from = window, values_from = resolved) |>
      arrange(desc(`366-548`)) |>
      mutate(symptom = factor(symptom, levels = symptom),
             chosen = symptom == input$symptom)
    ggplot(d, aes(y = symptom)) +
      geom_segment(aes(x = `181-365`, xend = `366-548`, yend = symptom),
                   color = PAL$light, linewidth = 0.8) +
      geom_point(aes(x = `181-365`), color = PAL$light, size = 2.6) +
      geom_point(aes(x = `366-548`), color = PAL$dark, size = 3) +
      geom_text(aes(x = `366-548`, label = scales::percent(`366-548`, accuracy = 1)),
                hjust = -0.5, size = 4, color = PAL$ink) +
      scale_x_continuous(labels = scales::percent, limits = c(0, 1.08), breaks = seq(0, 1, 0.25)) +
      labs(x = "Resolved (light = days 181-365, dark = days 366-548)", y = NULL) +
      theme_app +
      theme(panel.grid.major.y = element_blank(),
            axis.text.y = element_text(
              color = ifelse(levels(d$symptom) == input$symptom, PAL$accent, PAL$ink),
              face  = ifelse(levels(d$symptom) == input$symptom, "bold", "plain")))
  }, bg = PAL$bg)
}

shinyApp(ui, server)
