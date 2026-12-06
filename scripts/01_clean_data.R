# =============================================================================
# 01_clean_data.R
# Builds the analysis files for Figures 1-3 from the de-identified extract.
#
# Input : data/raw/covhort_extract.csv  (one row per participant per survey)
# Output: data/processed/participants.csv     one row per participant
#         data/processed/surveys_index.csv    surveys after the index infection
#         data/processed/symptom_states.csv   participant x symptom x window state
#         data/processed/resolution.csv       qualifying participant x symptom,
#                                             with resolution timing per rule
#
# Definitions follow the Aim 1 decisions log (IDs in brackets):
#   [A1/A2] index infection = first recorded onset (onset_num_derived == 1)
#   [A3]    time zero = onset date = surveydate - days_from_infection
#   [B1]    qualifying symptom = reported on >= 1 survey 90-180 days after onset
#   [B3/B6] sustained resolution = absent on two consecutive answered surveys,
#           the second >= MIN_GAP days after the first; first time it happens
#   [F1]    lenient resolution = absent on one survey
#   [D1]    follow-up censored at the last survey before a reinfection
#   [B8]    symptoms not on a survey version are recoded as missing
# =============================================================================

library(tidyverse)
library(here)

# ---- Settings you can change -------------------------------------------------
MIN_GAP <- 60          # [B3] days between the two symptom-free surveys (0 = no spacing rule)
USE_INCOMPLETE <- TRUE # [F8] TRUE = use any survey with the item answered; FALSE = complete only

# Symptoms shown in Figure 2: five on the checklist since 2020, spanning slowest to
# fastest to resolve in Figure 3
FOCUS_SYMPTOMS <- c(
  anxious     = "Anxiety",
  gastro      = "Gastrointestinal symptoms",
  fatigue     = "Fatigue",
  cough       = "Cough",
  smell_taste = "Loss of smell or taste"
)

# Plain-language names for every checklist item (used for Figure 3's full ranking)
SYMPTOM_LABELS <- c(
  fever = "Fever", sore_throat = "Sore throat", cough = "Cough",
  sob = "Shortness of breath", chest = "Chest pain or tightness", cold = "Cold-like symptoms",
  fatigue = "Fatigue", aches = "Body aches", chills = "Chills",
  gastro = "Gastrointestinal symptoms", headache = "Headache",
  bone_nerve_pain = "Bone or nerve pain", conjunctivitis = "Conjunctivitis",
  skin = "Skin symptoms", loss_speech_movement = "Loss of speech or movement",
  joint_pain_etc = "Joint pain", menstrual = "Menstrual changes", vision = "Vision changes",
  fog = "Brain fog", dizziness = "Dizziness", tinnitus = "Tinnitus",
  gastro_eat_less = "Eating less", heartrate = "Heart rate changes",
  hbp = "High blood pressure", insomnia = "Insomnia", pics = "PICS",
  anxious = "Anxiety", smell_taste = "Loss of smell or taste",
  pem = "Post-exertional malaise", psorc = "PSORC", pborm = "PBORM",
  tingling_numb = "Tingling or numbness", ed = "Erectile dysfunction",
  gastro_weight_loss = "Weight loss", depression = "Depression",
  nightmares_trauma = "Nightmares or trauma", mood_swings = "Mood swings",
  hair = "Hair loss", eat_more = "Eating more", bruise_or_bleed = "Bruising or bleeding",
  edema = "Swelling (edema)"
)
LATE_ITEM_DATE <- as.Date("2020-09-30")  # items first reported after this were added later

# Post-infection windows (days since onset), matching the study team's PASC windows
WINDOWS <- tibble(
  window = factor(c("Days 0-89", "Days 90-180", "Days 181-365", "Days 366-548"),
                  levels = c("Days 0-89", "Days 90-180", "Days 181-365", "Days 366-548")),
  start  = c(0, 90, 181, 366),
  end    = c(89, 180, 365, 548)
)

# ---- 1. Read the extract -----------------------------------------------------
raw <- read_csv(here("data", "raw", "covhort_extract.csv"),
                show_col_types = FALSE, name_repair = "unique_quiet") |>
  select(-any_of(c("...1", "X1"))) |>              # drop the leftover row-number column
  mutate(surveydate = as.Date(surveydate),
         survey_id = row_number())               # unique key: some participants have two surveys on one date

symptom_cols <- names(raw)[startsWith(names(raw), "symptom___")]
symptom_cols <- setdiff(symptom_cols, c("symptom___none", "symptom___other"))

# ---- 2. Recode symptoms that were not asked as missing [B8] -----------------
# The study team's recoding logic has not arrived yet. Until it does, two
# proxies mark an item as "not asked":
#   (a) the survey is dated before the first time anyone reported the item
#       (a stand-in for the date the item was added to the checklist), and
#   (b) the item was never reported on that survey form across >= 50 surveys
#       (a stand-in for the item not being on that form).
item_start <- raw |>
  pivot_longer(all_of(symptom_cols), names_to = "item", values_to = "value") |>
  filter(value == 1) |>
  group_by(item) |>
  summarise(item_start = min(surveydate), .groups = "drop")

item_form <- raw |>
  pivot_longer(all_of(symptom_cols), names_to = "item", values_to = "value") |>
  group_by(item, form_name) |>
  summarise(n_surveys = n(), n_reports = sum(value == 1, na.rm = TRUE), .groups = "drop") |>
  mutate(not_on_form = n_surveys >= 50 & n_reports == 0)

# ---- 3. Participants and the index infection [A1-A3] -------------------------
onset_dates <- raw |>
  filter(!is.na(onset_num_derived)) |>
  mutate(onset_date = surveydate - days_from_infection) |>
  group_by(record_id, onset_num_derived) |>
  summarise(onset_date = first(onset_date), .groups = "drop") |>
  pivot_wider(names_from = onset_num_derived, values_from = onset_date,
              names_prefix = "onset_date_")

first_value <- function(x) first(x[!is.na(x)])

participants <- raw |>
  group_by(record_id) |>
  summarise(
    any_onset  = any(!is.na(onset_num_derived)),
    has_onset1 = any(onset_num_derived == 1, na.rm = TRUE),
    age_cat    = first_value(age_cat),
    sex        = first_value(na_if(sex, 99)),
    .groups = "drop"
  ) |>
  left_join(onset_dates, by = "record_id")

# Eligibility and vaccination come from the index-infection rows only
index_info <- raw |>
  filter(onset_num_derived == 1) |>
  group_by(record_id) |>
  summarise(
    onset_year  = first(onset_year),
    vaccinated  = first_value(vax_before_infection_filtered),
    elig_90_180  = max(pasc90_180_eligible),
    elig_181_365 = max(pasc181_365_eligible),
    elig_366_548 = max(pasc366_548_eligible),
    .groups = "drop"
  )

participants <- participants |>
  left_join(index_info, by = "record_id") |>
  mutate(
    sex = factor(sex, levels = c(1, 2), labels = c("Male", "Female")),  # check codes against the dictionary
    vaccinated = factor(vaccinated, levels = c(0, 1),
                        labels = c("Not vaccinated", "Vaccinated")),
    onset_year_group = case_when(
      onset_year %in% 2020 ~ "2020",
      onset_year %in% 2021 ~ "2021",
      onset_year %in% 2022 ~ "2022",
      onset_year >= 2023   ~ "2023-2026",
      TRUE ~ NA_character_            # includes the 4 onsets dated 2019 (flagged for the study team)
    ),
    reinfection_date = onset_date_2,
    # [D1] days from index onset to reinfection (NA if no reinfection)
    days_to_reinf = as.numeric(onset_date_2 - onset_date_1)
  )

# ---- 4. Surveys after the index infection, censored at reinfection [D1] -----
surveys_index <- raw |>
  filter(onset_num_derived == 1, days_from_infection >= 0) |>
  { \(d) if (USE_INCOMPLETE) d else filter(d, complete == 2) }() |>
  left_join(select(participants, record_id, reinfection_date), by = "record_id") |>
  # drop index-infection surveys dated on or after a reinfection onset
  filter(is.na(reinfection_date) | surveydate < reinfection_date) |>
  select(survey_id, record_id, surveydate, days_from_infection, form_name, complete,
         all_of(symptom_cols)) |>
  arrange(record_id, days_from_infection)

# apply the "not asked" proxies
surveys_long <- surveys_index |>
  pivot_longer(all_of(symptom_cols), names_to = "item", values_to = "value") |>
  left_join(item_start, by = "item") |>
  left_join(select(item_form, item, form_name, not_on_form), by = c("item", "form_name")) |>
  mutate(value = if_else(surveydate < item_start | coalesce(not_on_form, FALSE),
                         NA_real_, value)) |>
  select(-item_start, -not_on_form)

surveys_index <- surveys_long |>
  pivot_wider(names_from = item, values_from = value)

# ---- 5. Symptom state in each window (Figure 2) -----------------------------
# Cohort: index-infection participants eligible at days 90-180
cohort <- participants |> filter(has_onset1, elig_90_180 == 1)

focus <- surveys_long |>
  filter(record_id %in% cohort$record_id,
         item %in% paste0("symptom___", names(FOCUS_SYMPTOMS))) |>
  mutate(symptom = FOCUS_SYMPTOMS[str_remove(item, "symptom___")]) |>
  filter(!is.na(value))                                 # answered surveys only

# Was the symptom reported at any earlier answered survey?
focus <- focus |>
  arrange(record_id, symptom, days_from_infection) |>
  group_by(record_id, symptom) |>
  mutate(ever_before = lag(cummax(value), default = 0)) |>
  ungroup()

window_of <- function(days) {
  cut(days, breaks = c(-Inf, 89, 180, 365, 548, Inf),
      labels = c(levels(WINDOWS$window), "After 548"))
}

# [B1] present in a window = reported on any survey in that window;
# absent = every answered survey in the window reports it absent
by_window <- focus |>
  mutate(window = window_of(days_from_infection)) |>
  filter(window != "After 548") |>
  group_by(record_id, symptom, window) |>
  summarise(any_present = any(value == 1),
            ever_before_window = first(ever_before) == 1,
            .groups = "drop")

symptom_states <- cohort |>
  select(record_id, days_to_reinf) |>
  crossing(symptom = unname(FOCUS_SYMPTOMS), WINDOWS) |>
  left_join(by_window, by = c("record_id", "symptom", "window")) |>
  arrange(record_id, symptom, window) |>
  group_by(record_id, symptom) |>
  mutate(
    # reported at any time before this window (earlier windows or earlier surveys)
    seen_before = lag(cummax(coalesce(any_present, FALSE)), default = FALSE) |
                  coalesce(ever_before_window, FALSE),
    state = case_when(
      !is.na(days_to_reinf) & days_to_reinf <= start & is.na(any_present) ~ "Censored at reinfection",
      is.na(any_present) ~ "Missing",
      any_present        ~ "Present",
      seen_before        ~ "Absent, previously present",
      TRUE               ~ "Absent, never present"
    )
  ) |>
  ungroup() |>
  select(record_id, symptom, window, state)

# ---- 6. Resolution timing (Figure 3) -----------------------------------------
# For each participant x symptom that qualifies [B1], walk forward through the
# answered surveys after the first qualifying report and find the first time
# each resolution rule is met. confirm_day = day the rule is first satisfied.
find_resolution <- function(days, value, q_day, min_gap) {
  after <- days > q_day
  d <- days[after]; v <- value[after]
  lenient <- if (any(v == 0)) d[which(v == 0)[1]] else NA_real_
  strict <- NA_real_
  i <- 1
  while (i <= length(v)) {
    if (v[i] == 0) {
      # run of consecutive symptom-free answered surveys starting at i
      j <- i
      while (j < length(v) && v[j + 1] == 0) j <- j + 1
      ok <- which(d[i:j] - d[i] >= min_gap & seq_along(i:j) >= 2)
      if (length(ok) > 0) { strict <- d[i:j][ok[1]]; break }
      i <- j + 1
    } else {
      i <- i + 1
    }
  }
  tibble(lenient_day = lenient, strict_day = strict,
         last_day = if (length(d)) max(d) else q_day)
}

# Resolution is computed for every checklist item, not only the four in Figure 2
answered_all <- surveys_long |>
  filter(record_id %in% cohort$record_id, !is.na(value)) |>
  mutate(stem = str_remove(item, "symptom___"),
         symptom = coalesce(SYMPTOM_LABELS[stem], stem)) |>
  arrange(record_id, symptom, days_from_infection)

resolution <- answered_all |>
  group_by(record_id, symptom, item) |>
  filter(any(value == 1 & days_from_infection >= 90 & days_from_infection <= 180)) |>
  summarise(
    q_day = min(days_from_infection[value == 1 & days_from_infection >= 90 &
                                      days_from_infection <= 180]),
    res = list(find_resolution(days_from_infection, value, q_day, MIN_GAP)),
    .groups = "drop"
  ) |>
  unnest(res) |>
  left_join(item_start, by = "item") |>
  mutate(late_item = item_start > LATE_ITEM_DATE) |>
  select(-item_start) |>
  left_join(select(participants, record_id, vaccinated, onset_year_group),
            by = "record_id")

# ---- 7. Save -------------------------------------------------------------------
dir.create(here("data", "processed"), showWarnings = FALSE)
write_csv(participants,   here("data", "processed", "participants.csv"))
write_csv(surveys_index,  here("data", "processed", "surveys_index.csv"))
write_csv(symptom_states, here("data", "processed", "symptom_states.csv"))
write_csv(resolution,     here("data", "processed", "resolution.csv"))
# First report date of each checklist item (stand-in for when it was added) [B8]
item_start |>
  mutate(stem = str_remove(item, "symptom___"),
         symptom = coalesce(SYMPTOM_LABELS[stem], stem),
         last_survey = max(raw$surveydate, na.rm = TRUE)) |>
  select(item, symptom, item_start, last_survey) |>
  write_csv(here("data", "processed", "item_start.csv"))

# ---- 8. Checks printed to the console ----------------------------------------
message("Participants: ", nrow(participants),
        " | with any onset: ", sum(participants$any_onset),
        " | with index onset (onset 1): ", sum(participants$has_onset1),
        " | eligible at days 90-180: ", nrow(cohort))
message("Index surveys kept: ", nrow(surveys_index))
message("Qualifying participant x symptom pairs: ", nrow(resolution))
print(count(resolution, symptom, sort = TRUE), n = Inf)
