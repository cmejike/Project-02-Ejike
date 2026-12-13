# Data

De-identified extract of the Arizona CoVHORT provided by the study team. The study team approved sharing it in this repository.

- `raw/covhort_extract.csv`: the extract as received.
- `processed/`: files built by `scripts/01_clean_data.R`. Re-run that script to rebuild them.

## Codebook: `raw/covhort_extract.csv`

One row per participant per survey (66,808 rows, 9,135 participants, May 2020 to November 2026).

| Variable | Type | Description |
|:---|:---|:---|
| (first column, unnamed) | integer | Row number from the export; not used |
| `record_id` | integer | De-identified participant ID |
| `surveydate` | date | Date the survey was completed |
| `complete` | integer | Survey completion status (2 = complete, 0 = incomplete) |
| `surveyrank` | text | Acute (first survey after infection) or Followup |
| `form_name` | text | Survey version (e.g. `covhort_survey`, `covhort_3_survey`, `six_week`, `tpcc_6` to `tpcc_24`) |
| `onset_num_derived` | integer | Which recorded infection the survey refers to (1 = first) |
| `days_from_infection` | integer | Days from that infection's onset to the survey |
| `onset_year` | integer | Year of that infection's onset |
| `symptom_nb` | integer | Number of symptoms reported on the survey; not used |
| `pasc90_180_eligible`, `pasc181_365_eligible`, `pasc366_548_eligible` | 0/1 | Study team's eligibility flags for the Long COVID assessment in each window |
| `pasc90_180_by_onset`, `pasc181_365_by_onset`, `pasc366_548_by_onset` | 0/1 | Study team's Long COVID flags by infection, per window |
| `age_cat` | text | Age group |
| `sex` | text | Sex |
| `vax_before_infection_filtered` | text | Vaccinated before the infection |
| `days_to_reinfection` | integer | Days from the infection to the next recorded infection |
| `control_to_case` | 0/1 | Study team's flag for participants who enrolled uninfected and later reported an infection (to confirm with the study team); not used |
| `symptom___<item>` | 0/1 | 43 symptom checklist items (1 = reported on this survey). A 0 can mean "not asked" for items added to the checklist later; see `scripts/01_clean_data.R` |

## Processed files

| File | One row per | Key columns |
|:---|:---|:---|
| `participants.csv` | participant | `onset_date_1` (index infection), `has_onset1`, `elig_90_180`, `reinfection_date`, `days_to_reinf`, `vaccinated`, `onset_year_group` |
| `surveys_index.csv` | survey after the index infection (censored at reinfection) | `days_from_infection`, symptom items with "not asked" recoded to missing |
| `symptom_states.csv` | participant x focus symptom x window | `state`: Present, Absent (never / previously present), Missing, Censored at reinfection |
| `resolution.csv` | participant x symptom reported at days 90-180 | `q_day` (qualifying survey), `lenient_day`, `strict_day` (day resolution was confirmed under each rule), `last_day`, `late_item` |
| `item_start.csv` | symptom item | `item_start` (first date anyone reported it, a stand-in for when it was added), `last_survey` |
