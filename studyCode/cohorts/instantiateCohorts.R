# cgm -----
cgm_codes <- importCodelist(here("codelist", "cgm"))

cdm$cgm <- conceptCohort(cdm,
                         conceptSet = cgm_codes,
                         name = "cgm",
                         exit = "event_start_date")

# iud -----
iud_codes <- importCodelist(here("codelist", "iud"))

cdm$iud <- conceptCohort(cdm,
                         conceptSet = iud_codes,
                         name = "iud",
                         exit = "event_start_date")

# dressings -----
dress_codes <- importCodelist(here("codelist", "dressings"))

cdm$antimicrobial_dressings <- conceptCohort(cdm,
                         conceptSet = dress_codes,
                         name = "antimicrobial_dressings",
                         exit = "event_start_date")

# bind
cdm <- bind(cdm$cgm,
            cdm$iud,
            cdm$antimicrobial_dressings,
            name = "study_cohorts")

cgm_cohorts <- settings(cdm$cgm) |> pull(cohort_name)
iud_cohorts <- settings(cdm$iud) |> pull(cohort_name)
dress_cohorts <- settings(cdm$antimicrobial_dressings) |> pull(cohort_name)

cdm$study_cohorts <- cdm$study_cohorts |>
  requirePriorObservation(minPriorObservation = 365,
                          atFirst = TRUE,
                          cohortId = c(cgm_cohorts, iud_cohorts)) |>
  requirePriorObservation(minPriorObservation = 30,
                          atFirst = TRUE,
                          cohortId = dress_cohorts) |>
  requireInDateRange(dateRange = study_period,
                     indexDate = "cohort_end_date") |>
  requireSex(sex = "Female",
             cohortId = iud_cohorts) |>
  requireAge(ageRange = c(18, 55),
             cohortId = iud_cohorts) |>
  padCohortEnd(cohortId = cgm_cohorts,
               days = 90,
               collapse = TRUE) |>
  collapseCohorts(cohortId = cgm_cohorts,
                  gap = 90)

### Diabetes

diabetes_cl <- importCodelist(here("codelist", "diabetes"))

cdm$diabetes <- conceptCohort(cdm = cdm,
                              conceptSet = diabetes_cl,
                              name = "diabetes",
                              exit = "event_start_date") |>
  requireIsFirstEntry() |>
  exitAtObservationEnd()

