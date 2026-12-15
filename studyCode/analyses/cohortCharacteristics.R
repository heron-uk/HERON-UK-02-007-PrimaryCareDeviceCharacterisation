### IUD
iud_brands <- iud_cohorts[!iud_cohorts %in% c("iud", "10years", "5years")]

results[["chars_iud"]] <- summariseCharacteristics(
  cdm$study_cohorts,
  cohortId = "iud",
  cohortIntersectFlag = list(
    "summarise duration" = list(
      targetCohortTable = "study_cohorts",
      targetCohortId = c("10years", "5years"),
      window = c(0,0)
    ),
    "summarise brand" = list(
      targetCohortTable = "study_cohorts",
      targetCohortId = iud_brands,
      window = c(0,0)
    )
  ),
  conceptIntersectFlag = list(
    "procedure recorded (0, 0)" = list(
      conceptSet = list("insertion" = c(4275113, 44792288),
                        "replacement" = c(4186930),
                        "removal" = c(37166976),
                        "iud procedure unspecified" = c(4074298)),
      window = c(0, 0)
    ),
    "procedure recorded (-7, 7)" = list(
      conceptSet = list("insertion" = c(4275113, 44792288),
                        "replacement" = c(4186930),
                        "removal" = c(37166976),
                        "iud procedure unspecified" = c(4074298)),
      window = c(-7, 7)
    )
  )
  )

### CGM
cgm_brands <- cgm_cohorts[!cgm_cohorts %in% c("cgm")]

results[["chars_cgm"]] <- summariseCharacteristics(
  cdm$study_cohorts,
  cohortId = "cgm",
  ageGroup = list(c(0, 17), c(18, 64), c(65, 150)),
  cohortIntersectFlag = list(
    "summarise brand" = list(
      targetCohortTable = "study_cohorts",
      targetCohortId = cgm_brands,
      window = c(0,0)
  ),
  "diabetes (-Inf, 0)" = list(
    targetCohortTable = "diabetes",
    window = c(-Inf, 0)
  )
  )
)

### Dressings
dress_types <- dress_cohorts[dress_cohorts %in% c("dacc_dressing", "honey_dressing", "iodine_dressing", "phmb_dressing", "silver_dressing")]
dress_brands <- dress_cohorts[!dress_cohorts %in% c("antimicrobial_dressing", dress_types)]

results[["chars_dress"]] <- summariseCharacteristics(
  cdm$study_cohorts,
  cohortId = "antimicrobial_dressing",
  ageGroup = list(c(0, 17), c(18, 64), c(65, 150)),
  cohortIntersectFlag = list(
    "summarise brand" = list(
      targetCohortTable = "study_cohorts",
      targetCohortId = dress_brands,
      window = c(0,0)
    ),
    "summarise dressing type" = list(
      targetCohortTable = "study_cohorts",
      targetCohortId = dress_types,
      window = c(0, 0)
    )
  )
)

### LSC
results[["lsc"]] <- summariseLargeScaleCharacteristics(
  cdm$study_cohorts,
  cohortId = c("cgm", "iud", "antimicrobial_dressing"),
  window = list(c(-Inf, -366), c(-365, -31), c(-30, -1), c(0, 0), c(1, 30), c(31, 365),
                c(366, Inf)),
  eventInWindow = c("condition_occurrence", "procedure_occurrence",
                    "drug_exposure")
)
