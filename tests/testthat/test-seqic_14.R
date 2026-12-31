###___________________________________________________________________________
# Test datasets ----
###___________________________________________________________________________

# Primary test dataset
#
# The AIS fields contain nonqualifying codes so the original ICD-based
# denominator and numerator expectations remain unchanged.
test_data <- tibble::tibble(
  id = 1:8,
  level = c("I", "I", "II", "II", "III", "III", "IV", "V"),

  dx1 = c(
    "S42301B",
    "S72001C",
    "S82001A",
    NA_character_,
    "S92501B",
    "S42301B",
    "S42301B",
    "S42301B"
  ),

  dx2 = c(
    NA_character_,
    NA_character_,
    NA_character_,
    "S52601B",
    NA_character_,
    NA_character_,
    NA_character_,
    NA_character_
  ),

  ais1 = rep("000000.1", 8),
  ais2 = rep("000000.1", 8),

  abx = c(
    "Yes",
    "Yes",
    "Yes",
    "Yes",
    "No",
    "No",
    "Yes",
    "Yes"
  ),

  abx_time = c(
    45,
    90,
    30,
    60,
    NA_real_,
    NA_real_,
    55,
    40
  )
)


# Focused dataset for testing AIS qualification
ais_test_data <- tibble::tibble(
  id = 1:6,
  level = rep("I", 6),

  dx1 = rep("S92501A", 6),
  dx2 = rep("S92501A", 6),

  ais1 = c(
    "713001.3",
    "8130036",
    "713001.2",
    "713004.3",
    "000000.1",
    NA_character_
  ),

  ais2 = c(
    "000000.1",
    "000000.1",
    "000000.1",
    "000000.1",
    "813002.4",
    NA_character_
  ),

  abx = rep("Yes", 6),

  abx_time = c(
    30,
    60,
    20,
    20,
    45,
    15
  )
)


###___________________________________________________________________________
# Structure tests ----
###___________________________________________________________________________

testthat::test_that("seqic_indicator_14 returns expected structure", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  testthat::expect_type(
    out,
    "list"
  )

  testthat::expect_named(
    out,
    c(
      "seqic_14",
      "seqic_14_supplemental"
    )
  )

  testthat::expect_s3_class(
    out$seqic_14,
    "data.frame"
  )

  testthat::expect_s3_class(
    out$seqic_14_supplemental,
    "data.frame"
  )

  testthat::expect_named(
    out$seqic_14,
    c(
      "data",
      "numerator_14",
      "denominator_14",
      "seqic_14"
    )
  )
})


testthat::test_that("supplemental output contains expected measures", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  testthat::expect_named(
    out$seqic_14_supplemental,
    c(
      "data",
      "total_qualifying_injuries",
      "antibiotics_documented_all_records",
      "antibiotics_documented_qualifying",
      "pct_antibiotics_documented_qualifying",
      "antibiotics_not_documented_qualifying",
      "pct_antibiotics_not_documented_qualifying",
      "antibiotics_missing_qualifying",
      "pct_antibiotics_missing_qualifying",
      "abx_le_60_documented_qualifying",
      "pct_abx_le_60_among_documented_qualifying",
      "door_to_abx_missing_qualifying",
      "pct_door_to_abx_missing_qualifying",
      "door_to_abx_missing_documented_qualifying",
      "pct_door_to_abx_missing_among_documented_qualifying"
    )
  )
})


###___________________________________________________________________________
# ICD-10-CM case identification tests ----
###___________________________________________________________________________

testthat::test_that("qualifying open fracture is identified from first dx field", {
  testthat::expect_true(
    is_open_long_bone_fracture("S42301B")
  )
})


testthat::test_that("qualifying open fracture is identified from later dx field", {
  out <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    1
  )
})


testthat::test_that("closed fractures are excluded from denominator", {
  testthat::expect_false(
    is_open_long_bone_fracture("S82001A")
  )
})


testthat::test_that("nonqualifying fracture families are excluded", {
  testthat::expect_false(
    is_open_long_bone_fracture("S92501B")
  )
})


testthat::test_that("major traumatic amputation qualifies through ICD pathway", {
  amputation_data <- tibble::tibble(
    id = 1:2,
    level = c("I", "I"),
    dx1 = c("S48.011A", "S48.011D"),
    ais1 = c("000000.1", "000000.1"),
    abx = c("Yes", "Yes"),
    abx_time = c(30, 30)
  )

  out <- seqic_indicator_14(
    data = amputation_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    1
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    1
  )
})


###___________________________________________________________________________
# AIS case identification tests ----
###___________________________________________________________________________

testthat::test_that("qualifying AIS injuries are included in denominator", {
  out <- seqic_indicator_14(
    data = ais_test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    3
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    3
  )

  testthat::expect_equal(
    out$seqic_14$seqic_14,
    1
  )
})


testthat::test_that("qualifying AIS injury is identified from first AIS field", {
  out <- seqic_indicator_14(
    data = ais_test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    2
  )
})


testthat::test_that("qualifying AIS injury is identified from later AIS field", {
  out <- seqic_indicator_14(
    data = ais_test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    1
  )
})


testthat::test_that("multiple AIS columns identify additional qualifying records", {
  ais1_only <- seqic_indicator_14(
    data = ais_test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  ais1_ais2 <- seqic_indicator_14(
    data = ais_test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    ais1_only$seqic_14$denominator_14,
    2
  )

  testthat::expect_equal(
    ais1_ais2$seqic_14$denominator_14,
    3
  )

  testthat::expect_gt(
    ais1_ais2$seqic_14$denominator_14,
    ais1_only$seqic_14$denominator_14
  )
})


testthat::test_that("nonqualifying AIS codes are excluded from denominator", {
  nonqualifying_ais_data <- tibble::tibble(
    id = 1:4,
    level = rep("I", 4),
    dx1 = rep("S92501A", 4),

    ais1 = c(
      "713001.2",
      "713004.3",
      "813001.7",
      "000000.1"
    ),

    abx = rep("Yes", 4),
    abx_time = rep(30, 4)
  )

  out <- seqic_indicator_14(
    data = nonqualifying_ais_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    0
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    0
  )

  testthat::expect_true(
    is.na(out$seqic_14$seqic_14)
  )
})


###___________________________________________________________________________
# Combined injury pathway tests ----
###___________________________________________________________________________

testthat::test_that("either ICD or AIS injury pathway is sufficient", {
  pathway_data <- tibble::tibble(
    id = 1:4,
    level = rep("I", 4),

    dx1 = c(
      "S42301B",
      "S92501A",
      "S42301B",
      "S92501A"
    ),

    ais1 = c(
      "000000.1",
      "713001.3",
      "813001.4",
      "000000.1"
    ),

    abx = rep("Yes", 4),
    abx_time = rep(30, 4)
  )

  out <- seqic_indicator_14(
    data = pathway_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    3
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    3
  )
})


testthat::test_that("missing ICD data does not override a qualifying AIS injury", {
  missing_icd_data <- tibble::tibble(
    id = 1,
    level = "I",
    dx1 = NA_character_,
    ais1 = "713001.3",
    abx = "Yes",
    abx_time = 30
  )

  out <- seqic_indicator_14(
    data = missing_icd_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    1
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    1
  )
})


testthat::test_that("missing AIS data does not override a qualifying ICD injury", {
  missing_ais_data <- tibble::tibble(
    id = 1,
    level = "I",
    dx1 = "S42301B",
    ais1 = NA_character_,
    abx = "Yes",
    abx_time = 30
  )

  out <- seqic_indicator_14(
    data = missing_ais_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    1
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    1
  )
})


testthat::test_that("missing injury data are not added to denominator", {
  missing_injury_data <- tibble::tibble(
    id = 1,
    level = "I",
    dx1 = NA_character_,
    ais1 = NA_character_,
    abx = "Yes",
    abx_time = 30
  )

  out <- seqic_indicator_14(
    data = missing_injury_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    0
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    0
  )

  testthat::expect_true(
    is.na(out$seqic_14$seqic_14)
  )
})


###___________________________________________________________________________
# Time threshold tests ----
###___________________________________________________________________________

testthat::test_that("door to antibiotics threshold is inclusive at 60 minutes", {
  threshold_data <- tibble::tibble(
    id = 1:3,
    level = rep("I", 3),
    dx1 = rep("S42301B", 3),
    ais1 = rep("000000.1", 3),
    abx = rep("Yes", 3),
    abx_time = c(59, 60, 61)
  )

  out <- seqic_indicator_14(
    data = threshold_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    3
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    2
  )

  testthat::expect_equal(
    out$seqic_14$seqic_14,
    2 / 3
  )
})


testthat::test_that("missing door to antibiotics is excluded from numerator", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    5
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    3
  )

  testthat::expect_lt(
    out$seqic_14$numerator_14,
    out$seqic_14$denominator_14
  )
})


###___________________________________________________________________________
# Primary measure calculation tests ----
###___________________________________________________________________________

testthat::test_that("primary indicator metrics are correct", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    3
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    5
  )

  testthat::expect_equal(
    out$seqic_14$seqic_14,
    3 / 5
  )
})


###___________________________________________________________________________
# Supplemental measure tests ----
###___________________________________________________________________________

testthat::test_that("antibiotic documentation metrics are correct", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  supplemental <- out$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$total_qualifying_injuries,
    5
  )

  # Five records across the entire filtered analytic population have
  # documented antibiotics.
  testthat::expect_equal(
    supplemental$antibiotics_documented_all_records,
    5
  )

  # Four qualifying injuries have documented antibiotics.
  testthat::expect_equal(
    supplemental$antibiotics_documented_qualifying,
    4
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_documented_qualifying,
    4 / 5
  )

  # One qualifying injury has an explicit nonaffirmative response.
  testthat::expect_equal(
    supplemental$antibiotics_not_documented_qualifying,
    1
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_not_documented_qualifying,
    1 / 5
  )

  # No qualifying injuries have missing antibiotic documentation.
  testthat::expect_equal(
    supplemental$antibiotics_missing_qualifying,
    0
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_missing_qualifying,
    0
  )
})


testthat::test_that("antibiotic documentation categories partition qualifying injuries", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  supplemental <- out$seqic_14_supplemental

  classified_qualifying_injuries <-
    supplemental$antibiotics_documented_qualifying +
    supplemental$antibiotics_not_documented_qualifying +
    supplemental$antibiotics_missing_qualifying

  classified_probability <-
    supplemental$pct_antibiotics_documented_qualifying +
    supplemental$pct_antibiotics_not_documented_qualifying +
    supplemental$pct_antibiotics_missing_qualifying

  testthat::expect_equal(
    classified_qualifying_injuries,
    supplemental$total_qualifying_injuries
  )

  testthat::expect_equal(
    classified_probability,
    1
  )
})


testthat::test_that("documented antibiotic timeliness metrics are correct", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  supplemental <- out$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$abx_le_60_documented_qualifying,
    3
  )

  testthat::expect_equal(
    supplemental$pct_abx_le_60_among_documented_qualifying,
    3 / 4
  )
})


testthat::test_that("missing door-to-antibiotic metrics are correct", {
  out <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  supplemental <- out$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$door_to_abx_missing_qualifying,
    1
  )

  testthat::expect_equal(
    supplemental$pct_door_to_abx_missing_qualifying,
    1 / 5
  )

  testthat::expect_equal(
    supplemental$door_to_abx_missing_documented_qualifying,
    0
  )

  testthat::expect_equal(
    supplemental$pct_door_to_abx_missing_among_documented_qualifying,
    0
  )
})


testthat::test_that("missing antibiotic documentation remains a separate category", {
  missing_abx_data <- tibble::tibble(
    id = 1:3,
    level = rep("I", 3),
    dx1 = rep("S42301B", 3),
    ais1 = rep("000000.1", 3),

    abx = c(
      NA_character_,
      NA_character_,
      "Yes"
    ),

    abx_time = c(
      NA_real_,
      30,
      45
    )
  )

  out <- seqic_indicator_14(
    data = missing_abx_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  supplemental <- out$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$total_qualifying_injuries,
    3
  )

  # The two records with documented times establish antibiotic
  # administration.
  testthat::expect_equal(
    supplemental$antibiotics_documented_all_records,
    2
  )

  testthat::expect_equal(
    supplemental$antibiotics_documented_qualifying,
    2
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_documented_qualifying,
    2 / 3
  )

  # Missing documentation is not treated as an explicit negative.
  testthat::expect_equal(
    supplemental$antibiotics_not_documented_qualifying,
    0
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_not_documented_qualifying,
    0
  )

  # Only the record with both therapy and time missing remains missing.
  testthat::expect_equal(
    supplemental$antibiotics_missing_qualifying,
    1
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_missing_qualifying,
    1 / 3
  )

  testthat::expect_equal(
    supplemental$door_to_abx_missing_qualifying,
    1
  )

  testthat::expect_equal(
    supplemental$pct_door_to_abx_missing_qualifying,
    1 / 3
  )

  testthat::expect_equal(
    supplemental$door_to_abx_missing_documented_qualifying,
    0
  )

  testthat::expect_equal(
    supplemental$pct_door_to_abx_missing_among_documented_qualifying,
    0
  )

  classified_qualifying_injuries <-
    supplemental$antibiotics_documented_qualifying +
    supplemental$antibiotics_not_documented_qualifying +
    supplemental$antibiotics_missing_qualifying

  testthat::expect_equal(
    classified_qualifying_injuries,
    supplemental$total_qualifying_injuries
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    3
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    2
  )
})


testthat::test_that("all-record and qualifying antibiotic counts are distinct", {
  population_data <- tibble::tibble(
    id = 1:4,
    level = rep("I", 4),

    dx1 = c(
      "S42301B",
      "S42301B",
      "S92501A",
      "S92501A"
    ),

    ais1 = rep("000000.1", 4),

    abx = c(
      "Yes",
      "No",
      "Yes",
      "Yes"
    ),

    abx_time = c(
      30,
      NA_real_,
      20,
      25
    )
  )

  out <- seqic_indicator_14(
    data = population_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  supplemental <- out$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$total_qualifying_injuries,
    2
  )

  testthat::expect_equal(
    supplemental$antibiotics_documented_all_records,
    3
  )

  testthat::expect_equal(
    supplemental$antibiotics_documented_qualifying,
    1
  )

  testthat::expect_equal(
    supplemental$antibiotics_not_documented_qualifying,
    1
  )

  testthat::expect_equal(
    supplemental$antibiotics_missing_qualifying,
    0
  )
})


###___________________________________________________________________________
# Grouping tests ----
###___________________________________________________________________________

testthat::test_that("grouped output works", {
  grouped_data <- test_data |>
    dplyr::mutate(
      year = c(
        2024,
        2024,
        2024,
        2025,
        2025,
        2025,
        2025,
        2025
      )
    )

  out <- seqic_indicator_14(
    data = grouped_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time,
    groups = "year"
  )

  testthat::expect_equal(
    nrow(out$seqic_14),
    2
  )

  testthat::expect_equal(
    out$seqic_14$year,
    c(2024, 2025)
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    c(2, 3)
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    c(1, 2)
  )

  testthat::expect_equal(
    out$seqic_14_supplemental$total_qualifying_injuries,
    c(2, 3)
  )
})


###___________________________________________________________________________
# Confidence interval tests ----
###___________________________________________________________________________

testthat::test_that("Wilson confidence intervals are returned", {
  out <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time,
    calculate_ci = "wilson"
  )

  testthat::expect_true(
    all(
      c(
        "lower_ci_14",
        "upper_ci_14"
      ) %in%
        names(out$seqic_14)
    )
  )

  testthat::expect_false(
    is.na(out$seqic_14$lower_ci_14)
  )

  testthat::expect_false(
    is.na(out$seqic_14$upper_ci_14)
  )
})


###___________________________________________________________________________
# Deduplication tests ----
###___________________________________________________________________________

testthat::test_that("duplicate incident ids are deduplicated", {
  original_result <- test_data |>
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )

  duplicated_data <- dplyr::bind_rows(
    test_data,
    test_data[1, ]
  )

  duplicated_result <- seqic_indicator_14(
    data = duplicated_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    duplicated_result$seqic_14$denominator_14,
    original_result$seqic_14$denominator_14
  )

  testthat::expect_equal(
    duplicated_result$seqic_14$numerator_14,
    original_result$seqic_14$numerator_14
  )

  testthat::expect_equal(
    duplicated_result$seqic_14_supplemental$total_qualifying_injuries,
    original_result$seqic_14_supplemental$total_qualifying_injuries
  )
})


###___________________________________________________________________________
# Filtering tests ----
###___________________________________________________________________________

testthat::test_that("included_levels filters correctly", {
  out <- seqic_indicator_14(
    data = test_data,
    level = level,
    included_levels = c("I"),
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    2
  )

  testthat::expect_equal(
    out$seqic_14$numerator_14,
    1
  )

  testthat::expect_equal(
    out$seqic_14_supplemental$total_qualifying_injuries,
    2
  )
})


testthat::test_that("level V records are excluded by default", {
  default_levels <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  all_levels <- seqic_indicator_14(
    data = test_data,
    level = level,
    included_levels = c("I", "II", "III", "IV", "V"),
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    default_levels$seqic_14$denominator_14,
    5
  )

  testthat::expect_equal(
    all_levels$seqic_14$denominator_14,
    6
  )
})


###___________________________________________________________________________
# Multiple diagnosis field tests ----
###___________________________________________________________________________

testthat::test_that("multiple diagnosis columns identify additional records", {
  dx1_only <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  dx1_dx2 <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    ais_code_cols = c(ais1, ais2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    dx1_only$seqic_14$denominator_14,
    4
  )

  testthat::expect_equal(
    dx1_dx2$seqic_14$denominator_14,
    5
  )

  testthat::expect_gt(
    dx1_dx2$seqic_14$denominator_14,
    dx1_only$seqic_14$denominator_14
  )
})


###___________________________________________________________________________
# Validation tests ----
###___________________________________________________________________________

testthat::test_that("fails when icd10_dx_cols is missing", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    ),
    regexp = "`icd10_dx_cols` was missing and must be supplied.",
    fixed = TRUE
  )
})


testthat::test_that("fails when icd10_dx_cols is NULL", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = NULL,
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    ),
    regexp = "`icd10_dx_cols` was `NULL` and must be supplied.",
    fixed = TRUE
  )
})


testthat::test_that("fails when ais_code_cols is missing", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    ),
    regexp = "`ais_code_cols` was missing and must be supplied.",
    fixed = TRUE
  )
})


testthat::test_that("fails when ais_code_cols is NULL", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = NULL,
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    ),
    regexp = "`ais_code_cols` was `NULL` and must be supplied.",
    fixed = TRUE
  )
})


testthat::test_that("fails when diagnosis column does not exist", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(fake_dx),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})


testthat::test_that("fails when AIS column does not exist", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(fake_ais),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})


testthat::test_that("fails when diagnosis column is numeric", {
  bad_data <- test_data |>
    dplyr::mutate(
      dx1 = dplyr::row_number()
    )

  testthat::expect_error(
    seqic_indicator_14(
      data = bad_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})


testthat::test_that("fails when AIS column is numeric", {
  bad_data <- test_data |>
    dplyr::mutate(
      ais1 = dplyr::row_number()
    )

  testthat::expect_error(
    seqic_indicator_14(
      data = bad_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})


testthat::test_that("fails when antibiotic variable is numeric", {
  bad_data <- test_data |>
    dplyr::mutate(
      abx = 1:8
    )

  testthat::expect_error(
    seqic_indicator_14(
      data = bad_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})


testthat::test_that("fails when door to antibiotics is character", {
  bad_data <- test_data |>
    dplyr::mutate(
      abx_time = as.character(abx_time)
    )

  testthat::expect_error(
    seqic_indicator_14(
      data = bad_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})


testthat::test_that("fails when grouping column does not exist", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time,
      groups = "fake_group"
    )
  )
})


testthat::test_that("fails for unsupported confidence interval method", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      ais_code_cols = c(ais1, ais2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time,
      calculate_ci = "unsupported"
    )
  )
})
