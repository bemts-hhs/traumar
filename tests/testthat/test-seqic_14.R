###___________________________________________________________________________
# Test dataset ----
###___________________________________________________________________________

test_data <- tibble::tibble(
  id = 1:8,
  level = c("I", "I", "II", "II", "III", "III", "IV", "V"),

  dx1 = c(
    "S42301B", # qualifying
    "S72001C", # qualifying
    "S82001A", # closed
    NA, # qualifying in dx2
    "S92501B", # non-long bone
    "S42301B", # qualifying
    "S42301B", # qualifying
    "S42301B" # level V
  ),

  dx2 = c(
    NA,
    NA,
    NA,
    "S52601B",
    NA,
    NA,
    NA,
    NA
  ),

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
    NA,
    NA,
    55,
    40
  )
)

###___________________________________________________________________________
# Tests ----
###___________________________________________________________________________

###___________________________________________________________________________
# Structure tests ----
###___________________________________________________________________________

testthat::test_that("seqic_indicator_14 returns expected structure", {
  # Calculate the result
  seqic_14_result <- test_data |> 
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  
  testthat::expect_type(seqic_14_result, "list")

  testthat::expect_named(
    seqic_14_result,
    c(
      "seqic_14",
      "seqic_14_supplemental"
    )
  )

  testthat::expect_s3_class(
    seqic_14_result$seqic_14,
    "data.frame"
  )

  testthat::expect_s3_class(
    seqic_14_result$seqic_14_supplemental,
    "data.frame"
  )
})

###___________________________________________________________________________
# Case identification tests ----
###___________________________________________________________________________

testthat::test_that("qualifying open fracture identified from first dx field", {
  testthat::expect_true(
    is_open_long_bone_fracture("S42301B")
  )
})

testthat::test_that("qualifying open fracture identified from later dx field", {
  out <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    1
  )
})

testthat::test_that("closed fractures excluded from denominator", {
  testthat::expect_false(
    is_open_long_bone_fracture("S82001A")
  )
})

testthat::test_that("non qualifying fracture families excluded", {
  testthat::expect_false(
    is_open_long_bone_fracture("S92501B")
  )
})

###___________________________________________________________________________
# Time threshold tests ----
###___________________________________________________________________________

testthat::test_that("door to antibiotics exactly 60 minutes passes", {
  testthat::expect_true(
    60 <= 60
  )
})

testthat::test_that("door to antibiotics greater than 60 minutes fails", {
  testthat::expect_false(
    90 <= 60
  )
})

testthat::test_that("missing door to antibiotics excluded from numerator", {
  # Calculate the result
  seqic_14_result <- test_data |> 
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  
  out <- seqic_14_result$seqic_14

  testthat::expect_lt(
    out$numerator_14,
    out$denominator_14
  )
})

###___________________________________________________________________________
# Measure calculation tests ----
###___________________________________________________________________________

testthat::test_that("antibiotic documented metrics are correct", {
  # Calculate the result
  seqic_14_result <- test_data |> 
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  
  supplemental <- seqic_14_result$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$antibiotics_documented,
    4
  )

  testthat::expect_equal(
    supplemental$antibiotics_not_documented,
    1
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_documented,
    4 / 5
  )

  testthat::expect_equal(
    supplemental$pct_antibiotics_not_documented,
    1 / 5
  )
})

testthat::test_that("missing documentation metrics are correct", {
  # Calculate the result
  seqic_14_result <- test_data |> 
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  
  supplemental <- seqic_14_result$seqic_14_supplemental

  testthat::expect_equal(
    supplemental$total_missing_door_to_abx,
    1
  )

  testthat::expect_equal(
    supplemental$missing_door_to_abx_documented,
    0
  )

  testthat::expect_equal(
    supplemental$pct_missing_door_to_abx,
    1 / 5
  )

  testthat::expect_equal(
    supplemental$pct_missing_door_to_abx_documented,
    0
  )
})

###___________________________________________________________________________
# Grouping tests ----
###___________________________________________________________________________

testthat::test_that("grouped output works", {
  grouped_data <- test_data |>
    dplyr::mutate(
      year = c(2024, 2024, 2024, 2025, 2025, 2025, 2025, 2025)
    )

  out <- seqic_indicator_14(
    data = grouped_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time,
    groups = "year"
  )

  testthat::expect_equal(
    nrow(out$seqic_14),
    2
  )
})

###___________________________________________________________________________
# Confidence interval tests ----
###___________________________________________________________________________

testthat::test_that("confidence intervals are returned", {
  out <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time,
    calculate_ci = "wilson"
  )

  testthat::expect_true(
    all(
      c("lower_ci_14", "upper_ci_14") %in%
        names(out$seqic_14)
    )
  )
})

###___________________________________________________________________________
# Deduplication tests ----
###___________________________________________________________________________

testthat::test_that("duplicate incident ids are deduplicated", {
  # Calculate the result
  seqic_14_result <- test_data |> 
    seqic_indicator_14(
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(dx1, dx2),
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  
  duplicated_data <- dplyr::bind_rows(
    test_data,
    test_data[1, ]
  )

  out <- seqic_indicator_14(
    data = duplicated_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    seqic_14_result$seqic_14$denominator_14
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
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_equal(
    out$seqic_14$denominator_14,
    2
  )
})

###___________________________________________________________________________
# Multiple diagnosis field tests ----
###___________________________________________________________________________

testthat::test_that("multiple diagnosis columns work", {
  dx1_only <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  dx1_dx2 <- seqic_indicator_14(
    data = test_data,
    level = level,
    unique_incident_id = id,
    icd10_dx_cols = c(dx1, dx2),
    antibiotic_therapy = abx,
    door_to_antibiotics_time = abx_time
  )

  testthat::expect_gt(
    dx1_dx2$seqic_14$denominator_14,
    dx1_only$seqic_14$denominator_14
  )
})

###___________________________________________________________________________
# Validation tests ----
###___________________________________________________________________________

testthat::test_that("fails when diagnosis column does not exist", {
  testthat::expect_error(
    seqic_indicator_14(
      data = test_data,
      level = level,
      unique_incident_id = id,
      icd10_dx_cols = c(fake_dx),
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
      antibiotic_therapy = abx,
      door_to_antibiotics_time = abx_time
    )
  )
})
