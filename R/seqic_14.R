#' @title SEQIC Indicator 14 - Antibiotic Administration for Qualifying Injuries
#'
#' @description
#'
#' `r lifecycle::badge("experimental")`
#'
#' Computes SEQIC Indicator 14, which evaluates antibiotic administration and
#' timeliness of antibiotic delivery among trauma patients with qualifying open
#' long bone fractures, traumatic amputations proximal to the wrist or ankle, or
#' lower/upper extremity injuries proximal to the wrist or ankle.
#'
#' Open long bone fractures and traumatic amputations proximal to the wrist or
#' ankle are identified using one or more ICD-10-CM diagnosis fields and the
#' internal helper function `is_seqic_14_qualifying_injury_icd()`. Lower/upper
#' extremity crush injuries proximal to the wrist or ankle are identified using
#' one or more AIS15 code columns and the internal helper function
#' `is_seqic_14_qualifying_injury_ais()`.
#'
#' In addition to the primary SEQIC Indicator 14 performance measure, this
#' function also returns supporting process and data quality measures related
#' to antibiotic administration and door-to-antibiotic documentation.
#'
#' @inheritParams seqic_indicator_1
#' @inheritDotParams nemsqar::nemsqa_binomial_confint conf.level correct
#'
#' @param icd10_dx_cols One or more ICD-10-CM diagnosis columns supplied as
#'   bare column names using `c()`. Each supplied column should contain all
#'   diagnosis codes associated with a record for that field. Diagnosis fields
#'   are evaluated using `is_seqic_14_qualifying_injury_icd()`. A record is
#'   included in the denominator when at least one supplied diagnosis field
#'   contains a qualifying ICD-10-CM code for a given injury. For best results,
#'   datasets should follow a one-row-per-record structure, with diagnosis
#'   information stored in one or more diagnosis columns rather than spread
#'   across multiple rows. See Details.
#' @param ais_code_cols One or more AIS15 code columns. Each supplied column
#'   should contain all AIS15 codes associated with a record for that field.
#'   AIS15 fields are evaluated using `is_seqic_14_qualifying_injury_ais()`. A
#'   record is included in the denominator when at least one supplied AIS15
#'   field contains a qualifying AIS15 code of the lower or upper extremities
#'   that are proximal to the wrist and ankle. For best results, datasets should
#'   follow a one-row-per-record structure, with diagnosis information stored in
#'   one or more diagnosis columns rather than spread across multiple rows. See
#'   Details.
#' @param antibiotic_therapy Character, factor, or logical variable indicating
#'   whether antibiotic therapy was administered. Logical `TRUE` values and
#'   affirmative text responses recognized by `respond_yes_regex` (e.g.,
#'   `"Yes"`) are treated as documented antibiotic administration. All other
#'   values are treated as not documented for analytic purposes. Missing values
#'   do not contribute to documented antibiotic counts.
#' @param door_to_antibiotics_time Numeric variable representing the time in
#'   minutes from patient arrival (door time) to first antibiotic
#'   administration. In `seqic_indicator_14`, a documented door-to-antibiotic
#'   time is treated as evidence that antibiotic administration occurred.
#'
#' @details
#'
#' Records are deduplicated using `unique_incident_id`; however, users should
#' ensure their input dataset is structured with one row per patient encounter
#' whenever possible. Datasets containing multiple rows per incident due to
#' joins, expanded diagnosis/AIS15 tables, or Cartesian product may yield
#' unexpected results despite internal deduplication. Best results are obtained
#' when each incident appears only once and all available diagnosis codes are
#' stored within diagnosis fields on the same record (e.g. comma separated).
#'
#' This function:
#' \itemize{
#'   \item Filters records to the specified trauma center levels.
#'   \item Deduplicates records using `unique_incident_id`.
#'   \item Searches one or more ICD-10-CM diagnosis fields for qualifying open
#'   long bone fractures or traumatic amputations using
#'   `is_seqic_14_qualifying_injury_icd()`.
#'   \item Searches one or more AIS15 code fields for qualifying crush injuries
#'   using `is_seqic_14_qualifying_injury_ais()`.
#'   \item Identifies patient records with documented antibiotic administration.
#'   \item Identifies patient records receiving antibiotics within 60 minutes of
#'   arrival.
#'   \item Calculates the primary SEQIC Indicator 14 performance measure:
#'   percent of qualifying patient records receiving antibiotics within 60
#'   minutes of arrival.
#'   \item Calculates additional supporting measures describing antibiotic
#'   administration rates, timeliness among patient records receiving
#'   antibiotics, and missing door-to-antibiotic documentation.
#'   \item Optionally calculates 95\% confidence intervals for the primary
#'   SEQIC Indicator 14 measure using Wilson or Clopper-Pearson methods.
#' }
#'
#' @note
#'
#' Qualifying open long bone fractures include specified fractures of the
#' humerus, radius/ulna, femur, tibia, and fibula identified by ICD-10-CM
#' diagnosis codes and open-fracture seventh-character extensions `B` or `C`.
#'
#' Qualifying traumatic amputations include major traumatic amputations
#' involving the shoulder and upper arm, forearm, hip and thigh, or lower
#' leg during an initial encounter.
#'
#' Qualifying crush injuries include lower- and upper-extremity crush
#' injuries proximal to the wrist or ankle identified using AIS15 codes
#' `713001` through `713003` and `813001` through `813003`. Qualifying
#' injuries must have an AIS severity score of 3, 4, 5, or 6.
#'
#' Missing door-to-antibiotic times remain eligible for inclusion in the
#' denominator but cannot contribute to the numerator.
#'
#' Users must ensure diagnosis fields contain valid ICD-10-CM diagnosis codes
#' and that `door_to_antibiotics_time` is expressed in minutes.
#'
#' @return
#' A list `seqic_14` containing:
#' \itemize{
#'   \item `numerator_14` - Number of qualifying injury patient records
#'   receiving antibiotics within 60 minutes.
#'   \item `denominator_14` - Total number of qualifying injury patient records.
#'   \item `seqic_14` - Primary SEQIC Indicator 14 performance estimate.
#' }
#'
#' A second list `seqic_14_supplemental` containing:
#' \itemize{
#'   \item `total_included_injuries` - Number of qualifying injury patient
#'   records. Identical to denominator_14 and included for reference within the
#'   `seqic_14_supplemental` object.
#'   \item `total_antibiotics` - Number of patient records with documented
#'   antibiotic administration regardless of diagnosis.
#'   \item `antibiotics_documented` - Number of qualifying patient records with
#'   documented antibiotic administration.
#'   \item `pct_antibiotics_documented` - Percent of qualifying patient records
#'   with documented antibiotic administration.
#'   \item `antibiotics_not_documented` - Number of qualifying patient records
#'   without documented antibiotic administration.
#'   \item `pct_antibiotics_not_documented` - Percent of qualifying patient
#'   records without documented antibiotic administration.
#'   \item `abx_le_60_documented` - Number of patient records receiving
#'   antibiotics within 60 minutes among those with documented antibiotic
#'   administration.
#'   \item `pct_abx_le_60_documented` - Percent receiving antibiotics within
#'   60 minutes among those with documented antibiotic administration.
#'   \item `total_missing_antibiotics_documentation` - Number of qualifying
#'   patient records with missing antibiotic therapy documentation.
#'   \item `pct_missing_antibiotics_documentation` - Percent of qualifying
#'   patient records with missing antibiotic therapy documentation.
#'   \item `missing_antibiotics_and_door_to_abx` - Number of qualifying
#'   patient records with both missing antibiotic therapy documentation and
#'   missing door-to-antibiotic times.
#'   \item `pct_missing_antibiotics_and_door_to_abx` - Percent of patient
#'   records with missing antibiotic therapy documentation that also have
#'   missing door-to-antibiotic times.
#'   \item `missing_door_to_abx` - Number of qualifying patient records with
#'   missing door-to-antibiotic times.
#'   \item `pct_missing_door_to_abx` - Percent of qualifying patient records
#'   with missing door-to-antibiotic times.
#'   \item `missing_door_to_abx_documented` - Number of patient records with
#'   documented antibiotic administration but missing door-to-antibiotic
#'   times.
#'   \item `pct_missing_door_to_abx_documented` - Percent of documented
#'   antibiotic administrations missing door-to-antibiotic times.
#' }
#'
#' Optional confidence interval columns are included when
#' `calculate_ci` is specified.
#'
#' @examples
#' # Example data
#' test_data <- tibble::tibble(
#'   incident_id = 1:5,
#'   trauma_level = c("I", "II", "III", "I", "IV"),
#'   dx1 = c("S42301B", "S72001C", "S82001A", "S52601B", "S42301C"),
#'   dx2 = c(NA, NA, NA, NA, NA)
#'   ais1 = c("713001.3", NA, NA, "813002.4", NA),
#'   antibiotic_given = c("Yes", "Yes", "No", "Yes", "No"),
#'   antibiotics_minutes = c(45, 72, NA, 58, NA)
#' )
#'
#' seqic_indicator_14(
#'   data = test_data,
#'   level = trauma_level,
#'   unique_incident_id = incident_id,
#'   icd10_dx_cols = c(dx1, dx2),
#'   ais_code_cols = ais1,
#'   antibiotic_therapy = antibiotic_given,
#'   door_to_antibiotics_time = antibiotics_minutes
#' )
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @export
seqic_indicator_14 <- function(
  data,
  level,
  included_levels = c("I", "II", "III", "IV"),
  unique_incident_id,
  icd10_dx_cols,
  ais_code_cols,
  antibiotic_therapy,
  door_to_antibiotics_time,
  groups = NULL,
  calculate_ci = NULL,
  ...
) {
  ###___________________________________________________________________________
  ### Data validation ----
  ###___________________________________________________________________________

  # Validate if `data` is a data frame or tibble. ----
  validate_data_structure(
    input = data,
    structure_type = c("data.frame", "tbl", "tbl_df"),
    type = "error"
  )

  # make the `level` column accessible for validation ----
  level_check <- validate_data_pull(
    input = data,
    col = {{ level }},
    type = "error",
    var_name = "level"
  )

  # validate `level` ----
  validate_character_factor(
    input = level_check,
    type = "error",
    var_name = "level"
  )

  # make the `unique_incident_id` column accessible for validation ----
  unique_incident_id_check <- validate_data_pull(
    input = data,
    col = {{ unique_incident_id }},
    type = "error",
    var_name = "unique_incident_id"
  )

  # validate `unique_incident_id` ----
  validate_class(
    input = unique_incident_id_check,
    class_type = c("numeric", "integer", "character", "factor"),
    logic = "or",
    type = "error",
    var_name = "unique_incident_id"
  )

  # make the `antibiotic_therapy` column accessible for validation ----
  antibiotic_therapy_check <- validate_data_pull(
    input = data,
    col = {{ antibiotic_therapy }},
    type = "error",
    var_name = "antibiotic_therapy"
  )

  # validate `antibiotic_therapy` ----
  validate_character_factor(
    input = antibiotic_therapy_check,
    type = "error",
    var_name = "antibiotic_therapy"
  )

  # make the `door_to_antibiotics_time` column accessible for validation ----
  door_to_antibiotics_time_check <- validate_data_pull(
    input = data,
    col = {{ door_to_antibiotics_time }},
    type = "error",
    var_name = "door_to_antibiotics_time"
  )

  # validate `door_to_antibiotics_time` ----
  validate_numeric(
    input = door_to_antibiotics_time_check,
    type = "error",
    var_name = "door_to_antibiotics_time"
  )

  # Ensure icd10_dx_cols is not missing ----
  if (missing(icd10_dx_cols)) {
    cli::cli_abort(
      "{.var icd10_dx_cols} was missing and must be supplied."
    )
  }

  # Ensure icd10_dx_cols is not null ----
  if (
    rlang::quo_is_null(
      rlang::enquo(icd10_dx_cols)
    )
  ) {
    cli::cli_abort(
      "{.var icd10_dx_cols} was `NULL` and must be supplied."
    )
  }

  # Capture the user-supplied expression icd ----
  icd10_dx_cols_expr <- rlang::enexpr(icd10_dx_cols)

  # Convert diagnosis fields to character vector ----
  icd10_dx_cols_str <- all.vars(icd10_dx_cols_expr)

  # Ensure at least one diagnosis field was supplied ----
  validate_length(
    input = icd10_dx_cols_str,
    min_length = 1,
    type = "error",
    var_name = "icd10_dx_cols"
  )

  # Ensure diagnosis fields exist in data ----
  validate_names(
    input = data,
    check_names = icd10_dx_cols_str,
    type = "error",
    var_name = "icd10_dx_cols"
  )

  # Ensure that each of `icd10_dx_cols` is of type character ----
  for (i in seq_along(icd10_dx_cols_str)) {
    # Validate data in column i of data[[icd10_dx_cols_str]]
    validate_character_factor(
      input = data[[icd10_dx_cols_str[[i]]]],
      type = "error",
      var_name = icd10_dx_cols_str[i]
    )
  }

  # Ensure ais_code_cols is not missing ----
  if (missing(ais_code_cols)) {
    cli::cli_abort(
      "{.var ais_code_cols} was missing and must be supplied."
    )
  }

  # Ensure ais_code_cols is not null ----
  if (
    rlang::quo_is_null(
      rlang::enquo(ais_code_cols)
    )
  ) {
    cli::cli_abort(
      "{.var ais_code_cols} was `NULL` and must be supplied."
    )
  }

  # Capture the user-supplied expression ais ----
  ais_cols_expr <- rlang::enexpr(ais_code_cols)

  # Convert ais fields to character vector ----
  ais_cols_str <- all.vars(ais_cols_expr)

  # Ensure at least one ais field was supplied ----
  validate_length(
    input = ais_cols_str,
    min_length = 1,
    type = "error",
    var_name = "ais_code_cols"
  )

  # Ensure ais fields exist in data ----
  validate_names(
    input = data,
    check_names = ais_cols_str,
    type = "error",
    var_name = "ais_code_cols"
  )

  # Ensure that each of `ais_code_cols` is of type character ----
  for (i in seq_along(ais_cols_str)) {
    # Validate data in column i of data[[ais_cols_str]]
    validate_character_factor(
      input = data[[ais_cols_str[[i]]]],
      type = "error",
      var_name = ais_cols_str[i]
    )
  }

  # Check if all elements in groups are strings ----
  validate_character_factor(
    input = groups,
    type = "error",
    var_name = "groups",
    null_ok = TRUE
  )

  # Check if all groups exist in the data ----
  validate_names(
    input = data,
    check_names = groups,
    type = "error",
    var_name = "groups",
    null_ok = TRUE
  )

  # Validate the `calculate_ci` argument ----
  calculate_ci <- validate_choice(
    input = calculate_ci,
    choices = c("wilson", "clopper-pearson"),
    several.ok = FALSE,
    type = "error",
    null_ok = TRUE,
    var_name = "calculate_ci"
  )

  # Validate the `included_levels` argument ----
  validate_class(
    input = included_levels,
    class_type = c("numeric", "character", "factor", "integer"),
    logic = "or",
    type = "error",
    var_name = "included_levels"
  )

  # Initialize the ouptut list ----
  out <- list()

  ###___________________________________________________________________________
  # Calculations ----
  ###___________________________________________________________________________

  # Dataset for analytics ----
  data_prep <- data |>

    # Restrict to requested trauma center levels ----
    dplyr::filter({{ level }} %in% included_levels) |>

    # Deduplicate incident records ----
    dplyr::distinct(
      {{ unique_incident_id }},
      .keep_all = TRUE
    ) |>

    # Create Indicator 14 analytic variables ----
    dplyr::mutate(
      # Identify qualifying injuries using ICD-10-CM diagnosis fields ----

      # Qualifying ICD-10-CM injuries include:
      #   - applicable open long bone fractures
      #   - major traumatic amputations
      # A record is included in the denominator when ANY supplied diagnosis
      # field contains an ICD-10-CM code corresponding to a qualifying injury as
      # above.
      qualifying_icd_injury = dplyr::if_any(
        {{ icd10_dx_cols }},
        ~ is_seqic_14_qualifying_injury_icd(x = .)
      ),

      # Identify qualifying lower/upper extremity crush injuries ----
      # A record is included in the denominator when ANY supplied AIS15
      # field contains a code corresponding to lower/upper extremity crush
      # injuries proximal to the wrist or ankle as defined by the SEQIC
      # specification.
      qualifying_ais_injury = dplyr::if_any(
        {{ ais_code_cols }},
        ~ is_seqic_14_qualifying_injury_ais(x = .)
      ),

      # Identify qualifying injuries from the two helper functions ----
      qualifying_injury = qualifying_icd_injury | qualifying_ais_injury,

      # Identify records where antibiotic therapy was documented ----
      # A value of `"Yes"` or `TRUE` indicates documented antibiotic
      # administration.
      # All other values, including missing values, are treated as not having
      # documented antibiotic administration.
      antibiotic_documented = ({{ antibiotic_therapy }} == TRUE |
        grepl(
          pattern = respond_yes_regex,
          x = {{ antibiotic_therapy }},
          ignore.case = TRUE
        )),

      # Identify records with door-to-antibiotic time <= 60 minutes ----
      abx_within_60 = {{ door_to_antibiotics_time }} <= 60,

      # Identify records with missing antibiotic therapy documentation ----
      missing_antibiotics_documentation = is.na({{ antibiotic_therapy }}),

      # Identify records with missing door-to-antibiotic times ----
      missing_door_to_abx = is.na({{ door_to_antibiotics_time }})
    )

  # Generate Indicator 14 performance measures ----
  seqic_14_prep <- data_prep |>

    dplyr::summarize(
      ###_______________________________________________________________________
      # Primary SEQIC Indicator 14 measure
      ###_______________________________________________________________________
      # Numerator:
      # Qualifying injuries receiving antibiotics within 60 minutes.
      numerator_14 = sum(
        qualifying_injury &
          abx_within_60,
        na.rm = TRUE
      ),

      # Denominator:
      # All qualifying injuries.
      denominator_14 = sum(
        qualifying_injury,
        na.rm = TRUE
      ),

      # Performance:
      # Percent of all qualifying injuries receiving antibiotics within 60
      # minutes.
      seqic_14 = dplyr::if_else(
        denominator_14 > 0,
        numerator_14 / denominator_14,
        NA_real_
      ),

      ###_______________________________________________________________________
      # Antibiotic administration/documentation metrics ----
      ###_______________________________________________________________________

      # Total included injuries ----
      total_included_injuries = denominator_14,

      # Total antibiotics documented ----
      total_antibiotics = sum(antibiotic_documented, na.rm = TRUE),

      # Number of qualifying injuries with antibiotics ----
      # documented/administered.
      antibiotics_documented = sum(
        qualifying_injury &
          antibiotic_documented,
        na.rm = TRUE
      ),

      # Percent of qualifying injuries with antibiotics ----
      # documented/administered.
      pct_antibiotics_documented = dplyr::if_else(
        denominator_14 > 0,
        antibiotics_documented / denominator_14,
        NA_real_
      ),

      # Number of qualifying injuries without documented ----
      # antibiotic administration.
      antibiotics_not_documented = sum(
        qualifying_injury &
          !antibiotic_documented,
        na.rm = TRUE
      ),

      # Percent of qualifying injuries without documented ----
      # antibiotic administration.
      pct_antibiotics_not_documented = dplyr::if_else(
        denominator_14 > 0,
        antibiotics_not_documented / denominator_14,
        NA_real_
      ),

      ###_______________________________________________________________________
      # Timeliness among patients with antibiotics documented ----
      ###_______________________________________________________________________

      # Numerator:
      # Qualifying injuries with documented antibiotics given <= 60 min ----
      abx_le_60_documented = sum(
        qualifying_injury &
          antibiotic_documented &
          abx_within_60,
        na.rm = TRUE
      ),

      # Percent receiving antibiotics <= 60 min among those with antibiotics ----
      # documented.
      pct_abx_le_60_documented = dplyr::if_else(
        antibiotics_documented > 0,
        abx_le_60_documented /
          antibiotics_documented,
        NA_real_
      ),

      ###_______________________________________________________________________
      # Missing antibiotic therapy and door-to-antibiotic time metrics ----
      ###_______________________________________________________________________

      # Number of qualifying injuries with missing antibiotic therapy ----
      # documentation.
      total_missing_antibiotics_documentation = sum(
        qualifying_injury &
          missing_antibiotics_documentation,
        na.rm = TRUE
      ),

      # Percent of qualifying injuries with missing antibiotic therapy ----
      # documentation.
      pct_missing_antibiotics_documentation = dplyr::if_else(
        denominator_14 > 0,
        total_missing_antibiotics_documentation /
          denominator_14,
        NA_real_
      ),

      # Number of qualifying injuries with missing ----
      # door-to-antibiotic time.
      total_missing_door_to_abx = sum(
        qualifying_injury &
          missing_door_to_abx,
        na.rm = TRUE
      ),

      # Percent of qualifying injuries with missing ----
      # door-to-antibiotic time.
      pct_missing_door_to_abx = dplyr::if_else(
        denominator_14 > 0,
        total_missing_door_to_abx / denominator_14,
        NA_real_
      ),

      # Number of qualifying injuries with documented ----
      # antibiotics but missing door-to-antibiotic time.
      missing_door_to_abx_documented = sum(
        qualifying_injury &
          antibiotic_documented &
          missing_door_to_abx,
        na.rm = TRUE
      ),

      # Percent of documented antibiotic administrations with missing ----
      # door-to-antibiotic time.
      pct_missing_door_to_abx_documented = dplyr::if_else(
        antibiotics_documented > 0,
        missing_door_to_abx_documented /
          antibiotics_documented,
        NA_real_
      ),

      # Number of qualifying injuries with both missing antibiotic ----
      # documentation and missing door-to-antibiotic time.
      missing_antibiotics_and_door_to_abx = sum(
        qualifying_injury &
          missing_antibiotics_documentation &
          missing_door_to_abx,
        na.rm = TRUE
      ),

      # Percent of qualifying injuries with missing antibiotic ----
      # documentation that also have missing door-to-antibiotic times.
      pct_missing_antibiotics_and_door_to_abx = dplyr::if_else(
        total_missing_antibiotics_documentation > 0,
        missing_antibiotics_and_door_to_abx /
          total_missing_antibiotics_documentation,
        NA_real_
      ),

      .by = {{ groups }}
    )

  # Separate the seqic objects for cleaner output ----
  ## main analysis ----
  seqic_14 <- seqic_14_prep |>
    dplyr::select({{ groups }}, numerator_14, denominator_14, seqic_14)

  ## supplemental data ----
  seqic_14_supplemental <- seqic_14_prep |>
    dplyr::select(
      {{ groups }},
      total_included_injuries,
      total_antibiotics,
      antibiotics_documented,
      pct_antibiotics_documented,
      antibiotics_not_documented,
      pct_antibiotics_not_documented,
      abx_le_60_documented,
      pct_abx_le_60_documented,
      total_missing_antibiotics_documentation,
      pct_missing_antibiotics_documentation,
      missing_antibiotics_and_door_to_abx,
      pct_missing_antibiotics_and_door_to_abx,
      total_missing_door_to_abx,
      pct_missing_door_to_abx,
      missing_door_to_abx_documented,
      pct_missing_door_to_abx_documented
    )

  # Optionally compute confidence intervals ----
  if (!is.null(calculate_ci)) {
    # Apply binomial confidence interval function
    seqic_14 <- seqic_14 |>
      dplyr::bind_cols(
        nemsqar::nemsqa_binomial_confint(
          data = seqic_14,
          x = numerator_14,
          n = denominator_14,
          method = calculate_ci,
          ...
        ) |>
          dplyr::select(
            lower_ci,
            upper_ci
          ) |>
          dplyr::rename(
            lower_ci_14 = lower_ci,
            upper_ci_14 = upper_ci
          )
      )
  }

  # Add label if ungrouped ----
  if (is.null(groups)) {
    seqic_14 <- seqic_14 |>
      tibble::add_column(
        data = "population/sample",
        .before = 1
      )

    seqic_14_supplemental <- seqic_14_supplemental |>
      tibble::add_column(
        data = "population/sample",
        .before = 1
      )
  } else {
    seqic_14 <- seqic_14 |>
      dplyr::arrange(
        !!!rlang::syms(groups)
      )

    seqic_14_supplemental <- seqic_14_supplemental |>
      dplyr::arrange(
        !!!rlang::syms(groups)
      )
  }

  ## Populate the list ----
  out[["seqic_14"]] <- seqic_14
  out[["seqic_14_supplemental"]] <- seqic_14_supplemental

  # Return the list ----
  return(out)
}
