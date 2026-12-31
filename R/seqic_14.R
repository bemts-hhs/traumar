#' @title SEQIC Indicator 14 - Antibiotic Administration for Qualifying Injuries
#'
#' @description
#'
#' `r lifecycle::badge("experimental")`
#'
#' Computes SEQIC Indicator 14, which evaluates antibiotic administration and
#' timeliness of antibiotic delivery among trauma patients with qualifying open
#' long bone fractures, traumatic amputations proximal to the wrist or ankle, or
#' upper- or lower-extremity crush injuries proximal to the wrist or ankle.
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
#'   bare column names using `c()`. Each column may contain one diagnosis code
#'   or multiple diagnosis codes separated by non-alphanumeric delimiters, such
#'   as commas, semicolons, pipes, or spaces. Diagnosis fields are evaluated
#'   using `is_seqic_14_qualifying_injury_icd()`. A record has a qualifying
#'   ICD-10-CM injury when at least one supplied field contains a qualifying
#'   open long bone fracture or major traumatic amputation. If no field
#'   qualifies, the ICD-10-CM pathway returns `FALSE` when at least one field
#'   is non-missing and `NA` when all supplied fields are missing. For best
#'   results, datasets should contain one row per patient encounter. See
#'   Details.
#' @param ais_code_cols One or more AIS15 code columns supplied as bare column
#'   names using `c()`. Each column may contain one AIS15 code or multiple
#'   AIS15 codes separated by non-numeric delimiters, such as commas,
#'   semicolons, pipes, or spaces. AIS15 fields are evaluated using
#'   `is_seqic_14_qualifying_injury_ais()`. A record has a qualifying AIS15
#'   injury when at least one supplied field contains a qualifying upper- or
#'   lower-extremity crush injury proximal to the wrist or ankle. If no field
#'   qualifies, the AIS15 pathway returns `FALSE` when at least one field is
#'   non-missing and `NA` when all supplied fields are missing. For best results,
#'   datasets should contain one row per patient encounter. See Details.
#' @param antibiotic_therapy Character, factor, or logical variable indicating
#'   whether antibiotic therapy was administered. Logical `TRUE` values and
#'   affirmative text responses recognized by `respond_yes_regex` (e.g.,
#'   `"Yes"`) are treated as documented antibiotic administration. Values
#'   explicitly indicating that antibiotics were not administered are
#'   classified as `FALSE`. Missing values remain missing unless a documented
#'   `door_to_antibiotics_time` provides independent evidence that antibiotic
#'   administration occurred.
#' @param door_to_antibiotics_time Numeric variable representing the time in
#'   minutes from patient arrival to first antibiotic administration. A
#'   non-missing value is treated as independent evidence that antibiotic
#'   administration occurred. Missing values remain missing for the timeliness
#'   assessment and cannot contribute to the Indicator 14 numerator.
#'
#' @details
#'
#' Injury identification results are resolved across all supplied fields and
#' coding pathways. A record is identified as having a qualifying injury when
#' any ICD-10-CM or AIS15 field contains a qualifying code. When no qualifying
#' code is found, the result is `FALSE` if at least one supplied field contains
#' evaluable code information. The result remains `NA` only when all supplied
#' ICD-10-CM and AIS15 fields are missing. Only records with a confirmed
#' qualifying injury are included in the Indicator 14 denominator.
#'
#' Antibiotic administration status is resolved from the supplied antibiotic
#' therapy field and door-to-antibiotic time. An affirmative therapy response
#' or a non-missing door-to-antibiotic time establishes documented
#' administration. An explicit non-affirmative therapy response with no
#' documented time is classified as `FALSE`. When the therapy response and
#' door-to-antibiotic time are both missing, antibiotic administration status
#' remains `NA`; missing status is not imputed as no administration.
#'
#' The Indicator 14 denominator includes all records with a confirmed
#' qualifying injury. A qualifying record contributes to the numerator only
#' when its documented door-to-antibiotic time is 60 minutes or less. Thus,
#' qualifying records with missing door-to-antibiotic times remain in the
#' denominator but do not contribute to the numerator.
#'
#' Records are de-duplicated using `unique_incident_id`; however, users should
#' ensure their input dataset is structured with one row per patient encounter
#' whenever possible. Datasets containing multiple rows per incident due to
#' joins, expanded diagnosis/AIS15 tables, or Cartesian product may yield
#' unexpected results despite internal de-duplication. Best results are obtained
#' when each incident appears only once and all available ICD-10-CM and AIS15
#' codes are stored within the supplied code fields on the same record.
#' Individual fields may contain multiple codes separated by non-alphanumeric
#' delimiters, such as commas, semicolons, pipes, or spaces.
#'
#' This function:
#' \itemize{
#'   \item Filters records to the specified trauma center levels.
#'   \item De-duplicates records using `unique_incident_id`.
#'   \item Searches one or more ICD-10-CM diagnosis fields for qualifying open
#'   long bone fractures or major traumatic amputations using
#'   `is_seqic_14_qualifying_injury_icd()`.
#'   \item Searches one or more AIS15 code fields for qualifying crush injuries
#'   using `is_seqic_14_qualifying_injury_ais()`.
#'   \item Resolves injury identification across all supplied fields and coding
#'   pathways so that any qualifying result establishes eligibility, an
#'   available non-qualifying result takes precedence over missing fields when
#'   no qualifying result is present, and `NA` is retained only when all injury
#'   code fields are missing.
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
#' Records for which all supplied ICD-10-CM and AIS15 fields are missing have
#' an unknown qualifying-injury status and are not included in the denominator.
#' Records with at least one evaluable code but no qualifying code are treated
#' as non-qualifying and are also excluded from the denominator.
#'
#' Records with confirmed qualifying injuries remain in the denominator when
#' door-to-antibiotic time is missing, but those records cannot contribute to
#' the numerator.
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
#'   \item `total_qualifying_injuries` - Number of qualifying injury patient
#'   records. Identical to denominator_14 and included for reference within the
#'   `seqic_14_supplemental` object.
#'   \item `antibiotics_documented_all_records` - Number of de-duplicated
#'   patient records within the selected trauma center levels with documented
#'   antibiotic administration, regardless of qualifying-injury status.
#'   \item `antibiotics_documented` - Number of qualifying patient records with
#'   documented antibiotic administration.
#'   \item `pct_antibiotics_documented_qualifying` - Percent of qualifying
#'   patient records with documented antibiotic administration.
#'   \item `antibiotics_not_documented_qualifying` - Number of qualifying
#'   patient records with a non-missing antibiotic administration status
#'   classified as
#'   `FALSE`. Records with unresolved antibiotic documentation are excluded
#'   from this count and reported separately.
#'   \item `pct_antibiotics_not_documented_qualifying` - Percent of all
#'   qualifying patient records with a non-missing antibiotic administration
#'   status classified as `FALSE`.
#'   \item `abx_le_60_documented_qualifying` - Number of qualifying patient
#'   records with documented antibiotic administration and a door-to-antibiotic
#'   time of 60 minutes or less.
#'   \item `pct_abx_le_60_among_documented_qualifying` - Percent of qualifying
#'   patient record with documented antibiotic administration that have a
#'   door-to-antibiotic time of 60 minutes or less. Documented administrations
#'   with missing timing remain in the denominator but cannot contribute to the
#'   numerator.
#'   \item `antibiotics_missing_qualifying` - Number of qualifying
#'   patient records for which antibiotic administration status remains
#'   unresolved after evaluating both `antibiotic_therapy` and
#'   `door_to_antibiotics_time`.
#'   \item `pct_antibiotics_missing_qualifying` - Percent of all qualifying
#'   patient records with unresolved antibiotic administration status.
#'   \item `missing_door_to_abx` - Number of qualifying patient records with
#'   missing door-to-antibiotic times.
#'   \item `pct_door_to_abx_missing_qualifying` - Percent of qualifying patient
#'   records with missing door-to-antibiotic times.
#'   \item `door_to_abx_missing_documented_qualifying` - Number of qualifying
#'   patient records with documented antibiotic administration but missing
#'   door-to-antibiotic time.
#'   \item `pct_door_to_abx_missing_among_documented_qualifying` - Percent of
#'   qualifying patient records with documented antibiotic administration that
#'   have missing door-to-antibiotic time.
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
#'   dx2 = c("S06.0X0A", "S22.32XA", "S32.009A", "S62.101A", "S92.901A"),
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
  validate_class(
    input = antibiotic_therapy_check,
    class_type = c("logical", "character", "factor"),
    logic = "or",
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

    # De-duplicate incident records ----
    dplyr::distinct(
      {{ unique_incident_id }},
      .keep_all = TRUE
    ) |>

    # Create Indicator 14 analytic variables ----
    dplyr::mutate(
      # Identify qualifying ICD-10-CM injuries ----
      #
      # Evaluate each supplied ICD-10-CM field independently for:
      #
      #   1. A qualifying open long bone fracture, or
      #   2. A qualifying major traumatic amputation.
      #
      # Resolve the field-level results according to the following hierarchy:
      #
      #   1. TRUE when at least one diagnosis field identifies a qualifying
      #      injury.
      #   2. FALSE when no diagnosis field qualifies and at least one field
      #      evaluates to FALSE.
      #   3. NA when all supplied diagnosis fields are missing.
      qualifying_icd_injury = resolve_logical_results(
        x = dplyr::across(
          dplyr::all_of(icd10_dx_cols_str),
          ~ is_seqic_14_qualifying_injury_icd(x = .x)
        )
      ),

      # Identify qualifying AIS15 crush injuries ----
      #
      # Evaluate each supplied AIS15 field independently for a qualifying upper-
      # or lower-extremity crush injury proximal to the wrist or ankle.
      #
      # Resolve the field-level results according to the following hierarchy:
      #
      #   1. TRUE when at least one AIS15 field identifies a qualifying injury.
      #   2. FALSE when no AIS15 field qualifies and at least one field evaluates
      #      to FALSE.
      #   3. NA when all supplied AIS15 fields are missing.
      qualifying_ais_injury = resolve_logical_results(
        x = dplyr::across(
          dplyr::all_of(ais_cols_str),
          ~ is_seqic_14_qualifying_injury_ais(x = .x)
        )
      ),

      # Identify qualifying injuries across coding pathways ----
      #
      # Combine the resolved ICD-10-CM and AIS15 pathways using the same
      # evidence hierarchy:
      #
      #   1. TRUE when either pathway identifies a qualifying injury.
      #   2. FALSE when neither pathway qualifies and at least one pathway
      #      evaluates to FALSE.
      #   3. NA when both pathways are missing.
      #
      # This allows either coding pathway to establish denominator eligibility.
      # Missing information from one pathway does not obscure an available TRUE
      # or FALSE result from the other pathway.
      qualifying_injury = resolve_logical_results(
        x = dplyr::pick(
          qualifying_icd_injury,
          qualifying_ais_injury
        )
      ),

      # Identify records where antibiotic therapy was documented ----
      #
      # A value of "Yes" or TRUE indicates documented antibiotic
      # administration.
      #
      # Values indicating that antibiotics were not administered are classified
      # as FALSE. Missing antibiotic therapy values remain missing unless a
      # documented door-to-antibiotic time provides independent evidence that
      # antibiotic administration occurred.
      antibiotic_documented = ({{ antibiotic_therapy }} == TRUE |
        grepl(
          pattern = respond_yes_regex,
          x = {{ antibiotic_therapy }},
          ignore.case = TRUE
        )) |
        !is.na({{ door_to_antibiotics_time }}),

      # Identify records with door-to-antibiotic time <= 60 minutes ----
      abx_within_60 = {{ door_to_antibiotics_time }} <= 60,

      # Identify records with missing antibiotic therapy documentation ----
      missing_antibiotics_documentation = is.na(antibiotic_documented),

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

      # Total qualifying injuries ----
      total_qualifying_injuries = denominator_14,

      # Documented antibiotics among all records in the analytic group ----
      #
      # This is not restricted to qualifying injuries.
      antibiotics_documented_all_records = sum(
        antibiotic_documented,
        na.rm = TRUE
      ),

      # Qualifying injuries with documented antibiotics ----
      antibiotics_documented_qualifying = sum(
        qualifying_injury &
          antibiotic_documented,
        na.rm = TRUE
      ),

      # Proportion of qualifying injuries with documented antibiotics ----
      pct_antibiotics_documented_qualifying = dplyr::if_else(
        total_qualifying_injuries > 0,
        antibiotics_documented_qualifying /
          total_qualifying_injuries,
        NA_real_
      ),

      # Qualifying injuries with antibiotics explicitly not documented ----
      antibiotics_not_documented_qualifying = sum(
        qualifying_injury &
          !antibiotic_documented,
        na.rm = TRUE
      ),

      # Proportion of qualifying injuries with antibiotics explicitly ----
      # not documented.
      pct_antibiotics_not_documented_qualifying = dplyr::if_else(
        total_qualifying_injuries > 0,
        antibiotics_not_documented_qualifying /
          total_qualifying_injuries,
        NA_real_
      ),

      # Qualifying injuries with missing antibiotic documentation ----
      antibiotics_missing_qualifying = sum(
        qualifying_injury &
          missing_antibiotics_documentation,
        na.rm = TRUE
      ),

      # Proportion of qualifying injuries with missing antibiotic ----
      # documentation.
      pct_antibiotics_missing_qualifying = dplyr::if_else(
        total_qualifying_injuries > 0,
        antibiotics_missing_qualifying /
          total_qualifying_injuries,
        NA_real_
      ),

      ###_______________________________________________________________________
      # Timeliness among qualifying injuries with antibiotics documented ----
      ###_______________________________________________________________________

      # Qualifying injuries with documented antibiotics administered ----
      # within 60 minutes.
      abx_le_60_documented_qualifying = sum(
        qualifying_injury &
          antibiotic_documented &
          abx_within_60,
        na.rm = TRUE
      ),

      # Proportion administered within 60 minutes among qualifying injuries ----
      # with documented antibiotics.
      pct_abx_le_60_among_documented_qualifying = dplyr::if_else(
        antibiotics_documented_qualifying > 0,
        abx_le_60_documented_qualifying /
          antibiotics_documented_qualifying,
        NA_real_
      ),

      ###_______________________________________________________________________
      # Door-to-antibiotic documentation metrics ----
      ###_______________________________________________________________________

      # Qualifying injuries with missing door-to-antibiotic time ----
      door_to_abx_missing_qualifying = sum(
        qualifying_injury &
          missing_door_to_abx,
        na.rm = TRUE
      ),

      # Proportion of qualifying injuries with missing door-to-antibiotic time ----
      pct_door_to_abx_missing_qualifying = dplyr::if_else(
        total_qualifying_injuries > 0,
        door_to_abx_missing_qualifying /
          total_qualifying_injuries,
        NA_real_
      ),

      # Qualifying injuries with documented antibiotics but missing ----
      # door-to-antibiotic time.
      door_to_abx_missing_documented_qualifying = sum(
        qualifying_injury &
          antibiotic_documented &
          missing_door_to_abx,
        na.rm = TRUE
      ),

      # Proportion with missing door-to-antibiotic time among qualifying ----
      # injuries with documented antibiotics.
      pct_door_to_abx_missing_among_documented_qualifying = dplyr::if_else(
        antibiotics_documented_qualifying > 0,
        door_to_abx_missing_documented_qualifying /
          antibiotics_documented_qualifying,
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
      total_qualifying_injuries,
      antibiotics_documented_all_records,
      antibiotics_documented_qualifying,
      pct_antibiotics_documented_qualifying,
      antibiotics_not_documented_qualifying,
      pct_antibiotics_not_documented_qualifying,
      antibiotics_missing_qualifying,
      pct_antibiotics_missing_qualifying,
      abx_le_60_documented_qualifying,
      pct_abx_le_60_among_documented_qualifying,
      door_to_abx_missing_qualifying,
      pct_door_to_abx_missing_qualifying,
      door_to_abx_missing_documented_qualifying,
      pct_door_to_abx_missing_among_documented_qualifying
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
