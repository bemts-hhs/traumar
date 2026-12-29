# traumar 1.3.0

## New Features

- Added five new SEQIC pediatric quality indicators:
  - Antibiotic administration within 60 minutes for pediatric patients with open
    long bone fractures ([#32](https://github.com/bemts-hhs/traumar/issues/32)) 

  - Transfer of pediatric patients with neurotrauma or major multisystem trauma
    to a Pediatric Trauma Center (PTC)
    ([#33](https://github.com/bemts-hhs/traumar/issues/33)) 

  - Transfer of pediatric patients with major orthopedic trauma to a Pediatric
    Trauma Center (PTC) ([#34](https://github.com/bemts-hhs/traumar/issues/34))  

  - Tranexamic acid (TXA) administration within 3 hours for pediatric patients
    with major trauma requiring transfusion
    ([#35](https://github.com/bemts-hhs/traumar/issues/35))  

  - Documentation of a complete emergency department vital sign assessment
    ([#36](https://github.com/bemts-hhs/traumar/issues/36))  

- Added flexible age-group reporting support for pediatric quality indicators
  using configurable age group definitions.

- Added comprehensive unit testing for `seqic_indicator_14()`, including primary
  and supplemental measure calculations, the inclusive 60-minute antibiotic
  threshold, grouping, filtering, deduplication, confidence intervals, and input
  validation. 

- Added test coverage for qualifying ICD-10-CM and AIS15 injury pathways,
  including open long bone fractures, major traumatic amputations, qualifying
  crush injuries, multiple code fields, combined injury pathways, and
  missing-value propagation. 

## Enhancements

### Internal

- Added reusable regular-expression constants for common Yes/No value
  matching and drug-screen classification.

- Continued standardization of indicator logic through centralized pattern
  matching definitions in `R/constants.R`, reducing duplication and improving
  consistency across SEQIC indicator implementations.

- In `seqic_indicator_8()`, updated risk-group output ordering to include
  `risk_group` when grouped summaries are requested, providing more consistent
  and deterministic reporting output.

- Standardized categorical response handling in `seqic_indicator_9()`
  through reuse of centralized regular-expression helpers defined in
  `R/constants.R`.

- Centralized transport-method exclusion definitions used by
  `seqic_indicator_9()` within `R/constants.R`, reducing duplicated
  pattern construction logic and improving maintainability.

- Improved consistency of `seqic_indicator_9()` overall,
  trauma-team-activation, risk-group, and combined stratified outputs
  through normalized trauma team activation grouping.

- Standardized transfer-out filtering in `seqic_indicator_11()` through
  reuse of centralized response-matching regular expressions.

- Standardized receiving-facility filtering in `seqic_indicator_11()`
  through reuse of centralized response-matching regular expressions.

- Improved consistency between `seqic_indicator_11()` and other SEQIC
  indicators by adopting shared response normalization logic for transfer
  and receiving status variables.

- Removed redundant grouping-variable validation logic from
  `seqic_indicator_13()` and standardized use of centralized validation
  helpers.

- Improved consistency of grouping-variable validation across
  `seqic_indicator_*()` functions by documenting and supporting grouping
  variables supplied as either character or factor vectors.

### `is_it_normal()`

- Expanded grouped summary output to include tenth and ninetieth percentiles and
  Median Absolute Deviation (MAD), improving support for robust distribution
  assessment and outlier detection
  ([#30](https://github.com/bemts-hhs/traumar/issues/30)). 

- Summary statistics now retain full precision rather than being internally
  rounded ([#30](https://github.com/bemts-hhs/traumar/issues/30)). 

- Refactored plotting infrastructure into reusable internal helper functions,
  improving maintainability, consistency, and testability
  ([#37](https://github.com/bemts-hhs/traumar/issues/37),
  [#39](https://github.com/bemts-hhs/traumar/issues/39),
  [#40](https://github.com/bemts-hhs/traumar/issues/40),
  [#41](https://github.com/bemts-hhs/traumar/issues/41),
  [#42](https://github.com/bemts-hhs/traumar/issues/42),
  [#43](https://github.com/bemts-hhs/traumar/issues/43)). 

- Added new internal plotting helpers:
  - `is_valid_for_plotting()`
  - `calculate_histogram_binwidth()`
  - `make_density_plot()`
  - `make_hist_plot()`
  - `make_boxplot()`
  - `make_qq_plot()`

- Histogram bin widths are now determined automatically using the
  Freedman-Diaconis rule
  ([#38](https://github.com/bemts-hhs/traumar/issues/38)). 

- Improved diagnostic plot readability by simplifying titles, centralizing
  annotations, reducing redundant text, and displaying grouping information at
  the patchwork level ([#44](https://github.com/bemts-hhs/traumar/issues/44),
  [#45](https://github.com/bemts-hhs/traumar/issues/45),
  [#46](https://github.com/bemts-hhs/traumar/issues/46),
  [#47](https://github.com/bemts-hhs/traumar/issues/47)). 

- Expanded internal documentation and standardized plotting helper interfaces to
  improve maintainability and consistency
  ([#37](https://github.com/bemts-hhs/traumar/issues/37),
  [#38](https://github.com/bemts-hhs/traumar/issues/38),
  [#39](https://github.com/bemts-hhs/traumar/issues/39),
  [#40](https://github.com/bemts-hhs/traumar/issues/40),
  [#41](https://github.com/bemts-hhs/traumar/issues/41),
  [#42](https://github.com/bemts-hhs/traumar/issues/42),
  [#43](https://github.com/bemts-hhs/traumar/issues/43),
  [#48](https://github.com/bemts-hhs/traumar/issues/48)).

- Updated `seqic_indicator_1()` to consistently exclude records with missing
  provider response times before identifying the first eligible provider
  response for SEQIC Indicators 1a, 1b, 1d, and 1e.

- Improved internal consistency of timeliness calculations across SEQIC
  Indicator 1 submeasures by applying a common response-time eligibility
  definition prior to performance assessment.

- Replaced hard-coded provider service type matching in
  `seqic_indicator_1()` with centralized regular-expression-based matching,
  improving tolerance to capitalization and spacing differences while
  preserving NTDS-aligned measure populations.

- Simplified denominator calculations for timeliness measures in
  `seqic_indicator_1()` following response-time eligibility filtering.

- Updated `seqic_indicator_4()` to use centralized regular-expression-based
  matching for deceased patient dispositions and autopsy documentation,
  improving robustness to capitalization and formatting differences.

- Updated `seqic_indicator_5()` to use centralized regular-expression-based
  matching for NTDB-aligned drug-screen values, improving robustness to
  capitalization and whitespace differences while preserving the intended
  SEQIC measurement population.

- Expanded supported drug-screen terminology in `seqic_indicator_5()` by
  adding additional recognized aliases (e.g., cannabis, ecstasy) and moved
  drug-screen matching patterns to package constants for improved
  maintainability and consistency.

- Updated `seqic_indicator_6()` to support case-insensitive matching of
  transfer and low-GCS indicator values using centralized Yes/No regular
  expressions, improving compatibility with heterogeneous registry exports.

- Updated `seqic_indicator_7()` to support case-insensitive matching of
  transfer-out indicators when identifying final trauma center encounters,
  improving consistency with Indicator 6 and reducing sensitivity to
  capitalization differences in registry data.

- Updated `seqic_indicator_8()` to support case-insensitive matching of
  mortality indicators using centralized Yes/No regular expressions,
  improving compatibility with heterogeneous registry exports while
  preserving existing measure definitions.

- Standardized mortality classification logic in `seqic_indicator_8()`
  to align with the regex-based handling of categorical responses adopted
  in other SEQIC indicators

- Updated `seqic_indicator_9()` to use centralized regular-expression-based
  matching for transfer-out indicators, improving robustness to
  capitalization, whitespace differences, and heterogeneous registry
  coding conventions.

- Standardized trauma team activation classification within
  `seqic_indicator_9()` by normalizing logical and Yes/No response values
  into a common activation indicator prior to stratified reporting.

- In `seqic_indicator_9()`, expanded transport-method exclusion handling to
  recognize additional non-EMS transport values, including `"Unknown"`,
  improving consistency with documented inclusion and exclusion criteria.

- In `seqic_indicator_9()`, moved transport-method exclusion patterns to
  centralized constants in `R/constants.R`, improving maintainability and
  consistency across SEQIC indicator implementations.

- Updated `seqic_indicator_10()` to support standardized transfer-out
  indicator handling using centralized response-matching logic, improving
  consistency with other SEQIC indicators.

- Updated ISS-based triage classification in `seqic_indicator_10()` to use a
  complete Cribari-based severity classification, where ISS >= 16 is treated
  as major trauma and ISS < 16 is treated as minor trauma. The previous logic
  utilized `iss < 9` for minor trauma and `iss > 15` for major trauma,
  effectively leaving out patients with `iss <= 15 & iss >= 9`. This positions
  `seqic_indicator_10()` squarely with existing literature on the Cribari
  method, such as (Peng & Xiang,
  2016)[https://pmc.ncbi.nlm.nih.gov/articles/PMC6469681/], and (Dunham et al.
  2024)[https://pubmed.ncbi.nlm.nih.gov/39655110/] 

- Improved NFTI-based triage classification in `seqic_indicator_10()` by
  supporting logical values and case-insensitive Positive/Negative and
  Yes/No response formats.

- Added centralized NFTI classification regular expressions in
  `R/constants.R` and reused them within `seqic_indicator_10()` to improve
  consistency and maintainability.

- Updated `seqic_indicator_11()` to use standardized transfer and receiving
  indicator handling through centralized response-matching regular
  expressions, improving compatibility with heterogeneous registry coding
  conventions.

- Improved consistency of `seqic_indicator_11()` data preparation logic by
  aligning transfer and receiving eligibility filtering with other SEQIC
  indicators.

- Updated `seqic_indicator_12()` validation to require non-negative
  `data_entry_time` values, improving data quality checks and preventing
  invalid discharge-to-registry-entry intervals from being included in
  timeliness calculations.

- Updated `seqic_indicator_13()` validation to enforce valid ranges for
  both `validity_score` and `validity_threshold` (0–100%), improving data
  quality checks and preventing invalid registry validity values from
  being included in performance calculations.

- Improved consistency of `seqic_indicator_13()` processing by explicitly
  evaluating trauma registry record validity against a user-defined
  threshold after trauma-level filtering and incident-level
  deduplication.

### Relative Mortality Metric (`rmm()` and `rm_bin_summary()`)

- Added a new `confidence_level` argument, allowing arbitrary confidence levels
  instead of a fixed 95% confidence interval
  ([#54](https://github.com/bemts-hhs/traumar/issues/54)). 

- Updated confidence interval methodology to:
  - Use dynamically computed quantiles rather than hard-coded z-scores
  - Implement Napoli et al. (2017) empirical confidence interval propagation
  - Return confidence interval half-widths
  - Honor user-specified confidence levels throughout
  ([#54](https://github.com/bemts-hhs/traumar/issues/54))

- Replaced standard-error-based bootstrap confidence intervals with percentile
  bootstrap intervals derived directly from the bootstrap distribution,
  improving performance for skewed and bounded RMM distributions
  ([#54](https://github.com/bemts-hhs/traumar/issues/54)). 

- Improved reproducibility by replacing `set.seed()` with `withr::local_seed()`,
  preventing modification of the caller's RNG state while preserving
  deterministic results ([#58](https://github.com/bemts-hhs/traumar/issues/58)). 

- Added validation for threshold ordering (`Threshold_1 < Threshold_2`) and
  divisor requirements (`Divisor1 >= 1`, `Divisor2 >= 1`) with improved error
  messages ([#55](https://github.com/bemts-hhs/traumar/issues/55),
  [#56](https://github.com/bemts-hhs/traumar/issues/56)). 

- Improved numerical stability and handling of confidence interval edge cases
  near the theoretical RMM bounds of `[-1, 1]`
  ([#57](https://github.com/bemts-hhs/traumar/issues/57)). 

- Refactored bootstrap processing and confidence interval calculations,
  improving consistency between `rmm()` and `rm_bin_summary()` implementations. 

## Bug Fixes and Documentation

- Improved documentation in the README and the functions below that previously
  referred to "patients" to clarify that traumar analyzes records rather than
  individuals. Counts proportions, and other summary measures are calculated at
  the record level unless the user supplies a dataset that has been deduplicated
  to the patient level using `unique_incident_id` or another appropriate
  identifier. 

  - `seqic_indicator_4()`
  - `seqic_indicator_5()`
  - `seqic_indicator_6()`
  - `seqic_indicator_7()`
  - `seqic_indicator_8()`
  - `seqic_indicator_9()`
  - `seqic_indicator_10()`
  - `seqic_indicator_11()`
  - `seqic_indicator_12()`
  - `seqic_indicator_13()`
  - `seqic_indicator_14()`

- Fixed documentation inconsistencies in `trauma_performance()` and
  `trauma_case_mix()` related to outcome coding and validation of survival
  probability (`Ps`) values
  ([#60](https://github.com/bemts-hhs/traumar/issues/60),
  [#61](https://github.com/bemts-hhs/traumar/issues/61)). 

- Fixed incorrect survivor and death counts reported by `trauma_case_mix()`.
  Survivors are now correctly coded as `0` and decedents as `1`, consistent with
  package conventions and documentation
  ([#61](https://github.com/bemts-hhs/traumar/issues/61)). 

- `Ps_range` is now explicitly converted to an ordered factor in
  `trauma_case_mix()` to ensure stable category ordering
  ([#61](https://github.com/bemts-hhs/traumar/issues/61)). 

- Updated documentation for `rmm()` and `rm_bin_summary()` to reflect:
  - Napoli-style empirical confidence intervals
  - Percentile bootstrap confidence intervals
  - Configurable confidence levels
  - Confidence interval half-width reporting

- Added and expanded test coverage for:
  - Threshold and divisor validation
  - Confidence interval generation
  - RNG reproducibility and state preservation
  - Empirical and bootstrap confidence interval calculations
  ([#54](https://github.com/bemts-hhs/traumar/issues/54),
   [#55](https://github.com/bemts-hhs/traumar/issues/55),
   [#58](https://github.com/bemts-hhs/traumar/issues/58))

- Clarified that timeliness indicators (1a, 1b, 1d, and 1e) are based on the
  first documented eligible provider response and exclude records with missing
  response-time documentation.

- Clarified that missing response-time documentation is assessed separately
  through SEQIC Indicators 1c and 1f.

- Improved documentation consistency for SEQIC Indicator 4 regarding autopsy
  documentation and deceased patient identification criteria.

- Clarified that SEQIC Indicators 5c and 5d are based on a predefined
  NTDB-aligned drug-screen value set rather than generic non-missing drug
  screening documentation.

- Improved SEQIC Indicator 6 documentation to describe case-insensitive
  handling of transfer indicators and corrected record-level measure wording.

- Improved SEQIC Indicator 7 documentation describing eligibility criteria
  for final trauma center encounters and transfer-out status determination.

- Improved SEQIC indicator documentation throughout the package by clarifying
  units of analysis, record deduplication procedures, measure definitions,
  numerator and denominator specifications, and eligibility criteria.

- Clarified SEQIC Indicator 7 to explicitly describe evaluation of the final
  trauma center encounter associated with a trauma record and to distinguish
  this measure from analyses of intermediate transfer facilities.

- In `seqic_indicator_8()`, clarified that mortality status may be represented
  using logical values or case-insensitive Yes/No responses. 

- Clarified the definition of survival used in Indicator 8, specifying that
  survivors are records not identified as deceased through logical `TRUE`
  values or case-insensitive matching of `"Yes"` responses.

- Clarified `seqic_indicator_9()` handling of trauma team activation
  variables, including support for logical values and case-insensitive
  Yes/No responses.

- Improved `seqic_indicator_9()` documentation describing transfer-out
  eligibility criteria and alignment with standardized response matching
  used elsewhere in the package.

- Updated `seqic_indicator_9()` confidence-interval documentation to
  reflect that confidence intervals are included when requested rather
  than implying a logical `TRUE/FALSE` interface.

- Improved alignment between documented transport-method exclusions and
  the implemented exclusion logic used by `seqic_indicator_9()`.

- Clarified that `seqic_indicator_10()` requires pre-calculated ISS values
  and does not derive Injury Severity Scores internally.

- Clarified that `seqic_indicator_10()` requires pre-calculated NFTI
  classifications and does not derive Need For Trauma Intervention
  classifications internally.

- Updated `seqic_indicator_10()` documentation to reflect the current
  ISS-based triage classification methodology used by the function.

- Expanded `seqic_indicator_10()` documentation describing accepted NFTI
  value formats, including logical, `"Positive" or "Negative"`, and 
  `"Yes" or "No"` classifications.

- Renamed SEQIC Indicator 11 to better reflect the measure's underlying
  methodology and observed patient characteristics rather than implying a
  trauma team activation or overtriage assessment.

- Clarified that `seqic_indicator_11()` evaluates transferred-in trauma
  patients who remain at the reporting trauma center and are not
  subsequently transferred out.

- Improved `seqic_indicator_11()` documentation describing the eligible
  study population as patients for whom the reporting trauma center
  represents the final receiving facility.

- Clarified that `seqic_indicator_11()` identifies low-acuity transfer
  patients based on ISS < 9 and emergency department length of stay less
  than 24 hours.

- Improved alignment between the documented Indicator 11 definition and
  the implemented numerator and denominator calculations.

- Clarified that `seqic_indicator_12()` evaluates timeliness using a
  user-supplied, pre-calculated discharge-to-registry-entry interval and
  does not derive registry entry timing internally.

- Expanded `seqic_indicator_12()` documentation describing facility
  exclusion handling, incident-level deduplication, denominator
  construction, and timeliness-threshold evaluation criteria.

- Clarified that all `seqic_indicator_*()` functions support grouping
  variables supplied as either character or factor vectors, improving
  consistency between function documentation and input validation
  behavior.

- Clarified `seqic_indicator_13()` documentation to indicate that
  `validity_score` represents a user-supplied, pre-calculated data
  validity percentage and is not derived internally by the function.

- Expanded `seqic_indicator_13()` documentation describing the eligible
  study population, incident-level deduplication process, validity-score
  threshold evaluation, and denominator construction.

## Deprecation

- `%not_in%` will now produce a deprecation error. Users are still encouraged to
  use `%notin%` from `base`. 

# traumar 1.2.7
- Deprecated `%not_in%` in favor of the `base` R `%notin%` operator (available
  in `R 4.6.0`). Calls to `%not_in%` now produce a deprecation warning, and
  users are encouraged to migrate to the `base` operator.  

# traumar 1.2.6
- Deprecate the `n_decimal` argument for `pretty_number()`, use `digits`
  instead. This is a full deprecation which will now produce an error.
- Remove limits on `pretty_percent()` so that it can handle negative numbers as
  well as positive. Removed limits bounding the input at [0, 1]. 
- Added tests for `validate_set()`, `validate_numeric()` tests were improved,
  `validate_names()`, added tests for `validate_length()` and
  `validate_error_type()`. 
- Removed documentation for the `validate_*()` family of functions and used
  keyword internal in their documentation.
- Implemented `usethis::use_tidy_*` package helpers to clean up various parts of
  the package such as workflows and using `Air` as the code formatter
  throughout. 

# traumar 1.2.5

- An update was made to `traumar::seqic_indicator_7()` in the portion of the code where the `denominator_7` is calculated. The denominator is no longer calculated as `dplyr::n()`, and instead uses the following in order to accurately calculate the denominator that reflects the definitive care population:

`denominator_7 = sum({{ transfer_out_indicator }}} %in% c(FALSE, "No"), na.rm = TRUE)`

# traumar 1.2.4

- Added the functions to perform all data validation. These functions take the form of `validate_*()`, such as `validate_character_factor()`. After exploring options from other packages to lean on existing methods to validate data via functional programming, the decision was made to create functions "in-house" to avoid issues with adding another dependency. The `validate_*()` family of functions is not exported from `traumar`.

- Updated unit tests throughout the package given the addition of new data validation methodology.

- Ensured that plenty of comments are provided throughout the functions in the package to enhance understanding of the code and collaboration.

- `pretty_number()` now uses a `digits` argument instead of `n_decimal`. `n_decimal` has been deprecated and will now issue a warning, but the function will still work using the `n_decimal` argument. In a later release, `n_decimal` will be fully deprecated.

- `rmm()` and `rm_bin_summary()` will now fail if the `seed` argument is not of class numeric or integer.

- Added section headers throughout the code base to make navigation within most modern IDEs easier.

- Error/warning messages will now directly name the function in the call stack that is most helpful. For example, if some data validation triggers an error within `traumar::seqic_indicator1()`, then `traumar::seqic_indicator1()` will show up in the error message, instead of some other function such as a `cli` function or one of the new `validate_*()` functions.

- Improved `small_count_label()` code readability in the control flow chunk where values less than the cutoff are manipulated depending on user input.

- `trauma_performance()` now acts as a wrapper for `trauma_case_mix()` as `trauma_performance()` now calls `trauma_case_mix()` under the hood instead of explicitly performing the same operations. This makes the functionality more maintainable for any future iterations.

# traumar 1.2.3

- `probability_of_survival()` was updated to enhance code readability and leverage mathematical notation in the calculation of predicted survival probabilities. The function now aligns with the coefficients published in Norouzi et al. (2013) and Merchant et al. (2023). Consistent with Boyd et al. (1987), the function does not treat patients under 15 years of age differently and accounts for penetrating injuries similarly to other age groups. This update ensures a standardized approach to calculating survival probabilities for both blunt and penetrating traumas.

- From this release forward, all development of `traumar` will be done in the IDE Positron!

# traumar 1.2.2

- `rmm()`, `rm_bin_summary()`, and `nonlinear_bins()`: Updated the documentation for the threshold arguments along with the divisor arguments. These were updated along with the Details section of the `nonlinear_bins()` function documentation to provide a better explanation of the binning algorithm under the hood.

- `probability_of_survival()`: Updated the Return section documentation to be more accurate that the output is not a percentage, it is the predicted probability of survival on a scale from 0 to 1. A previous version of this function was multiplied by 100 to seem more like a percentage.

# traumar 1.2.1

- Within the `trauma_performance()` function, renamed the variable `predicted_prob_death` to `scale_factor` which is commensurate with the source literature.

- updated comments in `trauma_performance()` for `z_method` method of the `Z_score` to reflect the right text.

- In `trauma_performance()`, completed the comment where the `scale_factor` is created so that it is complete and clear.

- Corrected a test error at CRAN from using bootstrap CI process in testing with 100,000 observations and 100 bootstrap samples to make sure `rmm()` and `rm_bin_summary()` ran in under 60 sec. That test now does not use the bootstrap process so the core function can be tested and will always run in under a minute with 100,000 observations.

- Cleaned up other tests within for relative_mortality.R that were checking for correct error / warning handling where multiple lines of output were sent to the console. Built a custom function to deal with those scenarios and correctly perform those unit tests.

# traumar 1.2.0

- This minor release introduces functionality to demonstrate how the Iowa trauma system currently engages in the quality improvement process using the System Evaluation and Quality Improvement Committee (SEQIC) Indicators.

- Added a [Contributor Code of Conduct](https://bemts-hhs.github.io/traumar/CODE_OF_CONDUCT.html) and support information.

- Additionally, a convenience function `is_it_normal()` provides the ability for users of `traumar` to get descriptive statistics on one or more numeric variables, with optional normality tests, and diagnostic plots (for one variable only). Grouping functionality is also supported in `is_it_normal()` to conduct exploratory data analysis of one or more variables within zero or more groups.

- Added the following functions:

  - `seqic_indicator_1()`
  - `seqic_indicator_2()`
  - `seqic_indicator_3()`
  - `seqic_indicator_4()`
  - `seqic_indicator_5()`
  - `seqic_indicator_6()`
  - `seqic_indicator_7()`
  - `seqic_indicator_8()`
  - `seqic_indicator_9()`
  - `seqic_indicator_10()`
  - `seqic_indicator_11()`
  - `seqic_indicator_12()`
  - `seqic_indicator_13()`
  - `is_it_normal()`

- A fix was applied to `nonlinear_bins()` to make the `percent` column calculate correctly when groups were not introduced.

- Removed hard-coded rounding from most calculations within the package where possible.

- Improved examples for the the package's README, `probability_of_survival()`, `nonlinear_bins()`, `rmm()`, and `rm_bin_summary()` using more helpful data.

- Improved error messages coming from `nonlinear_bins()` when the argument `Ps_col` does not follow the expected distribution of the calculated probability of survival, and/or a sample size too small to calculate bins is passed to the function, including when passed to `rmm()` and `rm_bin_summary()`.

- Code formatting changed to the `air` package through the RStudio IDE.

- Updated data validation for `trauma_case_mix()`, `trauma_performance()`, `nonlinear_bins()`, `rmm()`, and `rm_bin_summary()` to provide improved messaging related to missings in `Ps_col` and `outcome_col` .

- Across functions using the probability of survival calculation, it is expected that Ps values have a range of \[0, 1\]. Functions will no longer handle values in percentage format (e.g. 10, 50, 98).

- The `outcome` argument was removed from `trauma_performance()` to remove ambiguity in the nature of the `outcome_col` values. Only values of `TRUE/FALSE` and `1/0` are accepted.

- The `diagnostics` argument was removed from `trauma_performance()` to make the user interface smoother. Instead of providing guidance via outputs to the console, users are encouraged to seek assistance with interpreting results via the source academic literature and the package documentation.

- `trauma_performance()` will no longer provide a pivoted output as a default. Users can elect to pivot the outputs as needed in their workflows.

- `rmm()` and `rm_bin_summary()` now have a new argument `bootstrap_ci` that allows a user to elect to use the bootstrap CIs, or not. `bootstrap_ci` defaults to `TRUE` in order to better support backward compatibility.

# traumar 1.1.0

## New Features

- Added optional grouping functionality to `nonlinear_bins()`, `rmm()`, and `rm_bin_summary()`.

  - Setting `group_vars = NULL` applies the functions to the entire dataset without subgrouping.

  - For pivoting the `rmm()` outputs longer, setting `pivot = TRUE` will work when `group_vars` is invoked by pivoting longer with the grouping context.

## Enhancements

- Improved `NA` handling in `rmm()` and `rm_bin_summary()`.

- Ensured RMM calculations remain within the expected range of \[-1 to 1\], including their 95% confidence intervals.

- Optimized `nonlinear_bins()` by replacing its internal `for` loop with `dplyr` functions, enhancing accuracy and efficiency without introducing breaking changes.

- Improved command line messaging and documentation within `rmm()` and `rm_bin_summary()` regarding probability of survival values `Ps_col < 0` and `Ps_col > 1`. Now, these functions will throw an error if probability of survival values are `Ps_col < 0` or `Ps_col > 1`.

- The `nonlinear_bins()` function has improved data validation for the `Ps_col` variable.

------------------------------------------------------------------------

# traumar 1.0.0

- Initial release to CRAN.\
- Achieved comprehensive test coverage (\>90%).

------------------------------------------------------------------------

# traumar 0.0.1.9000

- Introduced `probability_of_survival()` function.\
- Expanded outputs for:
  - `rmm()`\
  - `rm_bin_summary()`\
  - `nonlinear_bins()`\
- Updated existing tests and added new test cases.\
- Began test coverage improvements.

------------------------------------------------------------------------

# traumar 0.0.1

- Introduced core package functions:
  - `trauma_case_mix()`\
  - `trauma_performance()`\
  - `rmm()`\
  - `rm_bin_summary()`\
  - `nonlinear_bins()`\
  - `impute()`\
  - `normalize()`\
  - `season()`\
  - `weekend()`\
  - `pretty_number()`\
  - `pretty_percent()`\
  - `small_count_label()`\
  - `stat_sig()`\
  - `theme_cleaner()`\
  - `%not_in%`\
- Established package framework and initialization.
