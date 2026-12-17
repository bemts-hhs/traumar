# traumar 1.3.0

## New Features

* Added SEQIC indicator for antibiotic administration within 60 minutes for pediatric patients with open long bone fractures ([#32](https://github.com/bemts-hhs/traumar/issues/32)).

* Added SEQIC indicator for transfer of pediatric patients with neurotrauma or major multisystem trauma to a Pediatric Trauma Center (PTC) ([#33](https://github.com/bemts-hhs/traumar/issues/33)).

* Added SEQIC indicator for transfer of pediatric patients with major orthopedic trauma to a Pediatric Trauma Center (PTC) ([#34](https://github.com/bemts-hhs/traumar/issues/34)).

* Added SEQIC indicator for tranexamic acid (TXA) administration within 3 hours for pediatric patients with major trauma requiring transfusion ([#35](https://github.com/bemts-hhs/traumar/issues/35)).

* Added SEQIC indicator for documentation of a complete emergency department vital sign assessment ([#36](https://github.com/bemts-hhs/traumar/issues/36)).

* Added flexible age-group reporting support for pediatric quality indicators using configurable age group definitions.

## Enhancements

### `is_it_normal()`

* Expanded grouped summary output from `is_it_normal()` to include tenth and ninetieth percentiles and Median Absolute Deviation (MAD), improving support for robust distributional assessment and outlier detection ([#30](https://github.com/bemts-hhs/traumar/issues/30)).

* Improved `is_it_normal()` reporting by retaining full precision for summary
  statistics rather than applying internal rounding ([#30](https://github.com/bemts-hhs/traumar/issues/30)).

* Refactored plotting infrastructure by extracting nested plotting utilities
  into standalone internal helper functions, improving maintainability,
  consistency, and testability
  ([#37](https://github.com/bemts-hhs/traumar/issues/37),
  [#39](https://github.com/bemts-hhs/traumar/issues/39),
  [#40](https://github.com/bemts-hhs/traumar/issues/40),
  [#41](https://github.com/bemts-hhs/traumar/issues/41),
  [#42](https://github.com/bemts-hhs/traumar/issues/42), [#43](https://github.com/bemts-hhs/traumar/issues/43))

* Added new internal helpers:
  - `is_valid_for_plotting()`
  - `calculate_histogram_binwidth()`
  - `make_density_plot()`
  - `make_hist_plot()`
  - `make_boxplot()`
  - `make_qq_plot()`

* Histogram generation now uses the Freedman-Diaconis rule for automatic bin width calculation through the new internal helper `calculate_histogram_binwidth()` ([#38](https://github.com/bemts-hhs/traumar/issues/38)).

* Standardized plotting helper interfaces by adopting a common argument structure across all internal plotting utilities, reducing code duplication and simplifying maintenance ([#43](https://github.com/bemts-hhs/traumar/issues/43)).

* Improved internal documentation for plotting helpers with expanded roxygen2
  documentation, implementation notes, and method-specific comments describing
  statistical and graphical approaches
  ([#37](https://github.com/bemts-hhs/traumar/issues/37), 
  [#38](https://github.com/bemts-hhs/traumar/issues/38),
  [#39](https://github.com/bemts-hhs/traumar/issues/39),
  [#40](https://github.com/bemts-hhs/traumar/issues/40),
  [#41](https://github.com/bemts-hhs/traumar/issues/41),
  [#42](https://github.com/bemts-hhs/traumar/issues/42), [#48](https://github.com/bemts-hhs/traumar/issues/48))

* Refactored diagnostic plot labeling to improve readability and reduce visual clutter ([#44](https://github.com/bemts-hhs/traumar/issues/44), [#45](https://github.com/bemts-hhs/traumar/issues/45), [#46](https://github.com/bemts-hhs/traumar/issues/46), [#47](https://github.com/bemts-hhs/traumar/issues/47)):
  - Individual plots now display concise titles describing only the plot type.
  - Variable names are displayed once at the patchwork level.
  - Diagnostic plot collections now include a standardized subtitle,
    `"Exploratory assessment of distributional assumptions"`.
  - Grouping context is displayed using patchwork captions rather than repeated within individual panel titles.

* Improved patchwork-based visualization output by centralizing plot annotations and reducing redundant text across multi-panel diagnostic displays ([#44](https://github.com/bemts-hhs/traumar/issues/44), [#45](https://github.com/bemts-hhs/traumar/issues/45), [#46](https://github.com/bemts-hhs/traumar/issues/46), [#47](https://github.com/bemts-hhs/traumar/issues/47)).

* Updated internal plotting documentation and comments to reflect the new annotation strategy and helper-based plotting architecture [#48](https://github.com/bemts-hhs/traumar/issues/48).

### Relative Mortality Metric (RMM) Improvements

The Relative Mortality Metric functions (`rmm()` and `rm_bin_summary()`) received substantial updates to improve statistical rigor, reproducibility, validation, and documentation.

#### Statistical Methodology

##### Confidence Interval Enhancements

- Added a new `confidence_level` argument to `rmm()` and `rm_bin_summary()`
  allowing users to specify arbitrary confidence levels rather than relying on a
  fixed 95% confidence interval. ([#54](https://github.com/bemts-hhs/traumar/issues/54))
- Replaced hard-coded Z-scores (`1.96`) with dynamically computed quantiles
  using `stats::qnorm()`. ([#54](https://github.com/bemts-hhs/traumar/issues/54))
- Updated empirical confidence interval calculations to align with the
  methodology described by Napoli et al. (2017). ([#54](https://github.com/bemts-hhs/traumar/issues/54))
- Implemented Napoli et al. (2017) confidence interval propagation using
  bin-level mortality error estimates (`E_b`) for population RMM confidence
  limits. ([#54](https://github.com/bemts-hhs/traumar/issues/54))
- Updated confidence interval reporting to return interval half-widths for both
  empirical and bootstrap confidence intervals. ([#54](https://github.com/bemts-hhs/traumar/issues/54))

##### Bootstrap Confidence Intervals

- Replaced standard-error-based bootstrap confidence intervals with percentile
  bootstrap confidence intervals. ([#54](https://github.com/bemts-hhs/traumar/issues/54))
- Bootstrap limits now derive directly from the empirical bootstrap
  distribution. ([#54](https://github.com/bemts-hhs/traumar/issues/54)
- Bootstrap confidence limits automatically honor the user-specified
  `confidence_level`. ([#54](https://github.com/bemts-hhs/traumar/issues/54)
- Improved confidence interval behavior for skewed and bounded RMM
  distributions. ([#54](https://github.com/bemts-hhs/traumar/issues/54)

#### Reproducibility

##### RNG Isolation

- Replaced direct calls to `set.seed()` with `withr::local_seed()`. ([#58](https://github.com/bemts-hhs/traumar/issues/58))
- Prevents `rmm()` and `rm_bin_summary()` from modifying the caller's random
  number generator state. ([#58](https://github.com/bemts-hhs/traumar/issues/58)
- Maintains reproducibility while avoiding unintended side effects in downstream
  analyses. ([#58](https://github.com/bemts-hhs/traumar/issues/58)

#### Input Validation

##### Threshold Validation

- Added validation ensuring `Threshold_1` must be strictly less than
  `Threshold_2`. ([#55](https://github.com/bemts-hhs/traumar/issues/55))
- Improved error messaging for invalid threshold combinations. ([#55](https://github.com/bemts-hhs/traumar/issues/55))

##### Divisor Validation

- Added validation requiring `Divisor1 >= 1`. ([#56](https://github.com/bemts-hhs/traumar/issues/56))
- Added validation requiring `Divisor2 >= 1`.
- Validation now matches documented argument requirements. ([#56](https://github.com/bemts-hhs/traumar/issues/56))

#### Reliability Improvements

##### Numerical Stability

- Reviewed RMM denominator calculations and added safeguards around confidence
  interval generation and clipping behavior. ([#57](https://github.com/bemts-hhs/traumar/issues/57))
- Improved handling of edge cases where confidence limits approach the
  theoretical RMM bounds of [-1, 1]. ([#57](https://github.com/bemts-hhs/traumar/issues/57)

#### Internal Refactoring

- Consolidated bootstrap-related processing to improve maintainability.
- Simplified confidence interval calculations and reporting.
- Improved consistency between `rmm()` and `rm_bin_summary()` implementations.
- Standardized confidence interval terminology throughout the package.

## Documentation

### `rmm()` and `rm_bin_summary()`
- Updated function documentation to reflect:
  - Napoli-style empirical confidence intervals
  - percentile bootstrap confidence intervals
  - configurable confidence levels
  - confidence interval half-width reporting
- Corrected documentation describing bootstrap confidence interval methodology.
- Improved descriptions of confidence limit interpretation for both empirical and bootstrap results.

## Testing and Internal Improvements

* Added tests to ensure `validate_names()` correctly rejects missing (`NA`)
  column names supplied through grouping arguments.

### `rmm()` and `rm_bin_summary()`
- Added validation tests for:
  - threshold ordering (`Threshold_1 < Threshold_2`) ([#55](https://github.com/bemts-hhs/traumar/issues/55))
  - positive divisor requirements
  - confidence interval generation ([#54](https://github.com/bemts-hhs/traumar/issues/54))
  - RNG reproducibility ([#58](https://github.com/bemts-hhs/traumar/issues/58))
  - RNG state preservation ([#58](https://github.com/bemts-hhs/traumar/issues/58))
- Updated regression tests to reflect percentile bootstrap confidence interval methodology.
- Added additional coverage around empirical and bootstrap confidence interval calculations.

* Simplified internal Git SHA extraction used in the package development environment.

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
