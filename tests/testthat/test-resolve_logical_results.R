test_that("resolve_logical_results applies the evidence hierarchy", {
  x <-
    data.frame(
      result_1 = c(
        TRUE,
        TRUE,
        TRUE,
        FALSE,
        FALSE,
        NA
      ),
      result_2 = c(
        TRUE,
        FALSE,
        NA,
        FALSE,
        NA,
        NA
      )
    )

  expect_equal(
    resolve_logical_results(x),
    c(
      TRUE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      NA
    )
  )
})

test_that("resolve_logical_results accepts one logical field", {
  x <-
    data.frame(
      result = c(TRUE, FALSE, NA)
    )

  expect_equal(
    resolve_logical_results(x),
    c(TRUE, FALSE, NA)
  )
})

test_that("resolve_logical_results rejects nonlogical fields", {
  x <-
    data.frame(
      result_1 = c(TRUE, FALSE),
      result_2 = c("TRUE", "FALSE")
    )

  expect_error(
    resolve_logical_results(x),
    "must contain only logical columns"
  )
})

test_that("resolve_logical_results rejects input without fields", {
  x <-
    data.frame(
      row.names = seq_len(3)
    )

  expect_error(
    resolve_logical_results(x),
    "must contain at least one logical column"
  )
})

test_that("resolve_logical_results rejects input without fields", {
  x <-
    data.frame(
      row.names = seq_len(3)
    )

  expect_error(
    resolve_logical_results(x),
    "must contain at least one logical column"
  )
})

test_that("ICD and AIS pathways resolve independently before combination", {
  injury_results <-
    data.frame(
      qualifying_icd_injury = c(
        TRUE,
        FALSE,
        NA,
        FALSE,
        NA
      ),
      qualifying_ais_injury = c(
        NA,
        NA,
        TRUE,
        FALSE,
        NA
      )
    )

  expect_equal(
    resolve_logical_results(injury_results),
    c(
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      NA
    )
  )
})
