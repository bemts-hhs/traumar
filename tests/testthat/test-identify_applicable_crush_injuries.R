test_that("qualifying crush injury AIS15 codes are identified", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        "713001.3",
        "713002.4",
        "713003.5",
        "813001.6",
        "813002.3",
        "813003.4"
      )
    ),
    rep(TRUE, 6)
  )
})

test_that("non-qualifying AIS15 code groups are excluded", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        "713004.3",
        "813004.3",
        "712001.3",
        "814001.3"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("only severity values 3 through 6 qualify", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        "713001.1",
        "713001.2",
        "713001.3",
        "713001.4",
        "713001.5",
        "713001.6",
        "713001.7",
        "713001.8",
        "713001.9"
      )
    ),
    c(
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE
    )
  )
})

test_that("codes with and without decimal separators evaluate identically", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        "713001.3",
        "7130013",
        "813003.6",
        "8130036"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("leading and trailing whitespace is ignored", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        " 713001.3",
        "713001.3 ",
        " 813003.6 "
      )
    ),
    rep(TRUE, 3)
  )
})

test_that("partial and embedded matches are excluded", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        "x713001.3",
        "713001.3x",
        "1713001.3",
        "713001.33"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("missing AIS15 codes return NA", {
  expect_equal(
    is_seqic_14_qualifying_injury_ais(
      c(
        "713001.3",
        NA_character_
      )
    ),
    c(TRUE, NA)
  )
})
