test_that("open long bone fractures qualify", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "S42.201B",
        "S52.001C",
        "S72.001B",
        "S82.101C"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("major traumatic amputations qualify", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "S48.011A",
        "S58.011A",
        "S78.011A",
        "S88.011A"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("non qualifying diagnosis codes are excluded", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "S32.001A",
        "S22.001A",
        "T14.8XXA",
        "Z79.01"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("mixed qualifying and non qualifying diagnosis codes are handled correctly", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "S42.201B", # open long bone fracture
        "S48.011A", # major traumatic amputation
        "S42.201A", # long bone fracture but not open
        "S48.011D", # amputation but not initial encounter
        "S32.001A" # non qualifying
      )
    ),
    c(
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
    is_seqic_14_qualifying_injury_icd(
      c(
        "S42.201B",
        "S42201B",
        "S48.011A",
        "S48011A"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("matching is case insensitive", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "s42.201b",
        "s48.011a"
      )
    ),
    c(TRUE, TRUE)
  )
})

test_that("leading and trailing whitespace is ignored", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        " S42.201B ",
        " S48.011A "
      )
    ),
    c(TRUE, TRUE)
  )
})

test_that("missing diagnosis codes return NA", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "S42.201B",
        NA_character_
      )
    ),
    c(
      TRUE,
      NA
    )
  )
})

test_that("either qualifying injury pathway is sufficient", {
  expect_equal(
    is_seqic_14_qualifying_injury_icd(
      c(
        "S42.201B", # fracture pathway
        "S48.011A", # amputation pathway
        "S42.201A", # neither
        "S48.011D" # neither
      )
    ),
    c(
      TRUE,
      TRUE,
      FALSE,
      FALSE
    )
  )
})
