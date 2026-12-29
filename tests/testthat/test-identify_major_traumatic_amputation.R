test_that("qualifying major traumatic amputations during initial encounter are identified", {
  expect_equal(
    is_major_traumatic_amputation(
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

test_that("codes with and without decimal separators evaluate identically", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "S48.011A",
        "S48011A",
        "S58.011A",
        "S58011A",
        "S78.011A",
        "S78011A",
        "S88.011A",
        "S88011A"
      )
    ),
    rep(TRUE, 8)
  )
})

test_that("matching is case insensitive", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "s48.011a",
        "s58.011a",
        "s78.011a",
        "s88.011a"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("leading and trailing whitespace is ignored", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        " S48.011A",
        "S58.011A ",
        " S78.011A ",
        "\tS88.011A\t"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("subsequent encounters are excluded", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "S48.011D",
        "S58.011D",
        "S78.011D",
        "S88.011D"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("sequela encounters are excluded", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "S48.011S",
        "S58.011S",
        "S78.011S",
        "S88.011S"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("non qualifying diagnosis code groups are excluded", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "S38.011A",
        "S68.011A",
        "S98.011A",
        "T14.8XXA"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("codes must represent both a qualifying amputation and an initial encounter", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "S48.011A", # qualifying + initial
        "S48.011D", # qualifying + subsequent
        "S48.011S", # qualifying + sequela
        "T14.8XXA" # non-qualifying + initial
      )
    ),
    c(TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("missing diagnosis codes return NA", {
  expect_equal(
    is_major_traumatic_amputation(
      c(
        "S48.011A",
        NA_character_
      )
    ),
    c(TRUE, NA)
  )
})
