test_that("qualifying long bone fracture groups are identified", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201B", # humerus
        "S52.001B", # radius/ulna
        "S72.001B", # femur
        "S82.101B" # tibia/fibula
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("both B and C open fracture extensions are identified", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201B",
        "S42.201C",
        "S72.001B",
        "S72.001C"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("closed fractures are excluded", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201A",
        "S52.001A",
        "S72.001A",
        "S82.101A"
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("non qualifying fracture groups are excluded", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S32.001B", # pelvis
        "S62.001B", # hand
        "S92.001B", # foot
        "S22.001B" # rib/thorax
      )
    ),
    rep(FALSE, 4)
  )
})

test_that("codes with and without decimal separators evaluate identically", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201B",
        "S42201B",
        "S72.001C",
        "S72001C"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("matching is case insensitive", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "s42.201b",
        "s52.001c",
        "s72.001b",
        "s82.101c"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("leading and trailing whitespace is ignored", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        " S42.201B",
        "S52.001B ",
        " S72.001C ",
        "\tS82.101C\t"
      )
    ),
    rep(TRUE, 4)
  )
})

test_that("codes must represent both a qualifying fracture and an open fracture", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201B", # qualifying + open
        "S42.201A", # qualifying + closed
        "S32.001B", # open + non qualifying
        "S32.001A" # neither
      )
    ),
    c(TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("missing diagnosis codes return NA", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201B",
        NA_character_
      )
    ),
    c(TRUE, NA)
  )
})

test_that("long bone fracture range boundaries are handled correctly", {
  expect_equal(
    is_open_long_bone_fracture(
      c(
        "S42.201B", # included
        "S42.401B", # included
        "S42.501B", # excluded

        "S72.401B", # included
        "S72.501B", # excluded

        "S72.801B", # included
        "S72.901B", # included

        "S82.601B", # included
        "S82.701B", # excluded
        "S82.901B" # included
      )
    ),
    c(
      TRUE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      TRUE,
      TRUE,
      FALSE,
      TRUE
    )
  )
})
