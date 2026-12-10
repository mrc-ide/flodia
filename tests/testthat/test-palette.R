# tests to ensure palettes working and fail correctly

test_that("light_palette() and mid_palette() return expected colours for valid names and indices", {
  # Single valid colour names
  expect_type(light_palette("rd"), "character")
  expect_length(light_palette("rd"), 1L)
  expect_match(light_palette("rd"), "^#[0-9A-Fa-f]{6,8}$")

  expect_type(mid_palette("gybr"), "character")
  expect_length(mid_palette("gybr"), 1L)
  expect_match(mid_palette("gybr"), "^#[0-9A-Fa-f]{6,8}$")

  # Multiple valid colour names
  multi_light <- light_palette(c("rd", "bu", "gybr"))
  expect_length(multi_light, 3L)
  expect_named(multi_light, c("rd", "bu", "gybr"))

  multi_mid <- mid_palette(c("rd", "bu", "gybr"))
  expect_length(multi_mid, 3L)
  expect_named(multi_mid, c("rd", "bu", "gybr"))

  # Valid integer indices (boundary and middle)
  expect_length(light_palette(1L), 1L)
  expect_length(light_palette(15L), 1L)
  expect_length(light_palette(c(1L, 8L, 15L)), 3L)

  expect_length(mid_palette(1L), 1L)
  expect_length(mid_palette(15L), 1L)
  expect_length(mid_palette(c(1L, 8L, 15L)), 3L)

  # All 15 named keys are present and match between light and mid
  expected_keys <- c(
    "rd", "rdor", "or", "oryl", "yl", "ylgn", "gn", "gnbu",
    "bu", "bupu", "pu", "pugy", "gy", "gybr", "br"
  )
  expect_named(light_palette(expected_keys), expected_keys)
  expect_named(mid_palette(expected_keys), expected_keys)
  expect_false(anyNA(light_palette(expected_keys)))
  expect_false(anyNA(mid_palette(expected_keys)))
})

test_that("check_palette_args() accepts valid inputs and rejects invalid ones", {
  sample_palette <- c(a = "#112233", b = "#445566", c = "#778899")

  expect_true(check_palette_args(sample_palette, "a"))
  expect_true(check_palette_args(sample_palette, c("a", "c")))
  expect_true(check_palette_args(sample_palette, 1L))
  expect_true(check_palette_args(sample_palette, 1:3))

  # Unknown character name
  expect_error(
    check_palette_args(sample_palette, "unknown"),
    "Unknown colour name"
  )
  expect_error(
    check_palette_args(sample_palette, c("a", "bad")),
    "Unknown colour name"
  )

  # Out-of-range or NA numeric index
  expect_error(
    check_palette_args(sample_palette, 0L),
    "Colour index must be between"
  )
  expect_error(
    check_palette_args(sample_palette, 4L),
    "Colour index must be between"
  )
  expect_error(
    check_palette_args(sample_palette, NA_integer_),
    "Colour index must be between"
  )

  # Unsupported input types
  expect_error(check_palette_args(sample_palette, TRUE))
  expect_error(check_palette_args(sample_palette, list("a")))
})

test_that("light_palette() and mid_palette() error on invalid col arguments", {
  expect_error(light_palette("not_a_colour"))
  expect_error(mid_palette("not_a_colour"))

  expect_error(light_palette(0L))
  expect_error(light_palette(16L))
  expect_error(mid_palette(0L))
  expect_error(mid_palette(16L))

  expect_error(light_palette(NULL))
  expect_error(mid_palette(NULL))
})