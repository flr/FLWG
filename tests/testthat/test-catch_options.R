# test-catch_options.R
# The labels and flextable build need no FLR objects, only a hand-built table.

make_tab <- function() {
  tab <- data.table(
    basis=c("advice", "F0", "Bpa"),
    label=c("MSY approach", "F = 0", "SSB (2025) = B~pa~"),
    catch=c(3675.4, 0, 1200.2),
    landings=c(3000.1, 0, 1000.4),
    discards=c(675.3, 0, 199.8),
    F=c(0.2345, 0, 0.0987),
    Fwanted=c(0.2, 0, 0.09),
    Funwanted=c(0.03, 0, 0.01),
    SSB=c(12345.6, 14000.2, 13000.9),
    ssbchange=c(-0.001, 5.5, 2.25),
    tacchange=c(0, -100, -67.35),
    advicechange=c(0, -100, -67.35))
  setattr(tab, "meta", list(fy="2024", sy="2025", ages=2:6,
    discards.ages=1:3, advice=3675, tac=3675))
  tab
}

test_that("catch_options rejects runs without an advice run", {
  expect_error(catch_options(list(F0=1), advice=3675, ages=2:6,
    discards.ages=1:3), "advice")
})

test_that("catch_options_label uses defaults, adds and substitutes by name", {
  lab <- catch_options_label(c("Bpa", "extra", "other"),
    labels=c(extra="Scenario X"), sy="2025", iy="2023")
  expect_equal(lab, c("SSB (2025) = B~pa~", "Scenario X", "other"))

  expect_equal(catch_options_label("advice", labels=c(advice="Mine"),
    sy="2025", iy="2023"), "Mine")
})

test_that("flex_catch_options fills tokens and uses the age range", {
  skip_if_not_installed("ftExtra")
  ft <- flex_catch_options(make_tab(), format_catch_options())
  expect_equal(names(ft$body$dataset)[5], "F~total~ (ages 2-6) (2024)")
  expect_equal(names(ft$body$dataset)[7], "F~projected\\ discards~ (ages 1-3) (2024)")
  expect_equal(ft$body$dataset$Basis[2], "MSY approach")
  expect_equal(ft$body$dataset$Basis[5], "SSB (2025) = B~pa~")
})

test_that("no negative zero in percentages", {
  skip_if_not_installed("ftExtra")
  ft <- flex_catch_options(make_tab(), format_catch_options())
  expect_false(any(grepl("-0.00", unlist(ft$body$dataset), fixed=TRUE)))
  expect_equal(ft$body$dataset[[9]][2], "0.00")
})

test_that("flex_catch_options needs catch_options output", {
  expect_error(flex_catch_options(data.table(basis="a"),
    format_catch_options()), "catch_options")
})

test_that("flextable has one extra row per section and no default footnotes", {
  skip_if_not_installed("ftExtra")
  fmt <- format_catch_options()
  ft <- flex_catch_options(make_tab(), fmt)
  expect_s3_class(ft, "flextable")
  expect_equal(nrow(ft$body$dataset), 3 + length(fmt$sections))
  expect_length(fmt$footnotes, 0)
})
