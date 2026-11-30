# Offline tests of the translation of plain census years to dataset identifiers

test_that("translate_dataset() maps all census years to dataset identifiers", {
  expect_equal(translate_dataset("1981"), "CA1981")
  expect_equal(translate_dataset("1986"), "CA1986")
  expect_equal(translate_dataset("1991"), "CA1991")
  expect_equal(translate_dataset("1996"), "CA1996")
  expect_equal(translate_dataset("2001"), "CA01")
  expect_equal(translate_dataset("2021"), "CA21")
  expect_equal(translate_dataset("2026"), "CA26")
  expect_equal(translate_dataset(2016), "CA16")
})

test_that("translate_dataset() leaves other identifiers unchanged, including their case", {
  expect_equal(translate_dataset("CA16"), "CA16")
  expect_equal(translate_dataset("CA16xSD"), "CA16xSD")
  expect_equal(translate_dataset("CA16x"), "CA16x")
  expect_equal(translate_dataset("TX2018"), "TX2018")
  expect_equal(translate_dataset("2018"), "2018")
})

test_that("translate_dataset() is vectorized and returns an unnamed character vector", {
  expect_identical(translate_dataset(c("1991", "CA16xSD", "2021")), c("CA1991", "CA16xSD", "CA21"))
  expect_identical(translate_dataset(character(0)), character(0))
})
