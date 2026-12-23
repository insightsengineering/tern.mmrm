# h_get_covariate_parts ----

test_that("h_get_covariate_parts works as expected", {
  expect_null(h_get_covariate_parts(NULL))
  expect_identical(h_get_covariate_parts("bla"), "bla")
  expect_identical(h_get_covariate_parts("bla:FOO"), c("bla", "FOO"))
  expect_identical(h_get_covariate_parts(c("bla:FOO", "X")), c("bla", "FOO", "X"))
  expect_identical(h_get_covariate_parts(c("bla*FOO", "X")), c("bla", "FOO", "X"))
})

test_that("h_get_covariate_parts works with spaces in interactions and formula expressions", {
  expect_null(h_get_covariate_parts(character(0)))
  expect_identical(h_get_covariate_parts(""), character(0))
  expect_identical(h_get_covariate_parts("   "), character(0))
  expect_identical(h_get_covariate_parts(c("SEX", "  ")), "SEX")
  expect_identical(h_get_covariate_parts("bla : FOO"), c("bla", "FOO"))
  expect_identical(h_get_covariate_parts(c("bla : FOO", "X")), c("bla", "FOO", "X"))
  expect_identical(h_get_covariate_parts(c("bla * FOO", "X")), c("bla", "FOO", "X"))
  expect_identical(h_get_covariate_parts(c("bla * FOO", "bla:BAR")), c("bla", "FOO", "BAR"))
  expect_identical(h_get_covariate_parts("log(FEV1_BL)"), "FEV1_BL")
  expect_error(h_get_covariate_parts(NA_character_))
  expect_error(h_get_covariate_parts(c("SEX", NA_character_)))
})
