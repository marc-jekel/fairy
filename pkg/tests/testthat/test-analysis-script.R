test_that("the RStudio folder step of the analysis script can be switched off", {
  s <- strsplit(fairy_multinomineq_script(), "\n", fixed = TRUE)[[1]]
  out <- fairy:::mn_stay_here(s)
  expect_equal(sum(out != s), 1)                       # fails if the script text changes and the switch no longer applies
  expect_silent(parse(text = out))
})
