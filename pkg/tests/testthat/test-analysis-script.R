test_that("the RStudio folder step of the analysis script can be switched off", {
  s <- strsplit(fairy_multinomineq_script(), "\n", fixed = TRUE)[[1]]
  out <- fairy:::mn_stay_here(s)
  expect_equal(sum(out != s), 1)                       # fails if the script text changes and the switch no longer applies
  expect_silent(parse(text = out))
})

test_that("a Bayes factor of exactly 0 can be computed stepwise", {
  expect_true(any(grepl("^step_zero <- FALSE", strsplit(fairy_multinomineq_script(), "\n", fixed = TRUE)[[1]])))
  s <- fairy_multinomineq_script(step_zero = TRUE, step_samples = 2000, step_min = 20, step_burnin = 10)
  for (x in c("step_zero <- TRUE", "M_step <- 2000", "cmin_step <- 20", "burnin_step <- 10")) expect_true(grepl(x, s, fixed = TRUE))
  skip_if_not_installed("multinomineq"); skip_if_not_installed("coda")
  dat <- data.frame(probability = paste0("p", 1:3), n = 40, frequency = c(8, 20, 32))        # far from p1 > p2 > p3
  run <- function(...) fairy_analyze_multinomineq(list(H = "p1 > p2 > p3"), n_p = 3, data = dat, settings = list(bf_samples = 200, seed = 1, ...))$results
  plain <- run(); step <- run(step_zero = TRUE, step_samples = 20000, step_min = 50)
  expect_equal(plain$bf_0u, 0)
  expect_gt(step$bf_0u, 0)
  expect_lt(step$bf_0u, plain$bf_0u_ci95 + 1e-3)
  expect_match(step$note, "stepwise")
})
