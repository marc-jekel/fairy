same_model <- function(a, b) fairy_nested(a, b) && fairy_nested(b, a)
m3 <- function() fairy_h("p1 > p2; p2 > p3", n_p = 3)

test_that("with every probability in every lab it reproduces fairy_replicate", {
  m <- m3()
  for (ty in c("joint", "identical", "substitutable")) {
    a <- fairy_replicate_labs(m, 2, ty)
    b <- fairy_replicate(m, r = 2, type = ty)
    expect_equal(colnames(a), colnames(b))
    expect_true(same_model(a, b), info = ty)
  }
})

test_that("items: the same number of items for all probabilities is replication across labs", {
  m <- m3()
  for (ty in c("identical", "substitutable", "average"))
    expect_true(same_model(fairy_replicate_items(m, 2, ty), fairy_replicate_labs(m, 2, ty)), info = ty)
})

test_that("items can differ in number; names are item by item", {
  h <- fairy_replicate_items("p1 > p2 > p3", items = c(2, 1, 2), type = "substitutable", n_p = 3)
  b <- colnames(fairy_h("p1 > p2 > p3", n_p = 3))[-(1:2)]
  expect_equal(colnames(h)[-(1:2)], paste0(b[c(1, 2, 3, 1, 3)], "^(", c(1, 1, 1, 2, 2), ")"))
  expect_error(fairy_replicate_items("p1 > p2", items = c(2, 3, 1), n_p = 2), "one per probability")
  expect_error(fairy_replicate_items("p1 > p2", items = 0, n_p = 2), "positive whole")
})

test_that("average is implied by substitutable and implies nothing about single items", {
  m <- m3()
  avg  <- fairy_replicate_items(m, 2, "average")
  subs <- fairy_replicate_items(m, 2, "substitutable")
  expect_true(fairy_nested(subs, avg))
  expect_false(fairy_nested(avg, subs))
  expect_true(same_model(fairy_intersect(avg, subs), subs))
  expect_true(same_model(fairy_mixture(avg, subs), avg))
  expect_error(fairy_intersect(avg, fairy_replicate_items(m, 3, "average")), "same space")
})

test_that("identical: exact has volume zero, a tolerance gives room", {
  m <- m3()
  ex  <- fairy_replicate_items(m, 2, "identical")
  tol <- fairy_replicate_items(m, 2, "identical", approx_tol = 0.1)
  expect_equal(sum(ex[, 1] == "1"), 3)
  expect_true(fairy_nested(ex, tol))
  expect_false(fairy_nested(tol, ex))
})

test_that("all_cells adds free parameters and leaves the volume unchanged", {
  m <- m3()
  present <- rbind(c(TRUE, TRUE, TRUE), c(TRUE, FALSE, TRUE))
  for (ty in c("joint", "substitutable", "average")) {
    a <- fairy_replicate_labs(m, present, ty)
    b <- fairy_replicate_labs(m, present, ty, all_cells = TRUE)
    expect_equal(ncol(a) - 2L, 5L); expect_equal(ncol(b) - 2L, 6L)
    expect_equal(unclass(fairy_volume(b, method = "exact"))[[1]], unclass(fairy_volume(a, method = "exact"))[[1]], info = ty)
  }
})
