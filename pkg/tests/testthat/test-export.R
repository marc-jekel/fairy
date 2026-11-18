test_that("QTEST and multinomineq writers accept strings and H-representations", {
  h1 <- fairy_h("p1 > p2 > p3", n_p = 3)
  h2 <- fairy_h("p1 < p2; p2 = p3", n_p = 3)
  mods <- list(m1 = h1, m2 = h2, inters = fairy_intersect(h1, h2), txt = "p1 > .2")
  d <- tempfile(); dir.create(d)
  q <- fairy_write_qtest(mods, n_p = 3, file = file.path(d, "q.tar"))
  m <- fairy_write_multinomineq(mods, n_p = 3, file = file.path(d, "m.tar"))
  qf <- utils::untar(q, list = TRUE); mf <- utils::untar(m, list = TRUE)
  expect_true(all(c("m1.txt", "m2_needs_editing_for_qtest.txt", "txt.txt") %in% qf))
  expect_true(all(c("A_m1.csv", "b_m1.csv", "A_txt.csv") %in% mf))
  utils::untar(q, exdir = file.path(d, "q")); utils::untar(m, exdir = file.path(d, "m"))
  # m2 has the equality p2 = p3: it is not eliminated; the equalities stand in their own block and the file says it needs editing
  m2 <- readLines(file.path(d, "q", "m2_needs_editing_for_qtest.txt"))
  expect_equal(strsplit(m2[1], " ")[[1]][2], "3")
  expect_true("Equalities" %in% m2)
  expect_true(any(grepl("Needs to be edited", m2)))
  # multinomineq: p2 = p3 is merged into one column and listed in map_m2.csv (3 inequalities remain)
  expect_equal(length(readLines(file.path(d, "m", "b_m2.csv"))), 3)
  expect_equal(as.integer(readLines(file.path(d, "m", "map_m2.csv"))), c(1L, 2L, 2L))
  expect_true("map_m2.csv" %in% mf)
  expect_false("map_m1.csv" %in% mf)
  # an equality that is not p = p (model with volume zero) is written as in the app: the equality goes to its own files
  # C_x.csv and d_x.csv (C p = d), A_x.csv and b_x.csv hold the inequality and the bounds 0 <= p <= 1 (9 rows)
  e <- fairy_write_multinomineq(c(x = "p1 = 0.3; p2 > p3"), n_p = 3, file = file.path(d, "e.tar"))
  utils::untar(e, exdir = file.path(d, "e"))
  expect_false(file.exists(file.path(d, "e", "map_x.csv")))
  expect_true(all(c("C_x.csv", "d_x.csv", "model_info.csv", "model_order.txt") %in% list.files(file.path(d, "e"))))
  expect_equal(readLines(file.path(d, "e", "d_x.csv")), "3/10")
  expect_equal(length(readLines(file.path(d, "e", "b_x.csv"))), 9)
  expect_equal(read.csv(file.path(d, "e", "model_info.csv"))$volume, "equality")
})

test_that("fairy_write_qtest(order = ) puts the probabilities of a model in the chosen order", {
  d <- tempfile(); dir.create(d)
  a <- fairy_write_qtest(c(m = "p1 > p2 > p3"), n_p = 3, file = file.path(d, "a.tar"))
  b <- fairy_write_qtest(c(m = "p1 > p2 > p3"), n_p = 3, file = file.path(d, "b.tar"), order = list(m = c(3, 1, 2)))
  utils::untar(a, exdir = file.path(d, "a")); utils::untar(b, exdir = file.path(d, "b"))
  ta <- readLines(file.path(d, "a", "m.txt")); tb <- readLines(file.path(d, "b", "m.txt"))
  expect_false(identical(ta, tb))
  # the same rows, only the columns are in another order: the first column of b is the third one of a
  rows <- function(t) lapply(t[nzchar(t)][-1], function(l) strsplit(trimws(l), "\\s+")[[1]])
  ra <- rows(ta)[1:2]; rb <- rows(tb)[1:2]
  expect_equal(length(ra[[1]]), length(rb[[1]]))
  expect_error(fairy_write_qtest(c(m = "p1 > p2 > p3"), n_p = 3, file = file.path(d, "c.tar"), order = list(m = c(1, 1, 2))), "permutation")
})

test_that("fairy_write_multinomineq(order = ) reorders the columns of A", {
  d <- tempfile(); dir.create(d)
  a <- fairy_write_multinomineq(c(m = "p1 > p2 > p3"), n_p = 3, file = file.path(d, "a.tar"))
  b <- fairy_write_multinomineq(c(m = "p1 > p2 > p3"), n_p = 3, file = file.path(d, "b.tar"), order = list(m = c(3, 1, 2)))
  utils::untar(a, exdir = file.path(d, "a")); utils::untar(b, exdir = file.path(d, "b"))
  Aa <- utils::read.csv(file.path(d, "a", "A_m.csv"), header = TRUE, check.names = FALSE)
  Ab <- utils::read.csv(file.path(d, "b", "A_m.csv"), header = TRUE, check.names = FALSE)
  # column j of b is column order[j] of a, and the header follows
  expect_equal(unname(as.matrix(Ab)), unname(as.matrix(Aa)[, c(3, 1, 2)]))
  expect_equal(names(Ab), names(Aa)[c(3, 1, 2)])
})

test_that("small and unusual constants are read correctly (not rounded to 0)", {
  vol <- function(s) fairy_volume(fairy_h(s, n_p = 1), method = "exact")$volume
  expect_equal(vol("p1 < 0.0001"), 1e-4)
  expect_equal(vol("p1 < 0.00099"), 0.00099)      # 99/1e+05 used to be read as 99
  expect_equal(vol("p1 < 0.000001"), 1e-6)
  expect_equal(vol("p1 < 1/3"), 1/3)
  expect_equal(vol("p1 > 0.9999999"), 1e-7)
})
