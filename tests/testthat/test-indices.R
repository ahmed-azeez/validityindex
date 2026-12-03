test_that("CVI reproduces Yusoff (2019) worked example", {
  r <- cvi(cvi_example)
  expect_equal(round(r$summary$ave, 2), 0.91)
  expect_equal(round(r$summary$ua, 2), 0.83)
  expect_equal(r$cutoff, 0.78)
  expect_equal(r$items$I_CVI[2], 0.9)
  expect_equal(r$items$Decision[3], "Eliminate")
  expect_equal(r$summary$retained, 11)
})

test_that("FVI reproduces Yusoff (2019) worked example", {
  r <- fvi(fvi_example)
  expect_equal(round(r$summary$ave, 2), 0.91)
  expect_equal(round(r$summary$ua, 2), 0.83)
  expect_equal(round(r$summary$ave_by_rater, 2), 0.91)
})

test_that("modified kappa matches Polit et al. (2007) formula", {
  r <- cvi(cvi_example)
  # 9 of 10 agree: Pc = 10 * 0.5^10
  pc <- 10 * 0.5^10
  expect_equal(r$items$Kappa[2], (0.9 - pc) / (1 - pc))
  expect_equal(kappa_rating(c(0.8, 0.7, 0.5, 0.1)), c("Excellent", "Good", "Fair", "Poor"))
})

test_that("CVI cut-offs follow panel size", {
  expect_equal(cvi_cutoff(c(1, 2, 3, 5, 6, 8, 9, 20)), c(NA, .8, 1, 1, .83, .83, .78, .78))
  # 7 of 9 = 0.778 counts as 0.78
  m <- matrix(c(rep(4, 7), 1, 1), nrow = 1)
  expect_equal(cvi(m)$items$Decision, "Retain")
})

test_that("CVR critical values match Ayre & Scally (2014)", {
  cv <- cvr_critical(c(4, 5, 8, 9, 10, 11, 20, 40))
  expect_equal(cv$ne_critical, c(NA, 5, 7, 8, 9, 9, 15, 26))
  expect_equal(round(cv$cvr_critical, 3), c(NA, 1, .75, .778, .8, .636, .5, .3))
  r <- cvr(cvr_example)
  expect_equal(r$items$CVR[1:3], c(1, .8, .8))
  expect_equal(r$summary$retained, 5)
  expect_equal(r$items$Decision[8], "Eliminate")
})

test_that("input checks give clear messages", {
  bad <- cvi_example; bad$Expert_3[2] <- 5
  expect_error(cvi(bad), "whole numbers from 1 to 4")
  miss <- cvi_example; miss$Expert_1[1] <- NA
  expect_error(cvi(miss), "missing")
  expect_error(cvr(cvi_example), "1 to 3")
  # items in columns
  t_df <- as.data.frame(t(as.matrix(cvi_example[, -1])))
  names(t_df) <- cvi_example$Item
  expect_equal(round(cvi(t_df, items_in = "columns")$summary$ave, 2), 0.91)
})

test_that("files round-trip", {
  f <- tempfile(fileext = ".csv")
  write.csv(cvi_example, f, row.names = FALSE)
  expect_equal(round(cvi(f)$summary$ave, 2), 0.91)
  skip_if_not_installed("writexl")
  x <- tempfile(fileext = ".xlsx")
  validity_template(x, raters = 10, items = 12)
  expect_equal(readxl::excel_sheets(x), c("Instructions", "CVI", "FVI", "CVR"))
  expect_error(save_results(cvi(cvi_example)), "file name")
  writexl::write_xlsx(list(Instructions = data.frame(a = "x"), CVI = cvi_example,
                           FVI = fvi_example[0, ], CVR = cvr_example), x)
  all <- validity_all(x)
  expect_named(all, c("cvi", "cvr"))
  out <- tempfile(fileext = ".xlsx")
  save_results(all, out)
  expect_true(file.exists(out))
})

test_that("plots and report work", {
  for (r in list(cvi(cvi_example), fvi(fvi_example), cvr(cvr_example))) {
    for (t in c("items", "donut", "raters", "distribution")) expect_s3_class(plot(r, t), "ggplot")
    expect_type(report(r, print = FALSE), "character")
    expect_output(print(r), "Interpretation")
  }
  fs <- save_plots(cvi(cvi_example), folder = tempdir())
  expect_true(all(file.exists(fs)))
})
