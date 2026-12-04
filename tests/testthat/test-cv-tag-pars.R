test_that("get_cv_pars computes u, v, D from generic conventional tag columns", {
  poly1 <- sf::st_polygon(list(matrix(
    c(-80, 20, -70, 20, -70, 30, -80, 30, -80, 20),
    ncol = 2, byrow = TRUE
  )))
  poly2 <- sf::st_polygon(list(matrix(
    c(-70, 20, -60, 20, -60, 30, -70, 30, -70, 20),
    ncol = 2, byrow = TRUE
  )))
  boxes <- sf::st_sf(
    ID = c(1, 2),
    geometry = sf::st_sfc(poly1, poly2, crs = 4326)
  )

  cv_df <- data.frame(
    start_dt = as.Date(c("2022-01-01", "2022-01-15", "2022-06-01", "2022-03-01")),
    start_lon = c(-75, -74, -65, -75),
    start_lat = c(25, 24, 25, 25),
    end_dt = as.Date(c("2022-03-02", "2022-03-20", "2022-08-01", "2022-03-10")),
    end_lon = c(-73, -72, -64, -74),
    end_lat = c(26, 25, 26, 26)
  )

  res <- get_cv_pars(
    cvtags = cv_df,
    inbox = boxes,
    rel_date = "start_dt",
    rel_lon = "start_lon",
    rel_lat = "start_lat",
    rec_date = "end_dt",
    rec_lon = "end_lon",
    rec_lat = "end_lat",
    min_dal = 30
  )

  expect_type(res, "list")
  expect_true(all(c("by_box", "by_month", "by_box_month", "records") %in% names(res)))
  # 4th row has DAL = 9 < 30 and should be filtered out
  expect_equal(nrow(res$records), 3)
  expect_equal(sort(res$by_box$box), c(1, 2))
  expect_equal(sort(res$by_month$Month), c(1, 6))
  expect_true(all(is.finite(res$records$D) & res$records$D > 0))

  cv_arr <- make_cv_par_array(res, inbox = boxes, min_D = 100)
  expect_equal(dim(cv_arr), c(2, 12, 6))
  expect_equal(dimnames(cv_arr)[[3]], c("u", "v", "D", "u.sd", "v.sd", "D.sd"))
  expect_false(any(is.na(cv_arr)))
  expect_true(all(cv_arr[, , c("u.sd", "v.sd", "D.sd")] > 0))
  expect_true(all(cv_arr[, , "D"] >= 100))
})

test_that("integrate_cv_etags gap-fills e-tag par_array with cv_pars hierarchy", {
  poly1 <- sf::st_polygon(list(matrix(
    c(-80, 20, -70, 20, -70, 30, -80, 30, -80, 20),
    ncol = 2, byrow = TRUE
  )))
  poly2 <- sf::st_polygon(list(matrix(
    c(-70, 20, -60, 20, -60, 30, -70, 30, -70, 20),
    ncol = 2, byrow = TRUE
  )))
  boxes <- sf::st_sf(
    ID = c(1, 2),
    geometry = sf::st_sfc(poly1, poly2, crs = 4326)
  )

  cv_df <- data.frame(
    rel_date = as.Date(c("2022-01-01", "2022-01-10")),
    rel_lon = c(-75, -74),
    rel_lat = c(25, 24),
    rec_date = as.Date(c("2022-03-02", "2022-03-11")),
    rec_lon = c(-73, -72),
    rec_lat = c(26, 25)
  )
  cv_pars <- get_cv_pars(cv_df, boxes, min_dal = 30)

  par_array <- array(
    NA_real_,
    dim = c(2, 12, 6),
    dimnames = list(c("1", "2"), as.character(1:12), c("u", "v", "D", "u.sd", "v.sd", "D.sd"))
  )
  # Provide e-tag value only in box 1, month 5
  par_array[1, 5, "u"] <- 12
  par_array[1, 5, "v"] <- -4
  par_array[1, 5, "D"] <- 250
  par_array[1, 5, "u.sd"] <- 0
  par_array[1, 5, "v.sd"] <- 2
  par_array[1, 5, "D.sd"] <- 50

  merged <- integrate_cv_etags(par_array, cv_pars, min_D = 100)

  expect_equal(dim(merged), dim(par_array))
  expect_equal(dimnames(merged), dimnames(par_array))
  expect_false(any(is.na(merged)))
  # Preserves existing e-tag values
  expect_equal(unname(merged[1, 5, "u"]), 12)
  expect_equal(unname(merged[1, 5, "D"]), 250)
  # Box 1 missing months use cv box 1 mean directly (daily nm/day units)
  expect_equal(unname(merged[1, 2, "u"]), cv_pars$by_box$mu[1])
  # Box 2 month 1 uses cv month 1 mean directly
  expect_equal(unname(merged[2, 1, "u"]), cv_pars$by_month$mu[1])
  # Positive SD floors and D bounds enforced
  expect_true(all(merged[, , c("u.sd", "v.sd", "D.sd")] > 0))
  expect_true(all(merged[, , "D"] >= 100 & merged[, , "D"] <= 5000))

  # Mean and weighted merging combine existing e-tag and CV values
  merged_mean <- integrate_cv_etags(par_array, cv_pars, min_D = 100, method = "mean")
  expect_equal(
    unname(merged_mean[1, 5, "u"]),
    0.5 * 12 + 0.5 * cv_pars$by_box$mu[1]
  )

  merged_wt <- integrate_cv_etags(par_array, cv_pars, min_D = 100, method = "weighted", etag_weight = 0.8)
  expect_equal(
    unname(merged_wt[1, 5, "u"]),
    0.8 * 12 + 0.2 * cv_pars$by_box$mu[1]
  )
})
