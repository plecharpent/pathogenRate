test_that("infection with a constant humidity", {
  expect_equal(
    climate_infection(
      temperature = seq(0, 35, by = 1),
      relative_humidity_duration = rep(10, 36),
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      y_max = 1
    ),
    c(
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.09408943,
      0.18817885,
      0.28226828,
      0.37635770,
      0.47044713,
      0.56453655,
      0.65862598,
      0.75271540,
      0.84680483,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.94089425,
      0.75271540,
      0.56453655,
      0.37635770,
      0.18817885,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000
    )
  )
})

# NOT COVERED BY TESTS, must fail
# test_that("infection with a constant temperature", {
#   expect_error(
#     climate_infection(
#       t_min = 5,
#       t_opt_min = 15,
#       t_opt_max = 25,
#       t_max = 30,
#       a = 0.2,
#       b = 1.5,
#       y_max = 1,
#       temperature = 10,
#       relative_humidity_duration = 1:36
#     ))
# })

test_that("infection with a variable humidity", {
  expect_equal(
    climate_infection(
      temperature = seq(0, 35, by = 1),
      relative_humidity_duration = 1:36,
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      y_max = 1
    ),
    c(
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.08091948,
      0.17357106,
      0.27318855,
      0.37635770,
      0.48086573,
      0.58543144,
      0.68942274,
      0.79261600,
      0.89501595,
      0.99673447,
      0.99810643,
      0.99891970,
      0.99939335,
      0.99966454,
      0.99981726,
      0.99990190,
      0.99994808,
      0.99997291,
      0.99998605,
      0.99999292,
      0.79999716,
      0.59999895,
      0.39999966,
      0.19999992,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000
    )
  )
})

test_that("infection with a unconsistent humidity/temperature length", {
  expect_error(
    climate_infection(
      temperature = seq(0, 35, by = 1),
      relative_humidity_duration = c(10, 20),
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      y_max = 1
    )
  )
})

test_that("infection with a unconsistent temperature/humidity length", {
  expect_error(
    climate_infection(
      temperature = c(10, 20),
      relative_humidity_duration = seq(0, 35, by = 1),
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      y_max = 1
    )
  )
})
