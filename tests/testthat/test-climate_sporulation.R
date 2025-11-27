test_that("sporulation with a constant humidity", {
  expect_equal(
    climate_sporulation(
      temperature = seq(0, 35, by = 1),
      relative_humidity_duration = rep(10, 36),
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      c = 4
    ),
    c(
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.07314006,
      0.14628012,
      0.21942017,
      0.29256023,
      0.36570029,
      0.43884035,
      0.51198040,
      0.58512046,
      0.65826052,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.73140058,
      0.58512046,
      0.43884035,
      0.29256023,
      0.14628012,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000
    )
  )
})


test_that("sporulation with a constant temperature", {
  expect_error(
    climate_sporulation(
      temperature = 10,
      relative_humidity_duration = 1:36,
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      c = 4
    )
  )
})

test_that("sporulation with a variable humidity", {
  expect_equal(
    climate_sporulation(
      temperature = seq(0, 35, by = 1),
      relative_humidity_duration = 1:36,
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      c = 4
    ),
    c(
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.03717129,
      0.10221457,
      0.18963617,
      0.29256023,
      0.40459741,
      0.52071318,
      0.63743995,
      0.75271540,
      0.86555832,
      0.97571907,
      0.98488963,
      0.99077000,
      0.99446217,
      0.99673447,
      0.99810643,
      0.99891970,
      0.99939335,
      0.99966454,
      0.99981726,
      0.99990190,
      0.79995847,
      0.59998374,
      0.39999442,
      0.19999858,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000,
      0.00000000
    )
  )
})

test_that("sporulation with a unconsistent humidity/temperature length", {
  expect_error(
    climate_sporulation(
      temperature = seq(0, 35, by = 1),
      relative_humidity_duration = c(10, 20),
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      c = 4
    )
  )
})

test_that("sporulation with a unconsistent temperature/humidity length", {
  expect_error(
    climate_sporulation(
      temperature = c(10, 20),
      relative_humidity_duration = seq(0, 35, by = 1),
      t_min = 5,
      t_opt_min = 15,
      t_opt_max = 25,
      t_max = 30,
      a = 0.2,
      b = 1.5,
      c = 4
    )
  )
})
