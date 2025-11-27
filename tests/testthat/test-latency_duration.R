test_that("sporulation with a constant temperature", {
  res <- latency_duration(
    temperature = rep(15, 11),
    relative_humidity = seq(0, 1, by = 0.1),
    t_min = 2,
    t_opt = 25,
    t_max = 32,
    h_max_latency_min = 0.6,
    h_min_latency_max = 0.9,
    latency_max = 10,
    latency_min = 6
  )

  expect_equal(
    round(res[[1]], 7),
    c(
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508,
      0.7404508
    )
  )

  expect_equal(
    res[[2]],
    c(10, 10, 10, 10, 10, 10, 10, 10, 10, 6, 6)
  )

  expect_equal(
    round(res[[3]], 8),
    c(
      0.07404508,
      0.07404508,
      0.07404508,
      0.07404508,
      0.07404508,
      0.07404508,
      0.07404508,
      0.07404508,
      0.07404508,
      0.12340847,
      0.12340847
    )
  )
})


test_that("sporulation with a constant temperature", {
  expect_error(
    latency_duration(
      temperature = rep(15),
      relative_humidity = seq(0, 1, by = 0.1),
      t_min = 2,
      t_opt = 25,
      t_max = 32,
      h_max_latency_min = 0.6,
      h_min_latency_max = 0.9,
      latency_max = 10,
      latency_min = 6
    )
  )
})
