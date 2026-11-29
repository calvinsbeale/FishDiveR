test_that("sunlight_times() gives sunrise, sunset and twilight on each local date", {
  # Greenwich on the June solstice, 2000
  sun <- sunlight_times(as.Date("2000-06-21"), lat = 51.48, lon = 0, events = c("sunrise", "sunset", "dawn", "night"))
  expect_equal(format(sun$sunrise, "%H:%M:%S"), "03:44:07")
  expect_equal(format(sun$sunset, "%H:%M:%S"), "20:22:10")
  expect_true(sun$dawn < sun$sunrise)
  # The sun doesn't get 18 degrees below the horizon, so there is no night
  expect_true(is.na(sun$night))

  # Times are in the time zone given, and each is the event within that local
  # date: Greenwich's sunset on the evening of 20 June is early on 21 June in
  # Tokyo
  tokyo <- sunlight_times(as.Date("2000-06-21"), lat = 51.48, lon = 0, tz = "Asia/Tokyo")
  expect_equal(attr(tokyo$sunrise, "tzone"), "Asia/Tokyo")
  expect_equal(format(tokyo$sunrise, "%Y-%m-%d %H:%M:%S"), "2000-06-21 12:44:07")
  expect_equal(format(tokyo$sunset, "%Y-%m-%d %H:%M:%S"), "2000-06-21 05:21:58")

  # No sunset in the Arctic summer
  expect_true(is.na(sunlight_times(as.Date("2000-06-21"), lat = 78, lon = 15)$sunset))
})

test_that("sunlight_times() matches the suncalc package", {
  skip_if_not_installed("suncalc")
  skip_on_cran()
  events <- c("sunrise", "sunset", "dawn", "dusk", "nauticalDawn", "nauticalDusk", "nightEnd", "night")
  set.seed(5)
  grid <- data.frame(
    date = rep(seq(as.Date("2016-01-01"), as.Date("2016-12-31"), by = "day"), 6),
    lat = rep(c(-60, -35, -2, 20, 45, 68), each = 366),
    lon = rep(c(-150, -70, 0, 40, 115, 170), each = 366)
  )
  for (tz in c("UTC", "America/Toronto", "Australia/Perth")) {
    old <- suncalc::getSunlightTimes(data = grid, tz = tz, keep = events)
    new <- sunlight_times(grid$date, grid$lat, grid$lon, tz = tz, events = events)
    for (e in events) expect_identical(as.numeric(new[[e]]), as.numeric(old[[e]]))
  }
})
