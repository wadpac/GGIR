test_that("an overnight diary window applies only to its own night", {
  tz = "Pacific/Auckland"
  timestamps = seq(as.POSIXct("2024-01-02 00:00:00", tz = tz),
                   as.POSIXct("2024-01-04 04:00:00", tz = tz), by = "hour")
  local_times = format(timestamps, "%Y-%m-%d %H:%M", tz = tz)
  nonwear = as.numeric(local_times %in% c("2024-01-02 03:00", "2024-01-02 23:00",
                                        "2024-01-03 00:00", "2024-01-04 03:00"))
  metalong = data.frame(timestamp = POSIXtime2iso8601(timestamps, tz = tz))
  diary = data.frame(date = as.Date("2024-01-02"))
  diary$qwindow_values = list(c(22, 6))
  diary$qwindow_names = list(c("inbed", "outbed"))

  result = filterNonwearNight(nonwear, metalong, qwindowImp = diary, desiredtz = tz,
                              params_cleaning = list(nonwearFiltermaxHours = 3), ws2 = 3600)

  expect_equal(local_times[result$r1 == 1], c("2024-01-02 03:00", "2024-01-04 03:00"))
  expect_equal(result$nonwearEventsFiltered, 1)
})
