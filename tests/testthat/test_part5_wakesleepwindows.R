test_that("Part 5 keeps the in-recording portion of a sleep period at the recording boundaries", {
  start = as.POSIXct("2024-01-01 23:00:00", tz = "UTC")
  time = start + (0:14) * 1800
  ts = data.frame(time = POSIXtime2iso8601(time, tz = "UTC"), nonwear = 0, diur = 0)
  missing_sleep = data.frame(calendar_date = "01/01/2024", night = 1,
                             sleeponset = NA_real_, wakeup = NA_real_,
                             sleeponset_ts = "", wakeup_ts = "", daysleeper = 0)

  windows = g.part5.wakesleepwindows(ts, missing_sleep, "UTC", nightsi = 3,
                                     sleeplog = NULL, epochSize = 1800, ID = "P01",
                                     Nepochsinhour = 2)
  expect_equal(windows$diur, rep(1, length(time)))
})

test_that("Part 5 uses the matching diary night when non-wear is high", {
  time = as.POSIXct("2024-01-01 23:00:00", tz = "UTC") + (0:18) * 1800
  ts = data.frame(time = time, nonwear = 1, diur = 0)
  part4 = data.frame(calendar_date = "01/01/2024", night = 1,
                     sleeponset = 24.5, wakeup = 30,
                     sleeponset_ts = "00:30:01", wakeup_ts = "06:00:00", daysleeper = 0)
  diary = data.frame(ID = c("P02", "P01"), night = 1,
                     sleeponset = c("02:00:00", "22:00:00"),
                     sleepwake = c("04:00:00", "09:00:00"))

  expect_warning(windows <- g.part5.wakesleepwindows(ts, part4, "UTC", nightsi = 3,
                                                     sleeplog = diary, epochSize = 1800,
                                                     ID = "P01", Nepochsinhour = 2),
                 "Impossible index for first night")
  expect_equal(windows$diur, rep(1, length(time)))

  ts$nonwear = 0
  windows = g.part5.wakesleepwindows(ts, part4, "UTC", nightsi = 3,
                                     sleeplog = diary, epochSize = 1800, ID = "P01",
                                     Nepochsinhour = 2)
  expect_identical(which(windows$diur == 1), which(time >= time[4] & time < time[15]))
})
