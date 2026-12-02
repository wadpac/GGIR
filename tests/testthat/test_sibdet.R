test_that("Part 3 preserves external sleep labels from numeric and character inputs", {
  start = as.POSIXct("2024-01-01 03:00:00", tz = "UTC")
  timestamps = start + (0:2879) * 60
  hour = as.integer(format(timestamps, "%H", tz = "UTC"))
  asleep = hour >= 23 | hour < 7
  epochs = data.frame(timestamp = format(timestamps, "%Y-%m-%dT%H:%M:%S%z", tz = "UTC"),
                      ExtAct = ifelse(asleep, 0, 0.1), anglez = ifelse(asleep, 0, 35))
  params = load_params("sleep")$params_sleep
  params$HASIB.algo = "data"
  for (metric in c("ExtSleep", "wake_sleep")) {
    numeric_sleep = metric == "ExtSleep"
    epochs[[metric]] = if (numeric_sleep) as.integer(asleep) else ifelse(asleep, "Sleep", "Wake")
    M = list(metashort = epochs, windowsizes = c(60, 900, 900))
    IMP = list(metashort = epochs, rout = matrix(0, nrow = 192, ncol = 5))
    myfun = list(colnames = c("ExtAct", metric),
                 outputtype = c("numeric", if (numeric_sleep) "numeric" else "character"))

    result = g.sib.det(M, IMP, I = list(monn = 1), desiredtz = "UTC",
                       myfun = myfun, params_sleep = params)

    expect_false(result$detection.failed)
    expect_equal(result$output$sleep, as.numeric(asleep))
    expect_true(any(result$output$night > 0))
    expect_true(all(result$output$invalid == 0))
  }
})

test_that("Part 3 extends the search window for sleep that continues past noon", {
  start = as.POSIXct("2024-01-01 12:00:00", tz = "UTC")
  timestamps = start + (0:(3 * 1440 - 1)) * 60
  hour = as.integer(format(timestamps, "%H", tz = "UTC"))
  asleep = hour >= 8 & hour < 15
  epochs = data.frame(timestamp = POSIXtime2iso8601(timestamps, tz = "UTC"),
                      ENMO = ifelse(asleep, 0.005, 0.1),
                      anglez = ifelse(asleep, 0, 30 * sin(seq_along(hour) / 3)))
  M = list(metashort = epochs, windowsizes = c(60, 900, 900))
  IMP = list(metashort = epochs, rout = matrix(0, nrow = 3 * 96, ncol = 5))
  params = load_params("sleep")$params_sleep
  params$HASPT.algo = "LowAcc"

  result = g.sib.det(M, IMP, I = list(monn = "actigraph"), desiredtz = "UTC", params_sleep = params)

  expect_false(result$detection.failed)
  expect_identical(result$part3_guider[1:2], rep("LowAcc", 2))
  expect_equal(result$SPTE_start[1:2], rep(32, 2), tolerance = 0.003)
  expect_equal(result$SPTE_end[1:2], rep(39, 2), tolerance = 0.003)
})

test_that("Part 3 keeps local sleep times when the clock moves forward", {
  tz = "Europe/Amsterdam"
  start = as.POSIXct("2024-03-30 12:00:00", tz = tz)
  timestamps = start + (0:(2 * 1440 - 1)) * 60
  hour = as.integer(format(timestamps, "%H", tz = tz))
  asleep = hour >= 22 | hour < 7
  epochs = data.frame(timestamp = POSIXtime2iso8601(timestamps, tz = tz),
                      ENMO = ifelse(asleep, 0.005, 0.1),
                      anglez = ifelse(asleep, 0, 30 * sin(seq_along(hour) / 3)))
  M = list(metashort = epochs, windowsizes = c(60, 900, 900))
  IMP = list(metashort = epochs, rout = matrix(0, nrow = 2 * 96, ncol = 5))
  params = load_params("sleep")$params_sleep
  params$HASPT.algo = "LowAcc"

  result = g.sib.det(M, IMP, I = list(monn = "actigraph"), desiredtz = tz, params_sleep = params)

  expect_false(result$detection.failed)
  expect_equal(result$SPTE_start[1:2], rep(22, 2), tolerance = 0.003)
  expect_equal(result$SPTE_end[1:2], rep(31, 2), tolerance = 0.003)
})

test_that("Part 3 can reuse recorded marker times on a night without button presses", {
  start = as.POSIXct("2024-01-01 12:00:00", tz = "UTC")
  timestamps = start + (0:4319) * 60
  hour = as.integer(format(timestamps, "%H", tz = "UTC"))
  asleep = hour >= 22 | hour < 7
  epochs = data.frame(timestamp = POSIXtime2iso8601(timestamps, tz = "UTC"),
                      ENMO = ifelse(asleep, 0.005, 0.1),
                      anglez = ifelse(asleep, 0, 30 * sin(seq_along(hour) / 3)),
                      marker = 0)
  epochs$marker[c(1 + 10 * 60 + 15, 1 + 18 * 60 + 45)] = 1
  M = list(metashort = epochs, windowsizes = c(60, 900, 900))
  IMP = list(metashort = epochs, rout = matrix(0, nrow = 3 * 96, ncol = 5))
  params = load_params("sleep")$params_sleep
  params$HASPT.algo = "LowAcc"
  params$consider_marker_button = TRUE
  params$impute_marker_button = FALSE

  observed = g.sib.det(M, IMP, I = list(monn = "actiwatch"), desiredtz = "UTC", params_sleep = params)
  expect_equal(observed$part3_guider[1:2], c("markerbutton", "LowAcc"))
  params$impute_marker_button = TRUE
  imputed = g.sib.det(M, IMP, I = list(monn = "actiwatch"), desiredtz = "UTC", params_sleep = params)
  expect_equal(imputed$part3_guider[1:2], rep("markerbutton", 2))
  expect_equal(imputed$SPTE_start[1:2], rep(22.25, 2), tolerance = 0.003)
  expect_equal(imputed$SPTE_end[1:2], rep(30.75, 2), tolerance = 0.003)
})
