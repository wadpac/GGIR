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
