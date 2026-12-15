test_that("Part 2 calculates separate bouts for each event channel and day segment", {
  start = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  timestamps = start + (0:2879) * 60
  first_day = 0:1439
  signals = data.frame(ENMO = rep(0.1, length(timestamps)),
                       steps_a = 40 * c(first_day %in% 60:64, first_day %in% 60:65),
                       steps_b = 40 * c(first_day %in% 780:789, first_day %in% 780:787))
  myfun = list(colnames = c("steps_a", "steps_b"), reporttype = "event", outputtype = "numeric",
               ebout.dur = 1, ebout.th.cad = 30, ebout.th.acc = 50, ebout.criter = 1)

  summary = analyse_minute_epochs(timestamps, signals, qwindow = c(0, 12, 24), myfun = myfun)

  durations = list(steps_a = list(c(5, 6), c(5, 6), c(0, 0)),
                   steps_b = list(c(10, 8), c(0, 0), c(10, 8)))
  windows = c("0-24hr", "0-12hr", "12-24hr")
  for (channel in names(durations)) {
    for (i in seq_along(windows)) {
      duration = durations[[channel]][[i]]
      bout = paste0("ExtFunEvent_totdur_B1M100%_cad30ANDacc50_", channel, "_ENMO_", windows[i])
      total = paste0("ExtFunEvent_tot_", channel, "_", windows[i])
      expect_equal(as.numeric(summary[[bout]]), duration)
      expect_equal(as.numeric(summary[[total]]), 40 * duration)
    }
  }
})
