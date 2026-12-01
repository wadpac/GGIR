analyse_minute_epochs = function(timestamps, signals, tz = "UTC", qwindow = c(0, 24), myfun) {
  time = format(timestamps, "%Y-%m-%dT%H:%M:%S%z", tz = tz)
  midnights = which(format(timestamps, "%H:%M:%S", tz = tz) == "00:00:00")
  epochs = data.frame(timestamp = time, signals)
  params = load_params()
  params$params_247$qwindow = qwindow
  params$params_general$desiredtz = tz
  external = which(names(epochs) %in% myfun$colnames)
  averageday = as.matrix(signals[seq_len(1440), ])
  averageday[, myfun$colnames[myfun$reporttype == "type"]] = NA

  result = g.analyse.perday(ndays = length(midnights) + 1, firstmidnighti = midnights[1],
                            time = time, nfeatures = 180, midnightsi = midnights,
                            metashort = epochs, averageday = averageday,
                            doiglevels = FALSE, nfulldays = diff(range(midnights)) / 1440,
                            lastmidnight = time[tail(midnights, 1)], ws3 = 60, ws2 = 60,
                            qcheck = rep(0, nrow(epochs)), fname = "recording.csv",
                            sensor.location = "wrist", wdayname = "Monday", tooshort = 0,
                            includedaycrit = 0, doquan = FALSE, quantiletype = 7,
                            doilevels = FALSE, domvpa = FALSE, mvpanames = NULL,
                            wdaycode = 1, ID = "P01", deviceSerialNumber = "device",
                            ExtFunColsi = external, myfun = myfun, params_247 = params$params_247,
                            params_phyact = params$params_phyact, params_general = params$params_general)
  keep = nzchar(result$ds_names)
  summary = as.data.frame(result$daysummary[, keep, drop = FALSE])
  names(summary) = result$ds_names[keep]
  summary
}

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

test_that("Part 2 applies activity diary windows only on dates with diary entries", {
  start = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  timestamps = start + (0:2879) * 60
  signals = data.frame(ENMO = rep(0.1, length(timestamps)),
                       activity = factor(rep("walk", length(timestamps))))
  myfun = list(colnames = "activity", reporttype = "type", outputtype = "character")
  qwindow = data.frame(date = as.Date("2024-01-01"))
  qwindow$qwindow_times = list(c("08:00", "16:00"))
  qwindow$qwindow_names = list(c("start", "end"))
  qwindow$qwindow_values = list(c(8, 16))

  summary = analyse_minute_epochs(timestamps, signals, qwindow = qwindow, myfun = myfun)

  expect_equal(as.numeric(summary[["ExtFunType_tot_activity_walk_0-24hr"]]), c(1440, 1440))
  expect_equal(summary[["N_hours_start-endhr"]], c("8", ""))
  expect_equal(summary[["ExtFunType_tot_activity_walk_start-endhr"]], c("480", ""))
})

test_that("Part 2 keeps categorical totals limited to observed parts of a day", {
  start = as.POSIXct("2024-01-01 15:00:00", tz = "UTC")
  end = as.POSIXct("2024-01-03 08:59:00", tz = "UTC")
  timestamps = seq(start, end, by = "min")
  activity = ifelse(format(timestamps, "%H", tz = "UTC") %in% sprintf("%02d", 8:17),
                    "walk", "rest")
  signals = data.frame(ENMO = rep(0.1, length(timestamps)), activity = factor(activity))
  myfun = list(colnames = "activity", reporttype = "type", outputtype = "character")

  summary = analyse_minute_epochs(timestamps, signals, myfun = myfun)

  expect_equal(as.numeric(summary[["N hours"]]), c(9, 24, 9))
  expect_equal(as.numeric(summary[["ExtFunType_tot_activity_walk_0-24hr"]]), c(180, 600, 60))
  expect_equal(as.numeric(summary[["ExtFunType_tot_activity_rest_0-24hr"]]), c(360, 840, 480))
})

test_that("Part 2 keeps observed time separate from standardised days at DST transitions", {
  tz = "Europe/Amsterdam"
  cases = list(spring = c("2024-03-30", "2024-03-31", 23),
               autumn = c("2024-10-26", "2024-10-27", 25))
  myfun = list(colnames = "activity_type", reporttype = "type", outputtype = "character")

  for (case in cases) {
    timestamps = seq(as.POSIXct(paste(case[1], "00:00:00"), tz = tz),
                     as.POSIXct(paste(case[2], "23:59:00"), tz = tz), by = "min")
    signals = data.frame(ENMO = rep(0.1, length(timestamps)),
                         activity_type = factor(rep("walk", length(timestamps))))
    summary = analyse_minute_epochs(timestamps, signals, tz = tz, myfun = myfun)

    expect_equal(as.numeric(summary[["N hours"]]), c(24, as.numeric(case[3])))
    expect_equal(as.numeric(summary[["ExtFunType_tot_activity_type_walk_0-24hr"]]),
                 c(1440, min(24, as.numeric(case[3])) * 60))
  }
})
