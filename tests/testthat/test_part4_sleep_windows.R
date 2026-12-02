test_that("Part 4 accounts for the missing or repeated hour inside a sleep period", {
  metadatadir = tempfile("ggir-sleep-dst-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  previous = file.path(metadatadir, "meta", "ms3.out")
  dir.create(previous, recursive = TRUE)
  desiredtz_part1 = "Europe/Amsterdam"
  ID = "101"
  dates = c("2024-03-30", "2024-10-26")
  onsets = as.POSIXct(paste(dates, "22:00:00"), tz = desiredtz_part1)
  wakeups = as.POSIXct(paste(as.Date(dates) + 1, "07:00:00"), tz = desiredtz_part1)
  for (i in seq_along(dates)) {
    sib.cla.sum = data.frame(
      night = 1, definition = "T5A5", nsib.periods = 1, sib.period = 1,
      fraction.night.invalid = 0,
      sib.onset.time = POSIXtime2iso8601(onsets[i], tz = desiredtz_part1),
      sib.end.time = POSIXtime2iso8601(wakeups[i], tz = desiredtz_part1)
    )
    save(ID, desiredtz_part1, sib.cla.sum, file = file.path(previous, paste0(dates[i], ".RData")))
  }

  g.part4(metadatadir = metadatadir, f0 = 1, f1 = 2, def.noc.sleep = c(21, 8),
          excludefirstlast = FALSE, do.visual = FALSE, verbose = FALSE)
  for (i in seq_along(dates)) {
    milestone = new.env()
    load(file.path(metadatadir, "meta", "ms4.out", paste0(dates[i], ".RData")), envir = milestone)
    night = milestone$nightsummary
    expect_equal(nrow(night), 1)
    expect_equal(as.numeric(night$SptDuration), as.numeric(difftime(wakeups[i], onsets[i], units = "hours")))
    expect_identical(night$sleeponset_ts, "22:00:00")
    expect_identical(night$wakeup_ts, "07:00:00")
  }
})

test_that("Part 4 joins daytime sleep bouts on either side of noon", {
  metadatadir = tempfile("ggir-daysleeper-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  previous = file.path(metadatadir, "meta", "ms3.out")
  dir.create(previous, recursive = TRUE)
  dir.create(file.path(metadatadir, "results"))
  ID = "101"
  desiredtz_part1 = "UTC"
  sib.cla.sum = data.frame(
    night = c(1, 1, 1, 2, 2), definition = "T5A5", nsib.periods = c(3, 3, 3, 2, 2),
    sib.period = c(1, 2, 3, 1, 2), fraction.night.invalid = 0,
    sib.onset.time = c("2024-01-01T17:30:00+0000", "2024-01-01T21:00:00+0000",
                       "2024-01-02T08:00:00+0000", "2024-01-02T12:30:00+0000",
                       "2024-01-02T14:00:00+0000"),
    sib.end.time = c("2024-01-01T19:00:00+0000", "2024-01-01T22:00:00+0000",
                     "2024-01-02T11:00:00+0000", "2024-01-02T13:00:00+0000",
                     "2024-01-02T15:00:00+0000")
  )
  save(ID, desiredtz_part1, sib.cla.sum, file = file.path(previous, "recording.RData"))
  g.part4(metadatadir = metadatadir, f0 = 1, f1 = 1, def.noc.sleep = c(8, 15),
          excludefirstlast = FALSE, do.visual = TRUE, verbose = FALSE)

  milestone = new.env()
  load(file.path(metadatadir, "meta", "ms4.out", "recording.RData"), envir = milestone)
  first = milestone$nightsummary[milestone$nightsummary$night == 1, ]
  expect_equal(nrow(first), 1)
  expect_true(as.logical(first$daysleeper))
  expect_identical(first$sleeponset_ts, "08:00:00")
  expect_identical(first$wakeup_ts, "15:00:00")
  expect_equal(as.numeric(first$SptDuration), 7)
  expect_equal(as.numeric(first$SleepDurationInSpt), 4.5)
  expect_true(file.info(file.path(metadatadir, "results", "visualisation_sleep.pdf"))$size > 0)
})

test_that("Part 4 paginates long sleep reports and excludes specified nights from cleaned summaries", {
  metadatadir = tempfile("ggir-long-sleep-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  previous = file.path(metadatadir, "meta", "ms3.out")
  dir.create(previous, recursive = TRUE)
  dir.create(file.path(metadatadir, "results", "QC"), recursive = TRUE)
  ID = "101"
  desiredtz_part1 = "UTC"
  nights = 42
  dates = as.Date("2024-01-01") + seq_len(nights) - 1
  sib.cla.sum = data.frame(
    night = seq_len(nights), definition = "T5A5", nsib.periods = 1, sib.period = 1,
    fraction.night.invalid = 0, sib.onset.time = paste0(dates, "T22:00:00+0000"),
    sib.end.time = paste0(dates + 1, "T07:00:00+0000")
  )
  SPTE_start = c(22.5, rep(21.5, nights - 1))
  SPTE_end = rep(31.5, nights)
  part3_guider = rep("markerbutton", nights)
  SPTE_corrected = c(TRUE, rep(FALSE, nights - 1))
  filename = "101_recording.bin.RData"
  save(ID, desiredtz_part1, sib.cla.sum, SPTE_start, SPTE_end, part3_guider, SPTE_corrected,
       file = file.path(previous, filename))
  sleep = load_params("sleep")$params_sleep
  sleep$consider_marker_button = TRUE
  sleep$sib_must_fully_overlap_with_TimeInBed = c(FALSE, TRUE)
  report = load_params("output")$params_output
  report$do.visual = TRUE

  log = capture.output(g.part4(metadatadir = metadatadir, f0 = 5, f1 = 1,
                                params_sleep = sleep, params_output = report,
                                excludefirstlast = FALSE, verbose = TRUE))
  expect_true(any(grepl(" NEW ", log, fixed = TRUE)))
  milestone_path = file.path(metadatadir, "meta", "ms4.out", filename)
  milestone = new.env()
  load(milestone_path, envir = milestone)
  expect_equal(as.numeric(milestone$nightsummary$page[c(1, 40, 41, 42)]), c(1, 1, 2, 2))
  expect_true(file.info(file.path(metadatadir, "results", "visualisation_sleep.pdf"))$size > 0)

  nightsummary = milestone$nightsummary
  nightsummary$GGIRversion = NULL
  save(nightsummary, file = milestone_path)
  exclusion = file.path(metadatadir, "exclude.csv")
  write.csv(data.frame(ID = ID, night_part4 = 2), exclusion, row.names = FALSE)
  capture.output(g.report.part4(metadatadir = metadatadir, f0 = 1, f1 = 2,
                                data_cleaning_file = exclusion, params_sleep = sleep,
                                params_output = report, verbose = TRUE))

  results = file.path(metadatadir, "results")
  full = read.csv(file.path(results, "QC", "part4_nightsummary_sleep_full.csv"))
  cleaned = read.csv(file.path(results, "part4_nightsummary_sleep_cleaned.csv"))
  person = read.csv(file.path(results, "part4_summary_sleep_cleaned.csv"))
  expect_equal(full$night, 1:42)
  expect_equal(cleaned$night, c(1, 3:42))
  expect_equal(person$n_nights_markerbutton, 41)
  expect_equal(person$sleeplatency_AD_T5A5_mn, 0.5)
})

test_that("Part 4 checks the diary boundaries against the requested sleep window", {
  metadatadir = tempfile("ggir-sleep-diary-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  previous = file.path(metadatadir, "meta", "ms3.out")
  dir.create(previous, recursive = TRUE)
  ID = "A01"
  rec_starttime = "2024-01-01T20:00:00+0000"
  save(ID, rec_starttime, file = file.path(previous, "recording.RData"))
  diary = file.path(metadatadir, "diary.csv")
  entries = data.frame(ID = ID, date1 = "2024-01-01", inbed1 = "22:00:00",
                       date2 = "2024-01-02", outbed2 = "07:00:00")
  write.csv(entries, diary, row.names = FALSE)
  run = function(window) {
    g.part4(metadatadir = metadatadir, f0 = 1, f1 = 1, verbose = FALSE,
            loglocation = diary, coln1 = 2, colid = 1, desiredtz = "UTC",
            sleepwindowType = window)
  }
  expect_error(run("SPT"), "only appears to have time indicators for time in bed")
  names(entries)[c(3, 5)] = c("sleeponset1", "wakeup2")
  write.csv(entries, diary, row.names = FALSE)
  expect_error(run("TimeInBed"), "only appears to have time indicators for SPT")
})
