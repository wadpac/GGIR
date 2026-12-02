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
