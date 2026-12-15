test_that("Part 1 fills a long recording gap without overwriting the first measured epoch", {
  old_tz = Sys.getenv("TZ", unset = NA_character_)
  on.exit({
    if (is.na(old_tz)) {
      Sys.unsetenv("TZ")
    } else {
      Sys.setenv(TZ = old_tz)
    }
  }, add = TRUE)
  Sys.setenv(TZ = "UTC")
  sf = 20
  start = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  gap_start = 30 * 60
  gap_end = 150 * 60
  recording_end = 180 * 60
  seconds = c(seq(0, gap_start - 1 / sf, by = 1 / sf),
              seq(gap_end, recording_end - 1 / sf, by = 1 / sf))
  recording = data.frame(x = 0.2 * sin(seconds), y = 0.2 * cos(seconds),
                         z = 1 + 0.2 * sin(seconds / 2), time = as.numeric(start) + seconds)
  datafile = tempfile(fileext = ".csv")
  on.exit(unlink(datafile), add = TRUE)
  data.table::fwrite(recording, datafile)

  raw = load_params("rawdata")$params_rawdata
  raw$rmc.firstrow.acc = 1
  raw$rmc.col.time = 4
  raw$rmc.sf = sf
  raw$rmc.unit.time = "UNIXsec"
  header = g.inspectfile(datafile, desiredtz = "UTC", params_rawdata = raw)
  result = g.getmeta(datafile, inspectfileobject = header, params_rawdata = raw,
                     desiredtz = "UTC", windowsizes = c(60, 900, 900), do.en = TRUE,
                     verbose = FALSE)

  short_offsets = seq(0, recording_end - 60, by = 60)
  long_offsets = seq(0, recording_end - 900, by = 900)
  expect_false(result$filecorrupt)
  expect_false(result$filetooshort)
  expect_equal(iso8601chartime2POSIX(result$metashort$timestamp, tz = "UTC"), start + short_offsets)
  expect_equal(iso8601chartime2POSIX(result$metalong$timestamp, tz = "UTC"), start + long_offsets)
  expect_equal(short_offsets[result$metashort$ENMO == 0], seq(gap_start, gap_end - 60, by = 60))
  expect_equal(long_offsets[result$metalong$nonwearscore == 3], seq(gap_start, gap_end - 900, by = 900))
  expect_equal(result$QClog$timegaps_n, 1)
  expect_equal(result$QClog$timegaps_min, (gap_end - gap_start + 1 / sf) / 60)
})
