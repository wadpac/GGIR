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

test_that("Part 1 reports Celsius and applies temperature calibration to CSV acceleration", {
  sf = 20
  seconds = seq(0, 3600 - 1 / sf, by = 1 / sf)
  start = as.numeric(as.POSIXct("2024-01-01 12:00:00", tz = "UTC"))
  celsius = 20 + 10 * (seconds >= 1800)
  recording = data.frame(x = 0, y = 0, z = 1, time = start + seconds,
                         temperature = celsius + 273.15)
  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datafile = file.path(workspace, "recording.csv")
  data.table::fwrite(recording, datafile)

  raw = load_params("rawdata")$params_rawdata
  raw$rmc.firstrow.acc = 1
  raw$rmc.col.time = 4
  raw$rmc.col.temp = 5
  raw$rmc.sf = sf
  raw$rmc.unit.time = "UNIXsec"
  raw$rmc.unit.temp = "K"
  header = g.inspectfile(datafile, desiredtz = "UTC", params_rawdata = raw)
  result = g.getmeta(datafile, inspectfileobject = header, params_rawdata = raw,
                     desiredtz = "UTC", windowsizes = c(60, 900, 900),
                     meantempcal = 20, tempoffset = c(0, 0, 0.001), verbose = FALSE)

  expect_false(result$filetooshort)
  expect_equal(result$metalong$temperaturemean, c(20, 20, 30, 30))
  expect_equal(result$metashort$ENMO, rep(c(0, 0.01), each = 30))

  recording$temperature = celsius + 40
  data.table::fwrite(recording, datafile)
  raw$rmc.unit.temp = "C"
  header = g.inspectfile(datafile, desiredtz = "UTC", params_rawdata = raw)
  expect_warning(hot <- g.getmeta(datafile, inspectfileobject = header, params_rawdata = raw, desiredtz = "UTC",
                                  windowsizes = c(60, 900, 900), verbose = FALSE),
                 "temperature value.*50")
  expect_false("temperaturemean" %in% names(hot$metalong))
  expect_equal(hot$metashort$ENMO, rep(0, 60))
})

test_that("Part 1 summarises light and temperature from raw samples", {
  sf = 30
  epoch_samples = sf * 60
  index = seq_len(3 * epoch_samples)
  start = as.numeric(as.POSIXct("2024-01-01 12:00:00", tz = "UTC"))
  samples = data.frame(time = start + (index - 1) / sf, x = 0, y = 0, z = 1,
                       light = rep(c(10, 20, 30), each = epoch_samples))
  samples$light[c(100, 1900, 3700)] = c(110, 220, 330)
  header = list(monc = MONITOR$GENEACTIV, monn = "geneactive", dformc = FORMAT$BIN,
                sf = sf, header = data.frame(value = "fixture", row.names = "serial_number"))
  getmeta = g.getmeta
  reader = function(blocknumber, filequality, ...) {
    list(P = list(data = samples), filequality = filequality, endpage = blocknumber,
         isLastBlock = TRUE)
  }
  environment(getmeta) = list2env(list(g.readaccfile = reader), parent = environment(getmeta))

  for (with_temperature in c(FALSE, TRUE)) {
    if (with_temperature) samples$temperature = rep(c(24, 26, 28), each = epoch_samples)
    result = getmeta("in-memory samples", inspectfileobject = header, desiredtz = "UTC",
                     windowsizes = c(60, 60, 60), verbose = FALSE)
    expect_false(result$filetooshort)
    expect_equal(result$metalong$lightmean, round(c(10, 20, 30) + c(100, 200, 300) / epoch_samples, 4))
    expect_equal(result$metalong$lightpeak, c(110, 220, 330))
    if (with_temperature) {
      expect_equal(result$metalong$temperaturemean, c(24, 26, 28))
    } else {
      expect_null(result$metalong$temperaturemean)
    }
  }

  samples = samples[1:100, ]
  expect_warning(short <- getmeta("in-memory samples", inspectfileobject = header,
                                  windowsizes = c(60, 60, 60), verbose = FALSE),
                 "data too short for doing non-wear detection")
  expect_true(short$filetooshort)
  header$sf = NULL
  corrupt = getmeta("in-memory samples", inspectfileobject = header, verbose = FALSE)
  expect_true(corrupt$filecorrupt)
  expect_false(corrupt$filetooshort)
  expect_error(getmeta("in-memory samples", verbose = FALSE), "inspectfileobject not specified")
})

test_that("Part 1 keeps vector-magnitude counts alongside external features", {
  skip_if_not_installed("actilifecounts", minimum_version = "1.1.0")
  sf = 30
  seconds = (seq_len(sf * 180) - 1) / sf
  start = as.numeric(as.POSIXct("2024-01-01 12:00:00", tz = "UTC"))
  samples = data.frame(x = 0.3 * sin(seconds * 2 * pi),
                       y = 0.2 * cos(seconds * 2 * pi),
                       z = 1 + 0.2 * sin(seconds * pi), time = start + seconds)
  file = tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  data.table::fwrite(samples, file)
  raw = load_params("rawdata")$params_rawdata
  raw$rmc.firstrow.acc = 1
  raw$rmc.col.time = 4
  raw$rmc.sf = sf
  raw$rmc.unit.time = "UNIXsec"
  header = g.inspectfile(file, desiredtz = "UTC", params_rawdata = raw)
  seconds_from_start = function(data, parameters) {
    data[seq(1, nrow(data), by = parameters), 1] - start
  }
  extension = list(FUN = seconds_from_start, parameters = 60 * sf, expected_sample_rate = sf,
                   expected_unit = "g", colnames = "seconds_since_start", minlength = 1,
                   outputres = 60, outputtype = "numeric", timestamp = TRUE)

  plain = g.getmeta(file, inspectfileobject = header, params_rawdata = raw, desiredtz = "UTC",
                    windowsizes = c(60, 60, 60), do.neishabouricounts = TRUE, verbose = FALSE)$metashort
  extended = g.getmeta(file, inspectfileobject = header, params_rawdata = raw, desiredtz = "UTC",
                       windowsizes = c(60, 60, 60), do.neishabouricounts = TRUE,
                       myfun = extension, verbose = FALSE)$metashort

  expect_true(all(plain$NeishabouriCount_vm > 0))
  expect_equal(extended[names(plain)], plain)
  expect_equal(extended$seconds_since_start, c(0, 60, 120))
})
