test_that("Part 2 can report a failed recording and resume after its input is repaired", {
  metadatadir = tempfile("ggir-part2-recovery-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  basic = file.path(metadatadir, "meta", "basic")
  dir.create(basic, recursive = TRUE)

  fixtures = new.env()
  data(list = c("data.getmeta", "data.inspectfile", "data.calibrate"),
       package = "GGIR", envir = fixtures)
  M = fixtures$data.getmeta
  I = fixtures$data.inspectfile
  C = fixtures$data.calibrate
  desiredtz_part1 = "UTC"
  for (series in c("metashort", "metalong")) {
    time = as.POSIXct(M[[series]]$timestamp, tz = desiredtz_part1)
    M[[series]]$timestamp = POSIXtime2iso8601(time, tz = desiredtz_part1)
  }
  recordings = c("101_recording.bin.RData", "102_recording.bin.RData")
  for (recording in recordings) {
    I$filename = sub("[.]RData$", "", recording)
    save(M, I, C, desiredtz_part1, file = file.path(basic, paste0("meta_", recording)))
  }

  segments = file.path(metadatadir, "zero_segments.csv")
  window = data.frame(filename = recordings[1], windowstart = "not a timestamp",
                      windowend = "2013-11-14 13:00:00")
  write.csv(window, segments, row.names = FALSE)
  run = function(continue_on_error) {
    g.part2(metadatadir = metadatadir, f0 = 1, f1 = 2, idloc = 2, desiredtz = "UTC",
            TimeSegments2ZeroFile = segments, do.parallel = FALSE, do.part2.png = FALSE,
            use_trycatch_serial = continue_on_error, overwrite = FALSE, verbose = TRUE)
  }
  output = file.path(metadatadir, "meta", "ms2.out")
  expect_error(capture.output(run(FALSE)), "standard unambiguous format")
  expect_length(list.files(output), 0)

  log = capture.output(run(TRUE))
  expect_true(any(grepl(paste0("-meta_", recordings[1], ":"), log, fixed = TRUE)))
  expect_identical(list.files(output), recordings[2])
  successful = file.path(output, recordings[2])
  before = readBin(successful, "raw", n = file.info(successful)$size)

  window$windowstart = "2013-11-14 12:45:00"
  write.csv(window, segments, row.names = FALSE)
  log = capture.output(run(TRUE))
  expect_false(any(grepl("Errors in part 2", log, fixed = TRUE)))
  expect_identical(list.files(output), recordings)
  expect_identical(readBin(successful, "raw", n = file.info(successful)$size), before)
  repaired = new.env()
  load(file.path(output, recordings[1]), envir = repaired)
  time = repaired$IMP$metashort$timestamp
  selected = time >= "2013-11-14T12:45:00+0000" & time <= "2013-11-14T13:00:00+0000"
  expect_true(any(selected))
  expect_true(all(repaired$IMP$metashort$ENMO[selected] == 0))
})
