test_that("Parts 2 through 5 produce the same reports in serial and in parallel", {
  skip_on_cran()
  skip_if_not(isTRUE(parallel::detectCores() >= 4), "fewer than four cores available")
  installed = find.package("GGIR", lib.loc = .libPaths(), quiet = TRUE)
  skip_if_not(length(installed) > 0 &&
                identical(normalizePath(installed[1]), normalizePath(getNamespaceInfo("GGIR", "path"))),
              "parallel workers must load the same installed GGIR package")
  on.exit(foreach::registerDoSEQ(), add = TRUE)
  workspace = tempfile("ggir-parallel-")
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "recordings")
  dir.create(datadir, recursive = TRUE)
  fixtures = new.env()
  data(list = c("data.getmeta", "data.inspectfile", "data.calibrate"),
       package = "GGIR", envir = fixtures)
  M = fixtures$data.getmeta
  C = fixtures$data.calibrate
  desiredtz_part1 = "UTC"
  names(M$metashort)[names(M$metashort) == "angle"] = "anglez"
  repeat_day = function(epochs, epoch_size) {
    one_day = epochs[seq_len(86400 / epoch_size), ]
    time = as.POSIXct(one_day$timestamp, tz = desiredtz_part1)
    do.call(rbind, lapply(0:2, function(day) {
      one_day$timestamp = POSIXtime2iso8601(time + day * 86400, tz = desiredtz_part1)
      one_day
    }))
  }
  M$metashort = repeat_day(M$metashort, M$windowsizes[1])
  M$metalong = repeat_day(M$metalong, M$windowsizes[2])
  zero_file = file.path(workspace, "zero_segments.csv")
  write.csv(data.frame(filename = c("101_recording.bin.RData", "102_recording.bin.RData"),
                       windowstart = c("2013-11-14 12:45:00", "2013-11-13 12:45:00"),
                       windowend = c("2013-11-14 13:00:00", "2013-11-13 13:00:00")),
            zero_file, row.names = FALSE)

  run = function(use_parallel) {
    outputdir = file.path(workspace, if (use_parallel) "parallel" else "serial")
    metadatadir = file.path(outputdir, "output_recordings")
    basic = file.path(metadatadir, "meta", "basic")
    dir.create(basic, recursive = TRUE)
    dir.create(file.path(metadatadir, "results", "QC"), recursive = TRUE)
    for (id in c("101", "102")) {
      I = fixtures$data.inspectfile
      I$filename = paste0(id, "_recording.bin")
      save(M, I, C, desiredtz_part1, file = file.path(basic, paste0("meta_", I$filename, ".RData")))
    }
    GGIR(mode = 2:5, datadir = datadir, outputdir = outputdir, do.report = c(2, 4, 5),
         do.parallel = use_parallel, maxNcores = 2, idloc = 2, desiredtz = "UTC",
         includedaycrit = 0, includenightcrit = 0, excludefirstlast = FALSE,
         includedaycrit.part5 = 0, includenightcrit.part5 = 0, excludefirstlast.part5 = FALSE,
         TimeSegments2ZeroFile = zero_file, do.part2.png = FALSE, visualreport = FALSE, verbose = FALSE)
    milestones = file.path(metadatadir, "meta", "ms2.out")
    recording1 = new.env()
    recording2 = new.env()
    load(file.path(milestones, "101_recording.bin.RData"), envir = recording1)
    load(file.path(milestones, "102_recording.bin.RData"), envir = recording2)
    time = recording1$IMP$metashort$timestamp
    zero_interval = time >= "2013-11-14T12:45:00+0000" & time <= "2013-11-14T13:00:00+0000"
    expect_true(any(zero_interval))
    expect_true(all(recording1$IMP$metashort$ENMO[zero_interval] == 0))
    expect_true(any(recording2$IMP$metashort$ENMO[zero_interval] > 0))
    file.path(metadatadir, "results")
  }

  serial = run(FALSE)
  parallel = run(TRUE)
  summaries = c("part2_summary.csv", "part4_nightsummary_sleep_cleaned.csv",
                "part5_daysummary_MM_L40M100V400_T5A5.csv")
  for (summary in summaries) {
    serial_report = read.csv(file.path(serial, summary))
    parallel_report = read.csv(file.path(parallel, summary))
    expect_equal(sort(unique(serial_report$ID)), c(101, 102), info = summary)
    expect_equal(parallel_report, serial_report, info = summary)
  }

  metadatadir = dirname(serial)
  g.plot5(metadatadir, f0 = 1, f1 = 0, viewingwindow = 1, desiredtz = "UTC",
          visualreport_without_invalid = FALSE, verbose = FALSE)
  legacy = file.path(serial, "file summary reports", "old_report_101_recording.bin.pdf")
  expect_true(file.info(legacy)$size > 0)
  writeLines("Existing legacy report", legacy)
  g.plot5(metadatadir, f0 = 1, f1 = 1, overwrite = FALSE, desiredtz = "UTC", verbose = FALSE)
  expect_identical(readLines(legacy), "Existing legacy report")

  historic = file.path(dirname(legacy), "Report_101_recording.bin.pdf")
  file.rename(legacy, historic)
  g.plot5(metadatadir, f0 = 1, f1 = 1, overwrite = FALSE, desiredtz = "UTC", verbose = FALSE)
  expect_false(file.exists(legacy))
  expect_identical(readLines(historic), "Existing legacy report")

  unlink(file.path(metadatadir, "meta", "ms4.out", "101_recording.bin.RData"))
  expect_warning(g.plot5(metadatadir, f0 = 1, f1 = 1, overwrite = TRUE, desiredtz = "UTC", verbose = FALSE),
                 "part 4 output was not available")
})
