test_that("Part 2 reports Axivity block problems and sampling-rate deviations", {
  fixtures = new.env()
  data(list = c("data.getmeta", "data.calibrate"), package = "GGIR", envir = fixtures)
  M = fixtures$data.getmeta
  for (series in c("metashort", "metalong")) {
    M[[series]]$timestamp = POSIXtime2iso8601(as.POSIXct(M[[series]]$timestamp, tz = "UTC"), tz = "UTC")
  }
  I = list(filename = "101.cwa", monn = "axivity", monc = MONITOR$AXIVITY,
           dformc = FORMAT$CWA, dformn = "cwa", sf = 100,
           header = data.frame(value = "1234", row.names = "uniqueSerialCode"))
  IMP = g.impute(M, I, ID = "101", desiredtz = "UTC")
  M$QClog = data.frame(
    start = c(0, 60, 180, 360, 600, 900),
    end = c(60, 180, 360, 600, 900, 1260),
    imputed = c(FALSE, TRUE, FALSE, TRUE, FALSE, FALSE),
    checksum_pass = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
    blockID_current = 20:25, blockID_next = c(21, 22, 23, 26, 25, 26),
    frequency_blockheader = c(rep(100, 5), 0),
    frequency_observed = c(102, 94, 115, 77, 135, 100)
  )

  summary = g.analyse(I, fixtures$data.calibrate, M, IMP, ID = "101",
                      desiredtz = "UTC")$summary
  prefix = "filehealth_"
  metrics = c("totimp", "checksumfail", "niblockid", "fbias0510",
              "fbias1020", "fbias2030", "fbias30")
  expect_equal(as.numeric(summary[paste0(prefix, metrics, "_min")]), c(6, 6, 4, 2, 3, 4, 5))
  expect_equal(as.numeric(summary[paste0(prefix, metrics, "_N")]), c(2, 1, 1, 1, 1, 1, 1))

  M$QClog$frequency_bias = c(0.02, 0.06, 0.15, 0.23, 0.35, NA)
  M$QClog[c("frequency_blockheader", "frequency_observed")] = NULL
  legacy = g.analyse(I, fixtures$data.calibrate, M, IMP, ID = "101",
                     desiredtz = "UTC")$summary
  expect_equal(legacy[paste0(prefix, metrics, "_min")], summary[paste0(prefix, metrics, "_min")])

  fitbit_metrics = paste0(prefix, c(paste0(0:4, "vars_missing"), "ExtAct_missing", "ExtStep_missing",
                                   "ExtHeartRate_missing", "ExtSleep_missing", "ExtSleep_y_ExtAct_missing"))
  M$QClog = as.data.frame(setNames(as.list(1:10), fitbit_metrics))
  fitbit = g.analyse(I, fixtures$data.calibrate, M, IMP, ID = "101",
                      desiredtz = "UTC", qlevels = 0.5)$summary
  expect_equal(as.numeric(fitbit[fitbit_metrics]), 1:10)
  expect_true(any(grepl("p50_ENMO", names(fitbit), fixed = TRUE)))
})

test_that("Part 2 keeps device-specific QC in the quality report for mixed recordings", {
  metadatadir = tempfile("ggir-part2-qc-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  basic = file.path(metadatadir, "meta", "basic")
  ms2 = file.path(metadatadir, "meta", "ms2.out")
  dir.create(basic, recursive = TRUE)
  dir.create(ms2)
  dir.create(file.path(metadatadir, "results", "QC"), recursive = TRUE)
  fixtures = new.env()
  data(list = c("data.getmeta", "data.inspectfile", "data.calibrate"),
       package = "GGIR", envir = fixtures)
  M = fixtures$data.getmeta
  M$NFilePagesSkipped = NULL
  C = fixtures$data.calibrate
  C$tempoffset = NULL
  I = fixtures$data.inspectfile
  I$monn = "genea"
  I$header = data.frame(value = "42", row.names = "Serial_Number")
  IMP = list(available = TRUE)
  start = "2013-11-14T12:45:00+0000"
  for (id in 101:103) {
    filename = paste0(id, "_recording.bin")
    I$filename = filename
    SUM = list(summary = data.frame(ID = id, filename = filename, start_time = start),
               daysummary = data.frame(ID = id, filename = filename, calendar_date = start))
    if (id == 102) {
      SUM$summary$filehealth_totimp_min = 6
      SUM$summary$filehealth_totimp_N = 2
    }
    save(M, C, I, file = file.path(basic, paste0("meta_", filename, ".RData")))
    save(SUM, IMP, file = file.path(ms2, paste0(filename, ".RData")))
  }
  output = load_params("output")$params_output
  g.report.part2(metadatadir, f0 = 5, f1 = 5, params_output = output, verbose = FALSE,
                 desiredtz = "UTC")
  results = file.path(metadatadir, "results")
  qc = read.csv(file.path(results, "QC", "data_quality_report.csv"), strip.white = TRUE)
  expect_equal(qc$filename, paste0(101:103, "_recording.bin"))
  expect_equal(qc$device.serial.number, rep(42, 3))
  expect_equal(qc$temperature.offset.x, rep(0, 3))
  expect_equal(qc$NFilePagesSkipped, rep(0, 3))
  expect_equal(qc$filehealth_totimp_min, c(NA, 6, NA))
  expect_equal(qc$filehealth_totimp_N, c(NA, 2, NA))
  summary = read.csv(file.path(results, "part2_summary.csv"))
  expect_equal(summary$ID, 101:103)
  expect_false(any(grepl("filehealth", names(summary), fixed = TRUE)))
})
