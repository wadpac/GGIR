test_that("Part 2 reports retain recording-level QC across mixed device formats", {
  metadatadir = tempfile("ggir-part2-report-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  basic = file.path(metadatadir, "meta", "basic")
  part2 = file.path(metadatadir, "meta", "ms2.out")
  qc_path = file.path(metadatadir, "results", "QC")
  dir.create(basic, recursive = TRUE)
  dir.create(part2)
  dir.create(qc_path, recursive = TRUE)

  write_recording = function(filename, id, brand, corrupt = FALSE, filehealth = NULL) {
    I = list(monn = brand, monc = MONITOR$ACTIGRAPH, header = "no header")
    if (!corrupt) I$sf = 30
    M = list(filecorrupt = corrupt, filetooshort = FALSE,
             metalong = data.frame(temperaturemean = c(26, 28, 99)))
    C = list(use.temp = FALSE, scale = rep(1, 3), offset = rep(0, 3), nhoursused = 2,
             QCmessage = "calibration disabled")
    milestone = paste0(filename, ".RData")
    save(I, M, C, file = file.path(basic, paste0("meta_", milestone)))
    if (!corrupt) {
      SUM = list(summary = data.frame(ID = id, filename = filename),
                 daysummary = data.frame(ID = id, filename = filename,
                                         calendar_date = "2024-01-01T00:00:00+0000"))
      SUM$summary$filehealth_missing = filehealth
      IMP = list(windowsizes = c(5, 900, 900))
      save(SUM, IMP, file = file.path(part2, milestone))
    }
  }

  write_recording("P01.csv", "P01", "actigraph")
  write_recording("P02.cwa", "P02", "axivity", filehealth = 5)
  write_recording("P03.gt3x", "P03", "actigraph", corrupt = TRUE)
  write_recording("P04.csv", "P04", "actigraph")
  g.report.part2(metadatadir, f0 = 1, f1 = 10,
                 params_output = list(sep_reports = ",", dec_reports = "."),
                 verbose = FALSE, desiredtz = "UTC")

  qc = read.csv(file.path(qc_path, "data_quality_report.csv"))
  summary = read.csv(file.path(metadatadir, "results", "part2_summary.csv"))
  expect_identical(qc$filename, c("P01.csv", "P02.cwa", "P03.gt3x", "P04.csv"))
  expect_identical(qc$file.corrupt, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(qc$filehealth_missing, c(NA, 5, NA, NA))
  expect_equal(qc$mean.temp, rep(27, 4))
  expect_equal(qc$NFilePagesSkipped, rep(0, 4))
  expect_identical(summary$ID, c("P01", "P02", "P04"))
  expect_false("filehealth_missing" %in% names(summary))
})
