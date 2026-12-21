library(GGIR)
context("TryCatch errors in sequential mode")
test_that("Test that potential errors found in sequential mode are skipped and logged correctly", {
  skip_on_cran()
  create_test_acc_csv(Nmin = 2*1440)
  corrupt_files = dir(system.file("testfiles", package = "GGIR"), full.names = T)
  fn = c(corrupt_files, "123A_testaccfile.csv")
  desiredtz = "Europe/London"
  dn = "output_test"
  if (file.exists(dn))  unlink(dn, recursive = TRUE)
  minimumFileSizeMB = 0
  #--------------------------------------------
  # run GGIR (this should not trigger error, but log it and inform in console)
  console_log = capture.output(
    GGIR(datadir = fn, outputdir = getwd(), studyname = "test", 
         do.cal = FALSE, do.imp = FALSE,
         do.parallel = FALSE,
         minimumFileSizeMB = minimumFileSizeMB,
         use_trycatch_serial = TRUE)
  )
  #--------------------------------------------
  # Were errors skipped and logged?
  #   - did part 5 run?
  expect_true(any(grepl("^ Part 5", console_log)))
  #   - were errors logged in part 1?
  expect_true(any(grepl("Errors in part 1... for:", console_log)))
  
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  if (file.exists("123A_testaccfile.csv")) unlink("123A_testaccfile.csv")
})

test_that("Part 1 logs a failed input in a subset and applies saved calibration to the next", {
  skip_on_cran()
  on.exit(foreach::registerDoSEQ(), add = TRUE)
  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  recordings = file.path(workspace, c("ignored.gt3x", "invalid.wav", "valid.gt3x"))
  fixture = system.file("testfiles", "actigraph_testfile.gt3x", package = "GGIR", mustWork = TRUE)
  expect_true(all(file.copy(rep(fixture, 2), recordings[c(1, 3)])))
  writeLines("Not an accelerometer recording", recordings[2])
  calibration = file.path(workspace, "calibration.csv")
  write.csv(data.frame(filename = "meta_valid.gt3x.RData",
                       scale.x = 1.01, scale.y = 1, scale.z = 0.99,
                       offset.x = 0.02, offset.y = 0, offset.z = -0.02,
                       temperature.offset.x = 0, temperature.offset.y = 0, temperature.offset.z = 0,
                       meantempcal = 25, cal.error.start = 0.04, cal.error.end = 0.01,
                       QCmessage = "Saved calibration", n.10sec.windows = 40,
                       n.hours.considered = 1, use.temperature = FALSE),
            calibration, row.names = FALSE)
  parallel = isTRUE(parallel::detectCores() >= 4) &&
    length(find.package("GGIR", lib.loc = .libPaths(), quiet = TRUE)) > 0
  metadatadir = file.path(workspace, "output")
  log = capture.output(g.part1(datadir = recordings, metadatadir = metadatadir, f0 = 2, f1 = 3,
                               do.parallel = parallel, maxNcores = 2, use_trycatch_serial = TRUE,
                               do.cal = FALSE, backup.cal.coef = calibration, desiredtz = "UTC",
                               minimumFileSizeMB = 0, windowsizes = c(60, 240, 240)))

  expected = if (parallel) "Errors and warnings for invalid.wav" else "- invalid.wav:"
  expect_true(any(grepl(expected, log, fixed = TRUE)))
  basic = file.path(metadatadir, "meta", "basic")
  expect_equal(list.files(basic), "meta_valid.gt3x.RData")
  recorded = new.env()
  load(file.path(basic, "meta_valid.gt3x.RData"), envir = recorded)
  expect_equal(recorded$C$scale, c(1.01, 1, 0.99))
  expect_equal(recorded$C$offset, c(0.02, 0, -0.02))
  expect_equal(recorded$C$cal.error.end, 0.01)
  expect_gt(nrow(recorded$M$metashort), 0)
})
