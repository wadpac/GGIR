test_that("Part 1 skips undersized files and reuses an existing recording milestone", {
  workspace = tempfile("ggir-part1-selection-")
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "input")
  dir.create(datadir, recursive = TRUE)
  small = file.path(datadir, "discard.csv")
  file.create(small)
  metadatadir = file.path(workspace, "output")
  expect_error(g.part1(datadir = datadir, metadatadir = metadatadir, verbose = FALSE),
               "No files to analyse")

  recording = file.path(datadir, "101.gt3x")
  fixture = system.file("testfiles", "actigraph_testfile.gt3x", package = "GGIR", mustWork = TRUE)
  file.copy(fixture, recording)
  run = function(...) {
    g.part1(datadir = datadir, metadatadir = metadatadir, do.cal = FALSE,
            do.parallel = FALSE, minimumFileSizeMB = 0, print.filename = TRUE,
            desiredtz = "UTC", windowsizes = c(60, 240, 240), ...)
  }
  expect_warning(log <- capture.output(run(f0 = NULL, verbose = TRUE)), "discard[.]csv")
  expect_true(any(grepl("File name: 101.gt3x", log, fixed = TRUE)))
  basic = file.path(metadatadir, "meta", "basic")
  expect_identical(list.files(basic), "meta_101.gt3x.RData")

  saved = file.path(basic, "meta_101.gt3x.RData")
  before = readBin(saved, "raw", n = file.info(saved)$size)
  writeLines("This file can no longer be decoded", recording)
  expect_warning(capture.output(run(f0 = 5, f1 = 8, overwrite = FALSE, verbose = TRUE)), "discard[.]csv")
  expect_identical(readBin(saved, "raw", n = file.info(saved)$size), before)
})
