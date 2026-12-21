test_that("explicit input paths are returned in the supplied order", {
  directory = tempfile()
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  paths = file.path(directory, c("second.CWA", "first.cwa"))
  file.create(paths)

  result = datadir2fnames(datadir = paths, filelist = TRUE)

  expect_identical(result$fnames, c("second.CWA", "first.cwa"))
  expect_identical(result$fnamesfull, paths)
})

test_that("Movisens discovery returns recordings and warns about missing acc.bin", {
  directory = tempfile()
  recording = file.path(directory, "study[1]", "recording")
  missing = file.path(directory, "missing-accelerometer[")
  dir.create(recording, recursive = TRUE)
  dir.create(missing)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  accelerometer = file.path(recording, "acc.bin")
  file.create(accelerometer, file.path(recording, "unisens.xml"))

  expect_warning(result <- datadir2fnames(datadir = directory, filelist = TRUE),
                 "do not contain the acc\\.bin.*missing-accelerometer")

  expect_identical(result$fnames, "recording")
  expect_identical(result$fnamesfull, accelerometer)
})
