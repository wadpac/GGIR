test_that("GGIR validates inputs before processing", {
  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "recordings")
  dir.create(datadir)

  expect_error(GGIR(outputdir = workspace), "datadir is not specified")
  expect_error(GGIR(datadir = datadir), "outputdir is not specified")
  expect_error(GGIR(mode = 1, datadir = file.path(workspace, "missing"), outputdir = workspace),
               "datadir does not exist")
  expect_error(GGIR(mode = integer(0), datadir = datadir,
                    outputdir = file.path(workspace, "missing")), "outputdir does not exist")
  expect_error(GGIR(mode = integer(0), datadir = datadir, outputdir = workspace,
                    configfile = file.path(workspace, "missing.csv")), "configfile does not exist")
  expect_error(GGIR(mode = integer(0), datadir = datadir, outputdir = file.path(datadir, "nested")),
               "outputdir should NOT equal or be a subdirectory")

  input = file.path(datadir, "participant.csv")
  file.create(input)
  expect_error(GGIR(mode = integer(0), datadir = input, outputdir = workspace),
               "studyname must be specified")
})
