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

test_that("GGIR applies explicit configuration and argument precedence", {
  workspace = tempfile("ggir-config-")
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "recordings")
  metadatadir = file.path(workspace, "output_recordings")
  dir.create(datadir, recursive = TRUE)
  dir.create(metadatadir)
  automatic = file.path(metadatadir, "config.csv")
  explicit = file.path(workspace, "settings.csv")
  settings = data.frame(argument = c("desiredtz", "windowsizes", "do.cal"),
                        value = c("Pacific/Auckland", "c(10,120,240)", "FALSE"))
  write.csv(transform(settings, value = c("UTC", "c(5,60,60)", "FALSE")), automatic,
            row.names = FALSE)
  write.csv(settings, explicit, row.names = FALSE)

  expect_message(g.shell.GGIR(mode = integer(), datadir = datadir, outputdir = workspace,
                              configfile = explicit, do.cal = TRUE, do.report = NULL,
                              f0 = NULL, f1 = NULL, verbose = FALSE), "forward its input")
  config = data.table::fread(automatic)
  expect_equal(config$value[match(settings$argument, config$argument)],
               c("Pacific/Auckland", "c(10,120,240)", "TRUE"))
  expect_equal(config$value[match(c("f0", "f1"), config$argument)], c("1", "0"))

  run = function(...) GGIR(mode = integer(), datadir = datadir, outputdir = workspace,
                           do.report = NULL, verbose = FALSE, ...)
  expect_warning(run(do.cal = TRUE, do.cal = TRUE), "provided more than once[.]")
  expect_warning(run(do.cal = FALSE, do.cal = TRUE), "provided more than once and with inconsistent values")
})
