test_that("Part 5 reports fixed-time segments and filters incomplete recording days", {
  workspace = tempfile("ggir-segments-")
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "recordings")
  nested = file.path(datadir, "clinic")
  dir.create(nested, recursive = TRUE)
  filename = "101_recording.bin"
  file.create(file.path(nested, filename))
  metadatadir = file.path(workspace, "output_recordings")
  basic = file.path(metadatadir, "meta", "basic")
  dir.create(basic, recursive = TRUE)
  dir.create(file.path(metadatadir, "results", "QC"), recursive = TRUE)

  fixtures = new.env()
  data(list = c("data.getmeta", "data.inspectfile", "data.calibrate"), package = "GGIR", envir = fixtures)
  M = fixtures$data.getmeta
  I = fixtures$data.inspectfile
  I$filename = filename
  C = fixtures$data.calibrate
  desiredtz_part1 = "UTC"
  names(M$metashort)[names(M$metashort) == "angle"] = "anglez"
  for (series in c("metashort", "metalong")) {
    epoch_size = M$windowsizes[if (series == "metashort") 1 else 2]
    one_day = M[[series]][seq_len(86400 / epoch_size), ]
    first_day = as.POSIXct(one_day$timestamp, tz = "UTC")
    M[[series]] = do.call(rbind, lapply(0:2, function(day) {
      one_day$timestamp = POSIXtime2iso8601(first_day + day * 86400, tz = "UTC")
      one_day
    }))
  }
  save(M, I, C, desiredtz_part1, file = file.path(basic, paste0("meta_", filename, ".RData")))
  GGIR(mode = 2:4, datadir = datadir, outputdir = workspace, do.report = c(),
       idloc = 2, desiredtz = "UTC", do.parallel = FALSE, verbose = FALSE,
       includedaycrit = 0, includenightcrit = 0, excludefirstlast = FALSE,
       do.part2.png = FALSE, visualreport = FALSE)
  expect_warning(GGIR(mode = 5, datadir = datadir, outputdir = workspace, do.report = 5,
                      idloc = 2, desiredtz = "UTC", do.parallel = FALSE, verbose = FALSE,
                      qwindow = c(9, 17), storefolderstructure = TRUE,
                      includedaycrit = c(0, 3), includenightcrit = 0, excludefirstlast = FALSE,
                      includedaycrit.part5 = 3, includenightcrit.part5 = 2,
                      excludefirstlast.part5 = TRUE, do.part2.png = FALSE, visualreport = FALSE),
                 "includedaycrit.part5 has changed")

  reports = file.path(metadatadir, "results")
  daily = read.csv(file.path(reports, "part5_daysummary_MM_L40M100V400_T5A5.csv"))
  segments = read.csv(file.path(reports, "part5_daysummary_MMsegment_L40M100V400_T5A5.csv"))
  expect_equal(daily$calendar_date, c("2013-11-15", "2013-11-16"))
  expect_true("MMsegment2" %in% segments$window)
  expect_true(all(daily$calendar_date %in% segments$calendar_date))
  expect_equal(unique(segments$foldername), "clinic")
})
