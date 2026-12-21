test_that("CSV recording headers are parsed in the device time zone", {
  old_locale = Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", old_locale), add = TRUE)
  Sys.setlocale("LC_TIME", "C")
  old_options = list(warn = getOption("warn"), digits.secs = getOption("digits.secs"))
  on.exit(options(old_options), add = TRUE)
  filename = tempfile(fileext = ".csv")
  on.exit(unlink(filename), add = TRUE)
  cases = data.frame(format = c("yyyy-MM-dd", "dd-MMM-yyyy", "MMM-dd-yy", "d.M.yy"),
                     date = c("2024-01-02", "02-Jan-2024", "Jan-02-24", "2.1.24"))
  expected = as.POSIXct("2024-01-02 12:34:56", tz = "Pacific/Auckland")

  for (i in seq_len(nrow(cases))) {
    writeLines(c(paste("Date Format", cases$format[i]), "Metadata", "Start Time 12:34:56",
                 paste("Start Date", cases$date[i]), rep("Other metadata", 6)), filename)
    start = g.getstarttime(filename, data.frame(), MONITOR$ACTIGRAPH, FORMAT$CSV,
                           desiredtz = "UTC", configtz = "Pacific/Auckland")
    expect_equal(as.numeric(start), as.numeric(expected))
    expect_equal(format(start, "%Y-%m-%d %H:%M:%S", tz = "UTC"), "2024-01-01 23:34:56")
  }
})

test_that("missing start fields are reported for a CSV recording", {
  filename = tempfile(fileext = ".csv")
  on.exit(unlink(filename), add = TRUE)
  writeLines(c("Date Format yyyy-MM-dd", "Metadata", "Start Date 2024-01-02",
               rep("Other metadata", 7)), filename)
  expect_error(g.getstarttime(filename, data.frame(), MONITOR$VERISENSE, FORMAT$CSV,
                             desiredtz = "UTC"), "Start Time not found")

  writeLines(c("Date Format yyyy-MM-dd", "Metadata", "Start Time 12:34:56",
               rep("Other metadata", 7)), filename)
  expect_error(g.getstarttime(filename, data.frame(), MONITOR$VERISENSE, FORMAT$CSV,
                             desiredtz = "UTC"), "Start Date not found")
})
