library(GGIR)
context("g.impute")
test_that("g.impute returns a non-empty dataframe", {
  data(data.getmeta)
  data(data.inspectfile)
  data(data.calibrate)
  IMP = g.impute(M = data.getmeta, I = data.inspectfile)
  expect_equal(length(IMP), 14)
})

test_that("Study dates retain the first epoch when the recording starts at midnight", {
  study_dates = tempfile(fileext = ".csv")
  on.exit(unlink(study_dates), add = TRUE)
  start = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  fixtures = new.env()
  data(list = c("data.getmeta", "data.inspectfile"), package = "GGIR", envir = fixtures)
  M = fixtures$data.getmeta
  M$windowsizes = c(60, 900, 3600)
  M$metashort = data.frame(
    timestamp = POSIXtime2iso8601(start + (0:4319) * 60, tz = "UTC"), ENMO = 0.1
  )
  M$metashort$ENMO[1] = 0.3
  M$metalong = data.frame(
    timestamp = POSIXtime2iso8601(start + (0:287) * 900, tz = "UTC"),
    nonwearscore = 0, clippingscore = 0
  )
  write.csv(data.frame(ID = "A101", start = "2024-01-01", end = "2024-01-02"),
            study_dates, row.names = FALSE)

  result = g.impute(M, fixtures$data.inspectfile, ID = "A101", desiredtz = "UTC",
                    study_dates_file = study_dates, study_dates_dateformat = "%Y-%m-%d",
                    data_masking_strategy = 1, hrs.del.start = 0, hrs.del.end = 0)
  expect_equal(result$rout$r4, c(rep(0, 192), rep(1, 96)))
  expect_equal(result$r5long[1, 1], 0)
  expect_equal(result$metashort$ENMO[1], 0.3)
})
