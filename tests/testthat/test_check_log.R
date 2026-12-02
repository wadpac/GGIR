library(GGIR)
context("check_log")

test_that("check_log coerces fread IDate date columns to character", {
  # data.table::fread() auto-parses ISO-format dates as IDate when reading a
  # study dates file, which previously broke the text-based date checks.
  log = data.frame(ID = "123A",
                   start = data.table::as.IDate("2016-06-24"),
                   end = data.table::as.IDate("2016-06-25"),
                   stringsAsFactors = FALSE)
  expect_s3_class(log$start, "IDate")

  out = check_log(log, dateformat = "%Y-%m-%d", colid = 1, datecols = 2:3,
                  logPath = "study_dates_file.csv", logtype = "study dates log")

  expect_type(out$start, "character")
  expect_type(out$end, "character")
  expect_equal(out$start, "2016-06-24")
  expect_equal(out$end, "2016-06-25")
})

test_that("Diary validation normalises separators and rejects inconsistent date fields", {
  log = data.frame(ID = c("101", "102", ""), date = c("2024/01/02", "2024/01/03", "junk"),
                   work = c(".", "09:00:00", ""))
  validate = function(x) check_log(x, dateformat = "%Y-%m-%d", datecols = NULL,
                                   logPath = "activity.csv", logtype = "activity log")
  result = validate(log)
  expect_equal(result$ID, c("101", "102"))
  expect_equal(result$date, c("2024-01-02", "2024-01-03"))
  expect_equal(result$work, c("", "09:00:00"))

  log$date[2] = "03/01/24"
  expect_error(validate(log), "Different date formats.*qwindow_dateformat")
})
