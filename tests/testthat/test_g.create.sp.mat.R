library(GGIR)
context("g.create.sp.mat calendar date")
test_that("calendar_date is assigned to the night that starts at noon", {
  old_tz = Sys.getenv("TZ", unset = NA_character_)
  on.exit({
    if (is.na(old_tz)) {
      Sys.unsetenv("TZ")
    } else {
      Sys.setenv(TZ = old_tz)
    }
  }, add = TRUE)
  # system timezone with daylight saving time
  Sys.setenv(TZ = "Europe/Madrid")
  get_date = function(onsets, daysleep) {
    nsp = length(onsets)
    sleepdet.t = data.frame(sib.period = 1:nsp,
                            sib.onset.time = onsets,
                            sib.end.time = format(as.POSIXct(onsets) + 1800))
    spo = data.frame(nb = numeric(nsp), start = numeric(nsp), end = numeric(nsp),
                     overlapGuider = numeric(nsp), def = character(nsp))
    g.create.sp.mat(nsp, spo, sleepdet.t, daysleep = daysleep)$calendar_date
  }
  
  # normal night, sibs on both sides of midnight
  expect_equal(get_date(c("2023-06-14 23:10:00", "2023-06-15 03:00:00"), FALSE), "14/6/2023")
  
  # normal night, all sibs after midnight
  expect_equal(get_date(c("2023-06-15 01:10:00", "2023-06-15 03:00:00"), FALSE), "14/6/2023")
  
  # Saturday to Sunday night
  expect_equal(get_date(c("2023-06-18 01:10:00", "2023-06-18 03:00:00"), FALSE), "17/6/2023")
  
  # daysleeper night with all sibs between noon and 6pm of the first day
  expect_equal(get_date(c("2023-06-14 13:10:00", "2023-06-14 15:30:00"), TRUE), "14/6/2023")
  
  # daysleeper night with sibs on both days
  expect_equal(get_date(c("2023-06-14 13:10:00", "2023-06-15 05:30:00"), TRUE), "14/6/2023")
  
  # night of the spring DST change (Sunday has 23 hours), single sib after midnight
  expect_equal(get_date("2023-03-27 00:20:00", FALSE), "26/3/2023")
  
  # night of the autumn DST change (Sunday has 25 hours)
  expect_equal(get_date("2023-10-30 00:20:00", FALSE), "29/10/2023")
})
