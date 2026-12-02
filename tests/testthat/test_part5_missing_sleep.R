test_that("Part 5 fills consecutive missing nights and distinguishes usable diary entries", {
  sleep = data.frame(
    ID = "101", night = c(1, 4), calendar_date = c("28/2/2024", "2/3/2024"),
    wakeup = 31, sleeponset = 22, guider_inbedStart = 22, guider_inbedEnd = 31,
    sleeponset_ts = "22:00:00", wakeup_ts = "07:00:00", daysleeper = 0,
    acc_available = 1, sleeplog_used = 0, guider = "HDCZA", cleaningcode = 0
  )
  diary = data.frame(ID = "101", night = 2:3,
                     sleeponset = c("07:00:00", "22:00:00"), sleepwake = c("37:05:00", NA))
  completed = g.part5.fixmissingnight(sleep, diary, ID = "101")
  expect_equal(completed$night, 1:4)
  expect_equal(completed$calendar_date, c("28/2/2024", "29/2/2024", "1/3/2024", "2/3/2024"))
  expect_equal(completed$acc_available, c(1, 0, 0, 1))
  expect_equal(completed$cleaningcode, c(0, 5, 5, 0))
  expect_equal(completed$guider, c("HDCZA", "sleeplog", "nosleeplog_accnotworn", "HDCZA"))
  expect_equal(completed$sleeplog_used, c(0, 1, 0, 0))
  expect_equal(completed$daysleeper, c(0, 1, 0, 0))
  expect_equal(completed$guider_inbedStart[2:3], c(7, NA))
  expect_equal(completed$guider_inbedEnd[2:3], c(37 + 5/60, NA))
  expect_equal(completed$wakeup_ts[2:3], c("37:05:00", NA))
})

test_that("Part 5 reconstructs the first wake from a diary, estimate, or next day", {
  ts = data.frame(diur = c(rep(0, 31), rep(1, 8), rep(0, 9)),
                  guider = "unknown", sibdetection = 0, nonwear = 0)
  ts$sibdetection[6] = 1
  sleep = data.frame(sleeponset = 22, wakeup = 31)
  diary = data.frame(ID = "101", night = 1, sleeponset = "22:00:00", sleepwake = "07:00:00")
  with_diary = g.part5.addfirstwake(ts, sleep, c(1, 25), diary, "101", 1, SPTE_end = 31)
  expect_equal(which(with_diary$guider == "sleeplog"), 1:6)
  expect_equal(which(with_diary$diur == 1), c(1:6, 32:39))

  diary$sleepwake = ""
  fallback = g.part5.addfirstwake(ts, sleep, c(1, 25), diary, "101", 1, SPTE_end = c(NA, 31))
  expect_equal(which(fallback$guider == "part3_estimate"), 1:6)
  expect_equal(fallback$diur, with_diary$diur)

  ts$sibdetection = 0
  next_day = g.part5.addfirstwake(ts, sleep, c(1, 25), NULL, "101", 1, SPTE_end = 0)
  expect_equal(which(next_day$diur == 1), c(1:15, 32:39))
  expect_equal(next_day$guider, ts$guider)
})
