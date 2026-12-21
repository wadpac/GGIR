library(GGIR)
context("g.sibreportc")
test_that("g.sibreport creates expected object", {
  ts = data.frame(sibdetection = c(0, 0, 1, 1, 1, 0, 0),
                  diur = rep(0, 7),
                  time = seq(as.POSIXlt(x = "2021-3-3 15:00:00", tz = "Europe/Amsterdam"),
                             as.POSIXlt(x = "2021-3-3 15:06:00", tz = "Europe/Amsterdam"),
                             by = 60),
                  ACC = 1:7, angle = 7:1)
  ID = 12345
  epochlength  = 60
  nonwearlog = data.frame(ID = rep(ID, 5),
                          date = seq(as.Date("2021-3-3"), as.Date("2021-3-7"), by = 1),
                          nonwear1 = rep("15:00:00", 5),
                          nonwear2 = rep("15:30:00", 5))
  naplog = data.frame(ID = rep(ID, 2),
                      date = seq(as.Date("2021-3-3"),as.Date("2021-3-4"), by = 1),
                      nonwear1 = rep("13:00:00", 2),
                      nonwear2 = rep("13:30:00", 2))
  
  logs_diaries = list(sleeplog = c(), nonwearlog = nonwearlog, 
                      naplog = naplog, dateformat = "%Y-%m-%d")
  
  SIBREPORT = g.sibreport(ts, ID, epochlength, logs_diaries)
  
  expect_equal(nrow(SIBREPORT), 8)
  expect_equal(mean(SIBREPORT$duration, na.rm = TRUE), 26.625)
  expect_equal(mean(SIBREPORT$mean_acc_1min_before, na.rm = TRUE), 2)
  expect_equal(mean(SIBREPORT$mean_acc_1min_after, na.rm = TRUE), 6)
  expect_equal(format(SIBREPORT$start[8]), "2021-03-03 15:02:00")
  expect_equal(format(SIBREPORT$end[8]), "2021-03-03 15:04:00")
})

test_that("Diary reports retain intervals without imputation codes and handle midnight", {
  tz = "UTC"
  ID = 101
  ts = data.frame(time = as.POSIXct("2024-01-02 02:00:00", tz = tz) + (0:4) * 60,
                  diur = 0, sibdetection = 0, ACC = 0)
  dates = as.Date(c("2024-01-01", "2024-01-02"))
  diaries = list(
    sleeplog = data.frame(ID = ID, night = 1:2, sleeponset = c("02:00:00", "23:00:00"),
                          sleepwake = c("07:00:00", "06:00:00")),
    bedlog = data.frame(ID = ID, night = 1:2, inbed = c("00:00:00", "22:30:00"),
                       outbed = c("07:30:00", "06:30:00")),
    nonwearlog = data.frame(ID = ID, date = dates[1], start = "23:30:00", end = "00:00:00"),
    imputecodelog = data.frame(ID = ID, date = dates[1], imputecode = "2"),
    dateformat = "%Y-%m-%d"
  )
  result = g.sibreport(ts, ID, epochlength = 60, logs_diaries = diaries, desiredtz = tz)
  sleep = result[result$type == "sleeplog", ]
  bed = result[result$type == "bedlog", ]
  nonwear = result[result$type == "nonwear", ]
  expect_equal(nrow(result), 5)
  expect_equal(sleep$start, as.POSIXct(c("2024-01-02 02:00:00", "2024-01-02 23:00:00"), tz = tz))
  expect_equal(bed$start, as.POSIXct(c("2024-01-02 00:00:00", "2024-01-02 22:30:00"), tz = tz))
  expect_equal(as.character(sleep$imputecode), c("2", NA))
  expect_equal(as.character(bed$imputecode), c("2", NA))
  expect_equal(nonwear$end, as.POSIXct("2024-01-02 00:00:00", tz = tz))
  expect_equal(nonwear$duration, 30)
})
