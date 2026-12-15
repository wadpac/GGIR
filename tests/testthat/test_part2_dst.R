test_that("Part 2 keeps observed time separate from standardised days at DST transitions", {
  tz = "Europe/Amsterdam"
  cases = list(spring = c("2024-03-30", "2024-03-31", 23),
               autumn = c("2024-10-26", "2024-10-27", 25))
  myfun = list(colnames = "activity_type", reporttype = "type", outputtype = "character")

  for (case in cases) {
    timestamps = seq(as.POSIXct(paste(case[1], "00:00:00"), tz = tz),
                     as.POSIXct(paste(case[2], "23:59:00"), tz = tz), by = "min")
    signals = data.frame(ENMO = rep(0.1, length(timestamps)),
                         activity_type = factor(rep("walk", length(timestamps))))
    summary = analyse_minute_epochs(timestamps, signals, tz = tz, myfun = myfun)

    expect_equal(as.numeric(summary[["N hours"]]), c(24, as.numeric(case[3])))
    expect_equal(as.numeric(summary[["ExtFunType_tot_activity_type_walk_0-24hr"]]),
                 c(1440, min(24, as.numeric(case[3])) * 60))
  }
})
