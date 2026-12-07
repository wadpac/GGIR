test_that("Part 4 attaches Part 5 sleep measures to the matching recording and night", {
  metadatadir = tempfile("ggir-repeat-sleep-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  ms3 = file.path(metadatadir, "meta", "ms3.out")
  ms5 = file.path(metadatadir, "meta", "ms5.out")
  results = file.path(metadatadir, "results")
  dir.create(ms3, recursive = TRUE)
  dir.create(ms5)
  dir.create(file.path(results, "QC"), recursive = TRUE)
  ID = "A101"
  desiredtz_part1 = "UTC"
  recordings = c("first", "second", "third", "fourth")
  dates = as.Date("2024-01-01") + c(0, 7, 14, 21)
  for (i in seq_along(recordings)) {
    sib.cla.sum = data.frame(
      night = 1, definition = "T5A5", nsib.periods = 1, sib.period = 1,
      fraction.night.invalid = 0, sib.onset.time = paste0(dates[i], "T22:00:00+0000"),
      sib.end.time = paste0(dates[i] + 1, "T07:00:00+0000")
    )
    save(ID, desiredtz_part1, sib.cla.sum,
         file = file.path(ms3, paste0(recordings[i], ".RData")))
  }
  g.part4(metadatadir = metadatadir, f0 = 1, f1 = length(recordings), def.noc.sleep = c(21, 8),
          excludefirstlast = FALSE, do.visual = FALSE, verbose = FALSE)

  output = data.frame(ID = ID, window = "MM", night_number = 1,
                      nonwear_perc_spt = 99, ACC_spt_mg = 99)
  save(output, file = file.path(ms5, "first.RData"))
  output$window = "WW"
  output$nonwear_perc_spt = 50
  output$ACC_spt_mg = 12
  save(output, file = file.path(ms5, "third.RData"))
  output = rbind(output, output)
  output$nonwear_perc_spt = c(25, 30)
  output$ACC_spt_mg = c(8, 11)
  save(output, file = file.path(ms5, "second.RData"))

  g.report.part4(metadatadir = metadatadir, f0 = 1, f1 = length(recordings), verbose = FALSE,
                 params_sleep = load_params("sleep")$params_sleep,
                 params_output = load_params("output")$params_output)
  nights = read.csv(file.path(results, "QC", "part4_nightsummary_sleep_full.csv"),
                    colClasses = c(ID = "character"))
  expect_identical(names(nights)[1:2], c("ID", "night"))
  expect_identical(tail(names(nights), 3), c("window", "nonwear_perc_spt", "ACC_spt_mg"))
  expect_equal(nrow(nights), length(recordings))
  nights = nights[match(recordings, nights$filename), ]
  expect_equal(nights$ID, rep(ID, length(recordings)))
  expect_equal(nights$night, rep(1, length(recordings)))
  expect_equal(nights$nonwear_perc_spt, c(NA, 25, 50, NA))
  expect_equal(nights$ACC_spt_mg, c(NA, 8, 12, NA))
})
