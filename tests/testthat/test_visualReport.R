test_that("visual reports include sensor data and skip recordings with insufficient valid data", {
  metadatadir = tempfile()
  dir.create(metadatadir)
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  thresholds = "40_100_400"
  milestones = file.path(metadatadir, "meta", "ms5.outraw")
  recordings = file.path(milestones, thresholds)
  dir.create(recordings, recursive = TRUE)
  dir.create(file.path(metadatadir, "results"))
  write.csv(data.frame(class_id = 1:3,
                       class_name = c("spt_sleep", "day_IN_bts_30", "day_LIG_unbt")),
            file.path(milestones, "behavioralcodes.csv"), row.names = FALSE)

  start = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  minute = 0:(48 * 60 - 1)
  hour = (minute %/% 60) %% 24
  asleep = hour < 6 | hour >= 22
  mdat = data.frame(
    timestamp = start + minute * 60, timenum = as.numeric(start) + minute * 60,
    window = 1L + minute %/% (24 * 60), ACC = ifelse(asleep, 0, 60),
    class_id = ifelse(asleep, 1L, ifelse(hour < 12, 2L, 3L)),
    SleepPeriodTime = as.integer(asleep), invalidepoch = as.integer(minute < 1440 | hour == 12),
    sibdetection = ifelse(hour == 10, 1L, ifelse(hour == 14, 2L, 0L)), guider = 1L,
    anglex = 20 * sin(minute), angley = 20 * cos(minute), anglez = ifelse(asleep, 0, 70),
    lightpeak = ifelse(asleep, 0, 5000), temperature = ifelse(asleep, 26, 29),
    step_count = ifelse(hour == 16, 90, 0), marker = as.integer(minute == 2000),
    selfreported = factor(ifelse(asleep, "sleeplog+bedlog", "none")), diaryImputationCode = 1L,
    ExtFunType_posture_Sit_s = ifelse(hour < 12, 60, 0),
    ExtFunType_posture_Stand_s = ifelse(hour >= 12, 60, 0)
  )
  full_recording = mdat
  save(mdat, file = file.path(recordings, "full.RData"))
  mdat = full_recording[minute < 1440, ]
  save(mdat, file = file.path(recordings, "invalid.RData"))
  mdat = full_recording[minute >= 1900 & minute < 2140, ]
  save(mdat, file = file.path(recordings, "short.RData"))

  output = load_params("output")$params_output
  output$visualreport_hrsPerRow = 24
  output$visualreport_validcrit = 0.75
  reportdir = file.path(metadatadir, "results", "file summary reports")
  expect_message(visualReport(metadatadir = metadatadir, f0 = 1, f1 = 3, verbose = FALSE,
                              part6_threshold_combi = thresholds, params_output = output,
                              params_general = list(desiredtz = "UTC", do.parallel = FALSE),
                              params_sleep = list(loglocation = "diary.csv")),
                 "Recording invalid skipped.*valid")

  expect_false(file.exists(file.path(reportdir, "report_invalid.pdf")))
  expect_true(all(file.info(file.path(reportdir, c("report_full.pdf", "report_short.pdf")))$size > 0))

  mdat = full_recording
  mdat$strides = mdat$step_count / 2
  save(mdat, file = file.path(recordings, "night.RData"))
  output$visualreport_focus = "night"
  visualReport(metadatadir = metadatadir, f0 = 3, f1 = 3, verbose = FALSE,
               part6_threshold_combi = thresholds, params_output = output,
               params_general = list(desiredtz = "UTC", do.parallel = FALSE),
               myfun = list(colnames = c("strides", "posture"), reporttype = c("event", "type")))
  expect_true(file.info(file.path(reportdir, "report_night.pdf"))$size > 0)

  installed = find.package("GGIR", lib.loc = .libPaths(), quiet = TRUE)
  if (isTRUE(parallel::detectCores() >= 4) && length(installed) > 0 &&
      identical(normalizePath(installed[1]), normalizePath(getNamespaceInfo("GGIR", "path")))) {
    on.exit(foreach::registerDoSEQ(), add = TRUE)
    reports = file.path(reportdir, c("report_full.pdf", "report_short.pdf", "report_night.pdf"))
    unlink(reports)
    output$visualreport_focus = "day"
    log = capture.output(visualReport(
      metadatadir = metadatadir, f0 = 1, f1 = 0, verbose = TRUE,
      part6_threshold_combi = thresholds, params_output = output,
      params_general = list(desiredtz = "UTC", do.parallel = TRUE, maxNcores = 2L)
    ))
    expect_true(any(grepl("Busy processing", log, fixed = TRUE)))
    expect_true(all(file.info(reports)$size > 0))
    expect_false(file.exists(file.path(reportdir, "report_invalid.pdf")))
  }
})
