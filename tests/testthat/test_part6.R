library(GGIR)
context("g.part6")

part6_class_names = c("spt_sleep", "spt_wake_IN", "spt_wake_LIG", "spt_wake_MOD",
                      "spt_wake_VIG", "day_IN_unbt", "day_LIG_unbt", "day_MOD_unbt",
                      "day_VIG_unbt", "day_MVPA_bts_10", "day_IN_bts_30",
                      "day_IN_bts_10_30", "day_LIG_bts_10")

test_that("Part 6 with household co-analysis", {

  # Create test files for household co-analysis
  metadatadir = tempfile("ggir-part6-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  part6_threshold_combi = "40_120_400"
  dn = paste0(metadatadir, "/meta/ms5.outraw/", part6_threshold_combi)
  if (!dir.exists(dn)) dir.create(path = dn, recursive = TRUE)
  dn2 = paste0(metadatadir, "/meta/basic")
  if (!dir.exists(dn2)) dir.create(path = dn2, recursive = TRUE)
  data(data.metalong)
  M = data.metalong
  save(M, file = paste0(dn2, "/meta_800-900-001_left wrist.bin.RData"))
  save(M, file = paste0(dn2, "/meta_800-900-002_left wrist.bin.RData"))
  save(M, file = paste0(dn2, "/meta_800-900-003_left wrist.bin.RData"))
  
  
  # Update parameters to align with datset
  params_general = load_params(topic = "general")$params_general
  params_general[["desiredtz"]] = "America/Curacao"
  params_phyact = load_params(topic = "phyact")$params_phyact
  params_phyact[["part6_threshold_combi"]] = part6_threshold_combi
  thresholds = as.numeric(unlist(strsplit(part6_threshold_combi, "_")))
  params_phyact[["threshold.lig"]] = thresholds[1]
  params_phyact[["threshold.mod"]] = thresholds[2] 
  params_phyact[["threshold.vig"]] = thresholds[3]
  params_247 = load_params(topic = "247")$params_247
  params_247[["part6HCA"]] = TRUE
  
  # Use time shifts to simulate three household members
  data(data.ts)
  mdat = data.ts
  
  Lnames = part6_class_names
  
  mdat$timenum = mdat$timenum - (5 * 60) 
  mdat$timestamp = as.POSIXct(mdat$timenum, tz =  params_general[["desiredtz"]], origin = "1970-01-01")
  filename = "800-900-001_left wrist.bin"
  save(mdat, filename, Lnames, file = paste0(dn, "/800-900-001_left wrist.RData"))
  mdat$timenum = mdat$timenum + (7 * 60)
  mdat$timestamp = as.POSIXct(mdat$timenum, tz =  params_general[["desiredtz"]], origin = "1970-01-01")
  filename = "800-900-002_left wrist.bin"
  save(mdat, filename, Lnames, file = paste0(dn, "/800-900-002_left wrist.RData"))
  mdat$timenum = mdat$timenum + (14 * 60)
  mdat$timestamp = as.POSIXct(mdat$timenum, tz =  params_general[["desiredtz"]], origin = "1970-01-01")
  filename = "800-900-003_left wrist.bin"
  save(mdat, filename, Lnames, file = paste0(dn, "/800-900-003_left wrist.RData"))
  mdat_file3 = mdat
  
  # Run household co-analysis  
  g.part6(metadatadir = metadatadir,
          params_general = params_general,
          params_phyact = params_phyact,
          params_247 = params_247, verbose = FALSE)
  
  # Check aligned time series output file
  path_to_ts = paste0(metadatadir, "/results/part6HouseholdCoAnalysis/alignedTimeseries/timeseries_HID_900.RData")
  expect_true(file.exists(path_to_ts))
  load(path_to_ts)
  TS = alignedTimeseries
  expect_equal(nrow(TS), 10032)
  expect_equal(ncol(TS), 43)
  expect_equal(sum(TS$ACC.001[1000:1200]), 840.91)
  expect_equal(sum(TS$lightmean.001[1000:1200]), 1.166)
  expect_equal(sum(TS$ACC.002[2000:2300]), 7731.019)
  expect_equal(sum(TS$lightmean.002[2000:2300]), 2223.294, tolerance = 0.002)
  
  # Check pairwise comparisons
  path_to_pairwisecomp = paste0(metadatadir, "/results/part6HouseholdCoAnalysis/pairwise_summary_all_housholds.csv")
  expect_true(file.exists(path_to_pairwisecomp))
  PC = read.csv(path_to_pairwisecomp)
  expect_equal(nrow(PC), 18)
  expect_equal(ncol(PC), 41)
  expect_equal(PC$Npairs, rep(3, 18))
  expect_equal(sum(PC$wakeup_acc_1_before_2_mg), 171.863)
  expect_equal(PC$wakeup_time1[c(1, 8, 16)], c("01:35:00", "02:58:00", "03:39:00"))
  expect_equal(sum(PC$day_Kappa_active), 5.091)
  
  #===================================================================
  # For circadian rhythm analysis we set one window to invalid
  mdat_file3$invalid_wakinghours[which(mdat_file3$window == 4)] = 100 # set one window to invalid
  mdat_file3$invalid_sleepperiod[which(mdat_file3$window == 4)] = 100 # set one window to invalid
  mdat_file3$invalid_fullwindow[which(mdat_file3$window == 4)] = 100 # set one window to invalid
  mdat_file3$ACC[which(mdat$window == 3)] = NA # set one window to invalid
  mdat = mdat_file3
  filename = "800-900-003_left wrist.bin"
  save(mdat, filename, Lnames, file = paste0(dn, "/800-900-003_left wrist.RData"))
  
  # Run Circadian rhythm analysis with default window
  params_247[["part6HCA"]] = FALSE
  params_general[["do.parallel"]] = FALSE
  params_general[["overwrite"]] = TRUE
  params_general[["idloc"]] = 2
  params_247[["part2CR"]] = TRUE
  params_247[["part6CR"]] = TRUE
  params_247[["part6Window"]] = c("start", "end")
  params_cleaning = load_params(topic = "cleaning")$params_cleaning
  g.part6(metadatadir = metadatadir,
          params_general = params_general,
          params_phyact = params_phyact,
          params_247 = params_247,
          params_cleaning = params_cleaning,
          f0 = 1, f1 = 3,
          verbose = FALSE)
  path_to_ms6 = paste0(metadatadir, "/meta/ms6.out/800-900-003_left wrist.RData")
  expect_true(file.exists(path_to_ms6))
  
  load(path_to_ms6)
  expect_equal(ncol(output_part6), 50)
  expect_equal(output_part6$starttime, "2022-06-02 03:16:00")
  expect_equal(output_part6$cosinor_mes, 2.471082, tolerance = 0.00001)
  expect_equal(output_part6$cosinorExt_minimum, 1.302779, tolerance = 0.00001)
  expect_equal(output_part6$cosinorExt_MESOR, 2.171, tolerance = 0.00001)
  expect_equal(sum(output_part6[5:27]), 620.6144, tolerance = 0.0001)
  expect_equal(output_part6$SleepRegularityIndex2, 95.87223, tolerance = 0.0001)
  expect_equal(output_part6$SleepRegularityIndex2_Ndaypairs, 4)

  params_output = load_params(topic = "output")$params_output
  g.report.part6(metadatadir = metadatadir, f0 = 1, f1 = 3,
                 params_cleaning = params_cleaning, params_output = params_output,
                 verbose = FALSE)
  report = read.csv(file.path(metadatadir, "results", "part6_summary.csv"))
  expect_equal(report$filename, sprintf("800-900-%03d_left wrist.bin", 1:3))
  expect_equal(report$ID, sprintf("800-900-%03d", 1:3))
  expect_equal(report$cosinor_mes[3], round(output_part6$cosinor_mes, 3))
  
  # Run Circadian rhythm analysis with non-default window
  params_247[["part6Window"]] = c("W2", "W-1") # second wake till last wake
  g.part6(metadatadir = metadatadir,
          params_general = params_general,
          params_phyact = params_phyact,
          params_247 = params_247,
          params_cleaning = params_cleaning,
          f0 = 1, f1 = 3,
          verbose = FALSE)
  path_to_ms6 = paste0(metadatadir, "/meta/ms6.out/800-900-003_left wrist.RData")
  
  expect_true(file.exists(path_to_ms6))
  
  load(path_to_ms6)
  expect_equal(ncol(output_part6), 50)
  expect_equal(output_part6$starttime, "2022-06-03 01:57:00")
  expect_equal(output_part6$cosinor_mes, 2.431978, tolerance = 0.00001)
  expect_equal(output_part6$cosinorExt_minimum, 1.286542, tolerance = 0.00001)
  expect_equal(output_part6$cosinorExt_MESOR, 2.140128, tolerance = 0.00001)
  expect_equal(sum(output_part6[5:27]), 680.9232, tolerance = 0.0001)
  expect_equal(output_part6$SleepRegularityIndex2, 96.72433, tolerance = 0.0001)
  expect_equal(output_part6$SleepRegularityIndex2_Ndaypairs, 3)
  output_part6_with_invalid = output_part6
  rm(output_part6)
  
  # Assess impact of storing part 5 output without invalid
  mdat = mdat_file3[-which(mdat$window == 4),] # delete the invalid window
  filename = "800-900-003_left wrist.bin"
  save(mdat, filename, Lnames, file = paste0(dn, "/800-900-003_left wrist.RData"))
  
  g.part6(metadatadir = metadatadir,
          params_general = params_general,
          params_phyact = params_phyact,
          params_247 = params_247,
          params_cleaning = params_cleaning,
          f0 = 1, f1 = 3,
          verbose = FALSE)
  path_to_ms6 = paste0(metadatadir, "/meta/ms6.out/800-900-003_left wrist.RData")
  
  expect_true(file.exists(path_to_ms6))
  
  load(path_to_ms6)
  output_part6_without_invalid = output_part6
  
  # Compare output_part6_with_invalid and output_part6_without_invalid
  expect_equal(ncol(output_part6_with_invalid), ncol(output_part6_without_invalid))
  expect_equal(output_part6_with_invalid$starttime, output_part6_without_invalid$starttime)
  expect_equal(output_part6_with_invalid$cosinor_mes, output_part6_without_invalid$cosinor_mes, tolerance = 0.00001)
  expect_equal(output_part6_with_invalid$cosinorExt_minimum, output_part6_without_invalid$cosinorExt_minimum, tolerance = 0.00001)
  expect_equal(output_part6_with_invalid$cosinorExt_MESOR, output_part6_without_invalid$cosinorExt_MESOR, tolerance = 0.00001)
  expect_equal(sum(output_part6_with_invalid[5:27]), sum(output_part6_without_invalid[5:27]), tolerance = 0.0001)

  # A failed recording should be logged without preventing the next from being analysed.
  mdat = mdat_file3
  filename = "invalid_recording.bin"
  save(mdat, filename, file = file.path(dn, "invalid_recording.RData"))
  filename = "valid_recording.bin"
  save(mdat, filename, Lnames, file = file.path(dn, "valid_recording.RData"))
  params_general[["use_trycatch_serial"]] = TRUE
  params_general[["overwrite"]] = FALSE
  params_247[["part6Window"]] = c("start", "end")
  log = capture.output(g.part6(metadatadir = metadatadir,
                              params_general = params_general,
                              params_phyact = params_phyact, params_247 = params_247,
                              params_cleaning = params_cleaning, f0 = 4, f1 = 5, verbose = TRUE))
  expect_match(paste(log, collapse = "\n"),
               "invalid_recording[.]RData: Part 5 was processed with an older version of GGIR")
  expect_false(file.exists(file.path(metadatadir, "meta", "ms6.out", "invalid_recording.RData")))
  valid_milestone = new.env()
  load(file.path(metadatadir, "meta", "ms6.out", "valid_recording.RData"), envir = valid_milestone)
  expect_equal(valid_milestone$output_part6$filename, "valid_recording.bin")
  expect_true(is.finite(valid_milestone$output_part6$cosinor_mes))

  if (isTRUE(parallel::detectCores() >= 4) &&
      length(find.package("GGIR", lib.loc = .libPaths(), quiet = TRUE)) > 0) {
    on.exit(foreach::registerDoSEQ(), add = TRUE)
    params_general[["do.parallel"]] = TRUE
    params_general[["maxNcores"]] = 2
    params_general[["overwrite"]] = TRUE
    parallel_log = capture.output(g.part6(metadatadir = metadatadir, params_general = params_general,
                                         params_phyact = params_phyact, params_247 = params_247,
                                         params_cleaning = params_cleaning, f0 = 4, f1 = 5, verbose = TRUE))
    expect_true(any(grepl("Errors and warnings for invalid_recording.RData", parallel_log, fixed = TRUE)))
    parallel_milestone = new.env()
    load(file.path(metadatadir, "meta", "ms6.out", "valid_recording.RData"), envir = parallel_milestone)
    expect_equal(parallel_milestone$output_part6$cosinor_mes, valid_milestone$output_part6$cosinor_mes)
  }
}
)

test_that("GGIR can run Part 6 on CSV time series and report the results", {
  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "recordings")
  dir.create(datadir)
  metadatadir = file.path(workspace, "output_recordings")
  milestones = file.path(metadatadir, "meta", "ms5.outraw")
  config = "40_100_400"
  recordings = file.path(milestones, config)
  dir.create(recordings, recursive = TRUE)
  dir.create(file.path(milestones, "00-empty"))

  data(data.ts)
  mdat = data.ts
  mdat$timestamp = NULL
  mdat$lightpeak = 120
  input = file.path(recordings, "participant.csv")
  write.csv(mdat, input, row.names = FALSE)
  write.csv(data.frame(class_id = seq_along(part6_class_names) - 1L,
                       class_name = part6_class_names),
            file.path(milestones, "behavioralcodes.csv"), row.names = FALSE)
  tz = "America/Curacao"
  expect_warning(GGIR(mode = 6, datadir = datadir, outputdir = workspace,
                      part6CR = TRUE, part6DFA = TRUE, do.report = 6, do.parallel = FALSE,
                      visualreport = FALSE, desiredtz = tz, idloc = 6,
                      threshold.lig = 50, verbose = FALSE),
                 "Threshold combination 50_100_400.*40_100_400")

  report = read.csv(file.path(metadatadir, "results", "part6_summary.csv"))
  expected_start = as.POSIXct(mdat$timenum[1], origin = "1970-01-01", tz = tz)
  expect_equal(report$ID, "participant")
  expect_equal(report$starttime, format(expected_start, "%Y-%m-%d %H:%M:%S", tz = tz))
  expect_equal(report$N_days, round(nrow(mdat) / 1440, 3))
  expect_true(is.finite(report$cosinor_mes))
  expect_equal(report$M5_mean_peakLUX, 120)
  expect_equal(report$M5_max_peakLUX, 120)
  expect_true(all(is.finite(c(report$SSP, report$SSP_short, report$SSP_long))))
  expect_equal(report$ABI, exp(-abs(report$SSP - 1) / exp(-2)), tolerance = 0.001)
  expect_equal(report$SSP_diff, report$SSP_short - report$SSP_long, tolerance = 0.002)
  expect_true(file.exists(file.path(metadatadir, "config.csv")))

  # A second run with overwrite disabled can reuse the existing Part 6 milestone.
  writeLines("unusable", input)
  GGIR(mode = 6, datadir = datadir, outputdir = workspace,
       part6CR = TRUE, do.report = 6, do.parallel = FALSE, overwrite = FALSE,
       visualreport = FALSE, desiredtz = tz, idloc = 6, threshold.lig = 40,
       verbose = FALSE)
  expect_equal(read.csv(file.path(metadatadir, "results", "part6_summary.csv")), report)

  expect_warning(GGIR(mode = 6, datadir = datadir, outputdir = workspace,
                      part6CR = FALSE, part6HCA = FALSE, do.report = integer(0),
                      visualreport = FALSE, verbose = FALSE),
                 "Both part6CR and part6HCA are set to FALSE")
})

test_that("Part 6 reports missing time series", {
  metadatadir = tempfile()
  dir.create(metadatadir)
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  dir.create(file.path(metadatadir, "meta"))
  expect_error(g.part6(metadatadir = metadatadir, verbose = FALSE), "Path .*ms5.outraw does not exist")

  dir.create(file.path(metadatadir, "meta", "ms5.outraw", "40_120_400"), recursive = TRUE)
  expect_error(g.part6(metadatadir = metadatadir, verbose = FALSE), "No time series found in subfolders")
})

test_that("Part 6 selects sleep-onset boundaries from the saved RData recording", {
  metadatadir = tempfile("ggir-part6-onsets-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  config = "40_100_400"
  recordings = file.path(metadatadir, "meta", "ms5.outraw", config)
  dir.create(recordings, recursive = TRUE)
  data(data.ts)
  mdat = data.ts
  desiredtz_part1 = "America/Curacao"
  mdat$timestamp = as.POSIXct(mdat$timenum, origin = "1970-01-01", tz = desiredtz_part1)
  filename = "participant.bin"
  Lnames = part6_class_names
  save(mdat, filename, Lnames, desiredtz_part1, file = file.path(recordings, "participant.RData"))
  writeLines("unusable", file.path(recordings, "participant.csv"))

  analysis = function(f0, window = c("O2", "O-2")) {
    g.part6(metadatadir = metadatadir, f0 = f0, f1 = 0, part6CR = TRUE,
            part6_threshold_combi = config, part6Window = window, overwrite = TRUE,
            do.parallel = FALSE, desiredtz = "UTC", verbose = FALSE)
  }
  expect_error(analysis(2), "f0 is larger than the number of files")
  analysis(0)
  milestone = new.env()
  load(file.path(metadatadir, "meta", "ms6.out", "participant.RData"), envir = milestone)
  onsets = pmin(which(diff(c(0, mdat$SleepPeriodTime, 1)) == 1), nrow(mdat))
  included = onsets[2]:onsets[length(onsets) - 1]
  included = included[mdat$window[included] != 0]
  result = milestone$output_part6
  expect_identical(result$filename, filename)
  expect_identical(result$starttime, format(mdat$timestamp[included[1]], "%Y-%m-%d %H:%M:%S"))
  expect_equal(result$N_days, length(included) / 1440)
  expect_true(is.finite(result$cosinor_mes))

  analysis(1, c("H5", "H-5"))
  load(file.path(metadatadir, "meta", "ms6.out", "participant.RData"), envir = milestone)
  trimmed = which(mdat$timenum >= mdat$timenum[1] + 5 * 3600 &
                    mdat$timenum <= tail(mdat$timenum, 1) - 5 * 3600 & mdat$window != 0)
  expect_identical(milestone$output_part6$starttime,
                   format(mdat$timestamp[trimmed[1]], "%Y-%m-%d %H:%M:%S"))
  expect_equal(milestone$output_part6$N_days, length(trimmed) / 1440)
})

test_that("Part 6 keeps an hourly boundary aligned after closely spaced gaps", {
  metadatadir = tempfile("ggir-part6-gaps-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  config = "40_100_400"
  recordings = file.path(metadatadir, "meta", "ms5.outraw", config)
  dir.create(recordings, recursive = TRUE)
  data(data.ts)
  mdat = data.ts[seq_len(180), ]
  desiredtz_part1 = "UTC"
  start = as.POSIXct("2024-01-01 12:00:00", tz = desiredtz_part1)
  mdat$timestamp = start + (seq_len(nrow(mdat)) - 1) * 60
  mdat$timenum = as.numeric(mdat$timestamp)
  mdat$window = 1
  mdat$invalidepoch = mdat$invalid_sleepperiod = mdat$invalid_wakinghours = 0
  # One observed epoch separates each pair of missing epochs.
  mdat = mdat[-c(21, 23, 81, 83), ]
  filename = "participant.bin"
  Lnames = part6_class_names
  save(mdat, filename, Lnames, desiredtz_part1, file = file.path(recordings, "participant.RData"))

  g.part6(metadatadir = metadatadir, f0 = 1, f1 = 0, part6CR = TRUE,
          part6_threshold_combi = config, part6Window = c("H1", "end"),
          do.parallel = FALSE, desiredtz = "UTC", verbose = FALSE)
  milestone = new.env()
  load(file.path(metadatadir, "meta", "ms6.out", "participant.RData"), envir = milestone)
  result = milestone$output_part6
  expect_identical(result$starttime, "2024-01-01 13:00:00")
  expect_equal(result$N_days * 1440, 120)
  expect_equal(result$N_valid_days * 1440, 118)
})
