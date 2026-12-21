library(GGIR)
context("write_dashboard_parquet")

make_fake_metadatadir = function(include_optional = TRUE, td = tempfile("ggir_parquet_test_")) {
  dir.create(file.path(td, "results", "QC"), recursive = TRUE)

  # --- Part 5 day summary (required) ---
  p5 = data.frame(
    ID            = c("P01", "P01", "P02"),
    filename      = c("P01.csv", "P01.csv", "P02.csv"),
    calendar_date = c("2024-01-01", "2024-01-02", "2024-01-01"),
    ENMO_mean     = c(0.032, 0.041, 0.028),
    stringsAsFactors = FALSE
  )
  write.csv(p5,
            file.path(td, "results", "QC",
                      "part5_daysummary_full_MM_L40M100V400_T5A5.csv"),
            row.names = FALSE)

  if (include_optional) {
    # --- Part 4 night summary (optional) ---
    p4 = data.frame(
      ID              = c("P01", "P02"),
      calendar_date   = c("2024-01-01", "2024-01-01"),
      sleeponset_ts   = c("2024-01-01 23:00:00", "2024-01-01 22:30:00"),
      stringsAsFactors = FALSE
    )
    write.csv(p4,
              file.path(td, "results",
                        "part4_nightsummary_sleep_cleaned.csv"),
              row.names = FALSE)

    # --- Part 2 day summary (optional) ---
    p2day = data.frame(
      ID            = c("P01", "P01", "P02"),
      calendar_date = c("2024-01-01", "2024-01-02", "2024-01-01"),
      L5             = c(0.010, 0.012, 0.009),
      stringsAsFactors = FALSE
    )
    write.csv(p2day,
              file.path(td, "results", "part2_daysummary.csv"),
              row.names = FALSE)

    # --- Part 2 person summary (optional) ---
    p2 = data.frame(
      ID       = c("P01", "P02"),
      filename = c("P01.csv", "P02.csv"),
      n_valid_days = c(2L, 1L),
      stringsAsFactors = FALSE
    )
    write.csv(p2,
              file.path(td, "results", "part2_summary.csv"),
              row.names = FALSE)

    # --- Data quality report (optional, joined by filename) ---
    qc = data.frame(
      filename     = c("P01.csv", "P02.csv"),
      qc_flag      = c(0L, 1L),
      stringsAsFactors = FALSE
    )
    write.csv(qc,
              file.path(td, "results", "QC", "data_quality_report.csv"),
              row.names = FALSE)
  }

  td
}

# Minimal params objects (only fields actually used by the function)
fake_params_output  = list(save_dashboard_parquet = TRUE)
fake_params_general = list(desiredtz = "UTC", acc.metric = "ENMO")
fake_params_phyact  = list(threshold.lig = 40, threshold.mod = 100,
                           threshold.vig = 400,
                           part6_threshold_combi = NULL)

# ---------------------------------------------------------------------------
# Test 1: happy path – Parquet file is created with the right shape
# ---------------------------------------------------------------------------
test_that("write_dashboard_parquet creates a Parquet file with correct rows and columns", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  td = make_fake_metadatadir(include_optional = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  out = write_dashboard_parquet(
    metadatadir   = td,
    params_output  = fake_params_output,
    params_general = fake_params_general,
    params_phyact  = fake_params_phyact,
    verbose        = FALSE
  )

  parquet_dir = file.path(td, "results", "parquet")

  # File must exist and be returned by the function
  expect_true(file.exists(out))
  expect_equal(
    normalizePath(dirname(out), winslash = "/", mustWork = FALSE),
    normalizePath(parquet_dir, winslash = "/", mustWork = FALSE)
  )
  expect_equal(basename(out), "multiple_participants.parquet")

  # Read back and verify shape
  result = arrow::read_parquet(out)

  # Should have one row per Part 5 day-summary row (3 rows in our mock)
  expect_equal(nrow(result), 3)

  # Key columns from Part 5 must be present (after clean_colnames lowercasing)
  expect_true("id"            %in% names(result))
  expect_true("calendar_date" %in% names(result))
  expect_true("enmo_mean"     %in% names(result))

  # Optional Part 4 column should have been joined in
  expect_true("sleeponset_ts" %in% names(result))

  # Optional Part 2 day-summary column should have been joined in
  expect_true("l5" %in% names(result))
})

# ---------------------------------------------------------------------------
# Test 2: missing optional CSVs – function still succeeds (graceful degradation)
# ---------------------------------------------------------------------------
test_that("write_dashboard_parquet succeeds when optional CSVs are absent", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  td = make_fake_metadatadir(include_optional = FALSE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # Should produce no warnings about missing files crashing the export
  out = write_dashboard_parquet(
    metadatadir   = td,
    params_output  = fake_params_output,
    params_general = fake_params_general,
    params_phyact  = fake_params_phyact,
    verbose        = FALSE
  )

  parquet_dir = file.path(td, "results", "parquet")
  expect_true(file.exists(out))
  expect_equal(
    normalizePath(dirname(out), winslash = "/", mustWork = FALSE),
    normalizePath(parquet_dir, winslash = "/", mustWork = FALSE)
  )
  expect_equal(basename(out), "multiple_participants.parquet")

  result = arrow::read_parquet(out)
  expect_equal(nrow(result), 3)  # still 3 rows from Part 5
})

# ---------------------------------------------------------------------------
# Test 3: no results directory – function warns and returns NULL
# ---------------------------------------------------------------------------
test_that("write_dashboard_parquet returns NULL with a warning when results dir is missing", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  td = tempfile("ggir_empty_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  expect_warning(
    out <- write_dashboard_parquet(
      metadatadir   = td,
      params_output  = fake_params_output,
      params_general = fake_params_general,
      params_phyact  = fake_params_phyact,
      verbose        = FALSE
    ),
    regexp = "No results directory"
  )
  expect_null(out)
})

# ---------------------------------------------------------------------------
# Test 4: no Part 5 CSVs present – function warns and returns NULL
# ---------------------------------------------------------------------------
test_that("write_dashboard_parquet returns NULL with a warning when Part 5 CSVs are missing", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  td = tempfile("ggir_nop5_")
  dir.create(file.path(td, "results", "QC"), recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  expect_warning(
    out <- write_dashboard_parquet(
      metadatadir   = td,
      params_output  = fake_params_output,
      params_general = fake_params_general,
      params_phyact  = fake_params_phyact,
      verbose        = FALSE
    ),
    regexp = "No Part 5 day summary"
  )
  expect_null(out)
})

test_that("Parquet exports handle empty Part 5 outputs", {
  td = tempfile("ggir-parquet-")
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  qc = file.path(td, "results", "QC")
  dir.create(qc, recursive = TRUE)
  write.csv(data.frame(ID = character(), ACC = numeric()),
            file.path(qc, "part5_daysummary_full_MM_test.csv"), row.names = FALSE)

  expect_warning(dashboard <- write_dashboard_parquet(td), "day summary CSVs are empty")
  expect_null(dashboard)
  expect_warning(epochs <- write_epoch_parquet(td), "No ms5.outraw directory found")
  expect_null(epochs)

  config = "40_100_400"
  recordings = file.path(td, "meta", "ms5.outraw", config)
  dir.create(recordings, recursive = TRUE)
  expect_warning(epochs <- write_epoch_parquet(td), "No ms5.outraw configuration with time series")
  expect_null(epochs)
  params_phyact = list(part6_threshold_combi = config)
  expect_warning(epochs <- write_epoch_parquet(td, params_phyact = params_phyact),
                 "No ms5.outraw time series files found")
  expect_null(epochs)
  write.csv(data.frame(ACC = 10), file.path(recordings, "missing-time.csv"), row.names = FALSE)
  expect_warning(epochs <- write_epoch_parquet(td, params_phyact = params_phyact),
                 "No valid epoch-level time series found")
  expect_null(epochs)
  expect_warning(daily <- build_epoch_lists_by_day(td, params_phyact = params_phyact),
                 "No valid epoch-level time series found")
  expect_null(daily)
  expect_length(list.files(file.path(td, "results", "parquet")), 0)
})

test_that("Epoch exports skip unreadable recordings and use an available threshold configuration", {
  td = make_fake_metadatadir()
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  root = file.path(td, "meta", "ms5.outraw")
  config = "50_150_450"
  dir.create(file.path(root, "40_100_400"), recursive = TRUE)
  recordings = file.path(root, config)
  dir.create(recordings)
  file.create(file.path(recordings, "broken.RData"))
  filename = "P01.csv"
  mdat = data.frame(timenum = c(1704067200, 1704067205), ACC = c(5, 15))
  save(mdat, filename, file = file.path(recordings, "valid.RData"))
  mdat = data.frame(ACC = 999)
  save(mdat, file = file.path(recordings, "missing-time.RData"))

  expect_warning(flat <- build_epoch_table(td, params_phyact = fake_params_phyact),
                 "Could not load ms5 RData.*broken")
  expect_identical(flat$config_name, config)
  expect_equal(flat$epoch_df$ACC, c(5, 15))
  expect_equal(flat$epoch_df$ID, rep("P01", 2))
  expect_equal(flat$epoch_df$calendar_date, rep(as.Date("2024-01-01"), 2))
  expect_warning(daily <- build_epoch_lists_by_day(td, params_phyact = fake_params_phyact),
                 "Could not load ms5 RData.*broken")
  expect_equal(daily$ID, "P01")
  expect_equal(daily$epochs[[1]]$acc, c(5, 15))
})

test_that("Parquet exports group epochs by GGIR's configured desiredtz", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  old_tz = Sys.getenv("TZ", unset = NA_character_)
  on.exit({
    if (is.na(old_tz)) {
      Sys.unsetenv("TZ")
    } else {
      Sys.setenv(TZ = old_tz)
    }
  }, add = TRUE)
  Sys.setenv(TZ = "America/Los_Angeles")

  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  desiredtz_part1 = "Pacific/Auckland"
  timestamps = as.numeric(as.POSIXct("2024-01-01 23:59:55", tz = desiredtz_part1)) + c(0, 5)
  dates = as.Date(c("2024-01-01", "2024-01-02"))
  mdat = data.frame(timenum = timestamps, ACC = c(20, 40), SleepPeriodTime = c(0, 1))
  filename = "P01.csv"
  check_exports = function(td, params_general) {
    out = write_epoch_parquet(metadatadir = td, params_output = fake_params_output,
                              params_general = params_general,
                              params_phyact = fake_params_phyact, verbose = FALSE)

    expect_equal(basename(out), "ggir_epochs.parquet")
    result = arrow::read_parquet(out)
    expect_equal(result$ID, rep("P01", 2))
    expect_equal(result$filename, rep(filename, 2))
    expect_equal(result$timenum, timestamps)
    expect_equal(result$calendar_date, dates)
    expect_equal(result$weekday, weekdays(dates))
    expect_identical(result$SleepPeriodTime, c(FALSE, TRUE))

    dashboard_path = write_dashboard_parquet(metadatadir = td, params_output = fake_params_output,
                                             params_general = params_general,
                                             params_phyact = fake_params_phyact, verbose = FALSE)
    dashboard = arrow::read_parquet(dashboard_path)
    participant = dashboard[dashboard$id == "P01", ]
    participant = participant[order(participant$calendar_date), ]
    expect_equal(as.Date(participant$calendar_date), dates)
    expect_equal(lapply(participant$epochs, function(day) day$timenum), as.list(timestamps))
  }

  make_recording_dir = function(format) {
    td = make_fake_metadatadir(td = file.path(workspace, format))
    recording_dir = file.path(td, "meta", "ms5.outraw", "40_100_400")
    dir.create(recording_dir, recursive = TRUE)
    list(td = td, recording_dir = recording_dir)
  }

  # RData carries the desiredtz set when Part 1 was run.
  rdata = make_recording_dir("rdata")
  save(mdat, filename, desiredtz_part1, file = file.path(rdata$recording_dir, "P01.RData"))
  check_exports(rdata$td, fake_params_general)

  # CSV has no stored time zone and uses the analysis parameter.
  csv = make_recording_dir("csv")
  write.csv(mdat, file.path(csv$recording_dir, filename), row.names = FALSE)
  params_general = fake_params_general
  params_general$desiredtz = desiredtz_part1
  check_exports(csv$td, params_general)
})

test_that("Parquet exports use the requested CSV configuration and retain sensor data", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  td = make_fake_metadatadir()
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  recordings = file.path(td, "meta", "ms5.outraw")
  config = "50_150_450"
  selected = file.path(recordings, config)
  other = file.path(recordings, "40_100_400")
  dir.create(selected, recursive = TRUE)
  dir.create(other)
  start = as.numeric(as.POSIXct("2024-01-01 12:00:00", tz = "UTC"))
  epochs = data.frame(filename = "P01.csv", timenum = start + c(10, 0, 5),
                      ACC = c(30, 10, 20), anglez = c(12, 10, 11), lux = c(3, 1, 2),
                      temperature = c(22, 20, 21), steps = c(6L, 4L, 5L),
                      sibdetection = c(0L, 1L, 1L), guider = c(2L, 1L, 1L),
                      class_id = c(2L, 1L, 1L))
  write.csv(epochs, file.path(selected, "P01.csv"), row.names = FALSE)
  write.csv(transform(epochs, ACC = -1), file.path(other, "P01.csv"), row.names = FALSE)
  write.csv(data.frame(class_id = c(1L, 2L), class_name = c("Sleep", "Light activity")),
            file.path(recordings, "behavioralcodes.csv"), row.names = FALSE)
  phyact = fake_params_phyact
  phyact$part6_threshold_combi = config

  flat_path = write_epoch_parquet(metadatadir = td, params_output = fake_params_output,
                                  params_general = fake_params_general,
                                  params_phyact = phyact, verbose = FALSE)
  flat = arrow::read_parquet(flat_path, as_data_frame = FALSE)
  expect_equal(flat$metadata$ms5_configuration, config)
  flat_data = as.data.frame(flat)
  expect_equal(flat_data$ID, rep("P01", nrow(epochs)))
  expect_equal(flat_data[names(epochs)], epochs)

  dashboard_path = write_dashboard_parquet(metadatadir = td, params_output = fake_params_output,
                                           params_general = fake_params_general,
                                           params_phyact = phyact, verbose = FALSE)
  dashboard = arrow::read_parquet(dashboard_path, as_data_frame = FALSE)
  expect_equal(dashboard$metadata$threshold_combi, config)
  expect_match(dashboard$metadata$behavioral_codes, '"1"\\s*:\\s*"Sleep"')
  expect_match(dashboard$metadata$behavioral_codes, '"2"\\s*:\\s*"Light activity"')
  expect_equal(dashboard$metadata$epoch_length_seconds, "5")

  days = as.data.frame(dashboard)
  participant_day = which(days$id == "P01" & as.Date(days$calendar_date) == as.Date("2024-01-01"))
  actual = as.data.frame(days$epochs[[participant_day]])
  expected = epochs[order(epochs$timenum), setdiff(names(epochs), "filename"), drop = FALSE]
  names(expected)[names(expected) == "ACC"] = "acc"
  rownames(expected) = NULL
  expect_equal(actual[names(expected)], expected)
})

test_that("dashboard Parquet retains epochs from recordings with different sensors", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  td = make_fake_metadatadir()
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  recordings = file.path(td, "meta", "ms5.outraw", "40_100_400")
  dir.create(recordings, recursive = TRUE)
  timestamps = as.numeric(as.POSIXct("2024-01-01 12:00:00", tz = "UTC")) + c(0, 5)
  write.csv(data.frame(timenum = timestamps, ACC = c(10, 20), steps = c(1L, 3L)),
            file.path(recordings, "P01.csv"), row.names = FALSE)
  write.csv(data.frame(timenum = timestamps, ACC = c(40, 50), temperature = c(22.5, 23.5)),
            file.path(recordings, "P02.csv"), row.names = FALSE)

  out = write_dashboard_parquet(metadatadir = td, params_output = fake_params_output,
                                params_general = fake_params_general,
                                params_phyact = fake_params_phyact, verbose = FALSE)
  days = arrow::read_parquet(out)
  first_day = days[as.Date(days$calendar_date) == as.Date("2024-01-01"), ]
  expect_true("epochs" %in% names(first_day))
  with_steps = first_day$epochs[[match("P01", first_day$id)]]
  with_temperature = first_day$epochs[[match("P02", first_day$id)]]
  expect_equal(with_steps$timenum, timestamps)
  expect_equal(with_temperature$timenum, timestamps)
  expect_identical(with_steps$steps, c(1L, 3L))
  expect_identical(with_steps$temperature, rep(NA_real_, 2))
  expect_identical(with_temperature$steps, rep(NA_integer_, 2))
  expect_equal(with_temperature$temperature, c(22.5, 23.5))
})

test_that("GGIR can export existing Part 5 summaries to Parquet", {
  skip_on_cran()
  skip_if_not_installed("arrow")

  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  td = make_fake_metadatadir(td = file.path(workspace, "output_study"))
  input = file.path(workspace, "input.csv")
  file.create(input)

  GGIR(mode = integer(0), datadir = input, outputdir = workspace, studyname = "study",
       do.report = integer(0), visualreport = FALSE, save_dashboard_parquet = TRUE,
       verbose = FALSE)

  path = file.path(td, "results", "parquet", "multiple_participants.parquet")
  result = arrow::read_parquet(path)
  expect_equal(sort(unique(result$id)), c("P01", "P02"))
  expect_equal(nrow(result), 3)
})
