test_that("Part 5 dictionaries describe activity, sleep, and light variables", {
  metadatadir = tempfile("ggir-dictionary-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  results = file.path(metadatadir, "results")
  dir.create(results, recursive = TRUE)
  params_output = list(sep_reports = ";", dec_reports = ",")
  columns = c("ID", "dur_day_MVPA_bts_10_min", "dur_day_MOD_unbt_min",
              "spt_sleep_efficiency_perc", "spt_wakeup_ts", "spt_sleeponset",
              "ACC_day_median_mg", "ACC_day_stdev_mg", "day_Nbouts_LIG",
              "FRAG_TP_day_IN2MVPA", "LUX_0_100_min", "LUX_1000_Inf_min",
              "LUX_mean_6_8hr", "LUX_max", "LUX_timeawake", "LUX_ignored",
              "LUX_imputed", "L5TIME", "M15VALUE")
  report = as.data.frame(setNames(as.list(seq_along(columns)), columns))
  write.csv(report, file.path(results, "part5_daysummary_MM_L40M100V400.csv"),
            row.names = FALSE)

  g.report.part5_dictionary(metadatadir, params_output)
  dictionary = read.csv2(file.path(results, "variableDictionary", "part5_dictionary_daysummary.csv"))
  expect_identical(dictionary$Variable, columns)
  definitions = setNames(dictionary$Definition, dictionary$Variable)
  expect_match(definitions[["dur_day_MVPA_bts_10_min"]], "bouts of at least 10 min moderate-to-vigorous")
  expect_match(definitions[["dur_day_MOD_unbt_min"]], "unbouted moderate physical activity (0-10 min)", fixed = TRUE)
  expect_match(definitions[["spt_sleep_efficiency_perc"]], "Sleep efficiency after onset")
  expect_match(definitions[["spt_wakeup_ts"]], "(hh:mm:ss)", fixed = TRUE)
  expect_match(definitions[["spt_sleeponset"]], "hours from previous midnight")
  expect_match(definitions[["ACC_day_median_mg"]], "Median acceleration")
  expect_match(definitions[["ACC_day_stdev_mg"]], "Standard deviation of acceleration")
  expect_match(definitions[["day_Nbouts_LIG"]], "Number of bouts.*light physical activity")
  expect_match(definitions[["FRAG_TP_day_IN2MVPA"]], "transition probability.*inactivity to moderate-to-vigorous")
  expect_match(definitions[["LUX_0_100_min"]], "between 0 and 100 luxes")
  expect_match(definitions[["LUX_1000_Inf_min"]], "above 1000 luxes")
  expect_match(definitions[["LUX_mean_6_8hr"]], "in the segment from 6:00 to 8:00")
  expect_match(definitions[["LUX_max"]], "Maximum LUX value")
  expect_match(definitions[["LUX_timeawake"]], "Time classified as awake")
  expect_match(definitions[["LUX_ignored"]], "LUX has been ignored")
  expect_match(definitions[["LUX_imputed"]], "LUX has been imputed")
  expect_match(definitions[["L5TIME"]], "5 consecutive hours with the lowest acceleration")
  expect_match(definitions[["M15VALUE"]], "15 consecutive hours with the highest acceleration")
})

test_that("Part 5 person dictionaries label the aggregation for each variable", {
  metadatadir = tempfile("ggir-dictionary-")
  on.exit(unlink(metadatadir, recursive = TRUE), add = TRUE)
  results = file.path(metadatadir, "results")
  dir.create(results, recursive = TRUE)
  report = data.frame(ID = "001", ACC_day_mg_pla = 1, ACC_day_mg_wei = 2,
                      ACC_day_mg_WD = 3, ACC_day_mg_WE = 4, Nvaliddays = 2)
  write.csv(report, file.path(results, "part5_personsummary_MM_L40M100V400.csv"),
            row.names = FALSE)

  g.report.part5_dictionary(metadatadir, list(sep_reports = ",", dec_reports = "."))
  dictionary = read.csv(file.path(results, "variableDictionary", "part5_dictionary_personsummary.csv"))
  expect_identical(dictionary$Variable, names(report))
  definitions = setNames(dictionary$Definition, dictionary$Variable)
  expect_false(grepl("average", definitions[["ID"]]))
  expect_match(definitions[["ACC_day_mg_pla"]], "plain average$")
  expect_match(definitions[["ACC_day_mg_wei"]], "weighted average$")
  expect_match(definitions[["ACC_day_mg_WD"]], "weekdays average$")
  expect_match(definitions[["ACC_day_mg_WE"]], "weekend days average$")
  expect_match(definitions[["Nvaliddays"]], "part 5")
})
