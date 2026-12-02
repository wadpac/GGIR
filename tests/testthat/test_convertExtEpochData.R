library(GGIR)

test_that("Actical counts and steps survive conversion to a Part 1 milestone", {
  workspace = tempfile("ggir-actical-")
  datadir = file.path(workspace, "recordings")
  dir.create(datadir, recursive = TRUE)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  fixture = system.file("testfiles", "Actical.csv", package = "GGIRread", mustWork = TRUE)
  file.copy(fixture, datadir)
  GGIR(mode = 1, datadir = datadir, outputdir = workspace, do.report = NULL,
       dataFormat = "actical_csv", extEpochData_timeformat = "%d-%b-%y %H:%M",
       desiredtz = "UTC", configtz = "Europe/Amsterdam", windowsizes = c(60, 300, 300),
       visualreport = FALSE, do.parallel = FALSE, verbose = FALSE)

  milestone = new.env()
  load(file.path(workspace, "output_recordings", "meta", "basic", "meta_Actical.csv.RData"),
       envir = milestone)
  expect_identical(milestone$I$monn, "actical")
  expect_identical(names(milestone$M$metashort), c("timestamp", "ExtAct", "ExtStep"))
  expect_equal(milestone$M$windowsizes[1], 60)
  expect_equal(sum(milestone$M$metashort[c("ExtAct", "ExtStep")], na.rm = TRUE), 8436)
  time = iso8601chartime2POSIX(milestone$M$metashort$timestamp, tz = "UTC")
  expect_equal(time[1], as.POSIXct("2021-05-12 22:00:00", tz = "UTC"))
  expect_true(all(diff(as.numeric(time)) == 60))
})
context("convertEpochData")

test_that("parallel conversion writes a milestone for each epoch recording", {
  skip_on_cran()
  skip_if(!isTRUE(parallel::detectCores() >= 4), "GGIR requires four cores for parallel conversion")
  skip_if(length(find.package("GGIR", lib.loc = .libPaths(), quiet = TRUE)) == 0,
          "A GGIR installation is needed by the parallel workers")
  on.exit(foreach::registerDoSEQ(), add = TRUE)

  workspace = tempfile()
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  datadir = file.path(workspace, "recordings")
  dir.create(datadir)
  fixture = system.file("testfiles", "Actiwatch.AWD", package = "GGIR", mustWork = TRUE)
  recordings = c("first.AWD", "second.AWD")
  expect_true(all(file.copy(rep(fixture, 2), file.path(datadir, recordings))))

  GGIR(mode = 1, datadir = datadir, outputdir = workspace, do.report = integer(0),
       dataFormat = "actiwatch_awd", windowsizes = c(60, 60, 120),
       extEpochData_timeformat = "%d-%b-%Y %H:%M:%S", HASIB.algo = "NotWorn",
       do.parallel = TRUE, maxNcores = 2, visualreport = FALSE, verbose = FALSE)

  milestone_dir = file.path(workspace, "output_recordings", "meta", "basic")
  files = list.files(milestone_dir)
  expect_setequal(files, paste0("meta_", recordings, ".RData"))
  for (filename in files) {
    milestone = new.env()
    load(file.path(milestone_dir, filename), envir = milestone)
    expect_equal(nrow(milestone$M$metashort), 329)
    expect_equal(sum(milestone$M$metalong$nonwearscore), 63)
  }
})

test_that("External epoch data is correctly converted", {
  skip_on_cran()
  params_general = load_params()$params_general
  params_general[["overwrite"]] = TRUE
  params_general[["extEpochData_timeformat"]] = "%d/%m/%Y %H:%M:%S"
  # Set smaller than usual windowsizes, because this test recordings are clipped short
  params_general[["windowsizes"]][2] = 60
  params_general[["windowsizes"]][3] = 120
  
  # Function to create a new directory (dn) and copies the test file there
  dn = "./tmp_testdata"
  move2folder = function(fn, dn) {
    if (!dir.exists(dn)) {
      dir.create(dn)
    }
    file.copy(from = fn, to = dn)
  }
  # Create output directory
  QCout = "./output_tmp_testdata/results/QC"
  QCbasis = "./output_tmp_testdata/meta/basic"
  if (!dir.exists(QCout)) dir.create(QCout, recursive = TRUE)
  if (!dir.exists(QCbasis)) dir.create(QCbasis, recursive = TRUE)
  outputdir = "./output_tmp_testdata"
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  # AWD
  cat("\nActiwatch AWD")
  move2folder(system.file("testfiles/Actiwatch.AWD", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 60
  params_general[["dataFormat"]] = "actiwatch_awd"
  params_general[["extEpochData_timeformat"]] = "%d-%b-%Y %H:%M:%S"
  GGIR(mode = 1, datadir = dn, outputdir = getwd(), do.report = integer(0),
       dataFormat = params_general$dataFormat, windowsizes = params_general$windowsizes,
       extEpochData_timeformat = params_general$extEpochData_timeformat,
       HASIB.algo = "NotWorn", do.parallel = FALSE, visualreport = FALSE, verbose = FALSE)
  expect_true(file.exists(file.path(outputdir, "config.csv")))
  
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_Actiwatch.AWD.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 63)
  expect_equal(nrow(M$metashort), 329)
  expect_equal(ncol(M$metashort), 3)
  expect_equal(colnames(M$metashort), c("timestamp", "ExtAct", "marker"))

  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  # Actiwatch CSV
  cat("\nActiwatch CSV")
  move2folder(system.file("testfiles/Actiwatch.csv", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 15
  params_general[["dataFormat"]] = "actiwatch_csv"
  params_general[["extEpochData_timeformat"]] = "%d-%m-%Y %H:%M:%S"
  expect_error(convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
               params_general = params_general))
  params_general[["extEpochData_timeformat"]] = "%d/%m/%Y %H:%M:%S"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_Actiwatch.csv.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 600)
  expect_equal(nrow(M$metashort), 860)
  expect_equal(ncol(M$metashort), 4)
  # Note: It says markering in next file because test file was Dutch
  # this is an open issue https://github.com/wadpac/GGIRread/issues/75
  expect_equal(colnames(M$metashort)[1:4], c("timestamp", "ExtAct", "markering", "ExtSleep"))

  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  # ukbiobank CSV
  cat("\nukbiobank CSV")
  move2folder(system.file("testfiles/ukbiobank.csv", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 5
  params_general[["dataFormat"]] = "ukbiobank_csv"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_ukbiobank.csv.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 0)
  expect_equal(nrow(M$metashort), 492)
  expect_equal(ncol(M$metashort), 2)
  expect_equal(colnames(M$metashort), c("timestamp", "LFENMO"))

  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  # ActiGraph mode 61
  cat("\nActiGraph mode 61")
  move2folder(system.file("testfiles/ActiGraph61.csv", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 5
  params_general[["dataFormat"]] = "actigraph_csv"
  params_general[["extEpochData_timeformat"]] = "%m/%d/%Y %H:%M:%S"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_ActiGraph61.csv.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 165)
  expect_equal(nrow(M$metashort), 984)
  expect_equal(ncol(M$metashort), 6)
  expect_true(all(c("timestamp", "NeishabouriCount_x", "NeishabouriCount_y", 
                    "NeishabouriCount_z", "ExtStep") %in% colnames(M$metashort)))
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  # ActiGraph mode 13
  cat("\nActiGraph mode 13")
  move2folder(system.file("testfiles/ActiGraph13.csv", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 15
  params_general[["dataFormat"]] = "actigraph_csv"
  params_general[["extEpochData_timeformat"]] = "%m/%d/%Y %H:%M:%S"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_ActiGraph13.csv.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 291)
  expect_equal(nrow(M$metashort), 988)
  expect_equal(ncol(M$metashort), 6)
  expect_true(all(c("timestamp", "NeishabouriCount_x", "NeishabouriCount_y",  "ExtStep",
                    "NeishabouriCount_z") %in% colnames(M$metashort)))
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)

  # ActiGraph with headers
  cat("\nActiGraph with headers")
  move2folder(system.file("testfiles/ActiGraph13_timestamps_headers.csv", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 1
  params_general[["dataFormat"]] = "actigraph_csv"
  params_general[["extEpochData_timeformat"]] = "%d-%m-%Y %H:%M:%S"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_ActiGraph13_timestamps_headers.csv.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 0)
  expect_equal(nrow(M$metashort), 960)
  expect_equal(ncol(M$metashort), 6)
  expect_true(all(c("timestamp", "NeishabouriCount_x", "NeishabouriCount_y", 
                    "NeishabouriCount_z", "ExtStep", "NeishabouriCount_vm") %in% colnames(M$metashort)))
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  

  # Sensewear
  cat("\nSensewear")
  move2folder(system.file("testfiles/sensewear.xls", package = "GGIR")[1], dn)
  params_general[["windowsizes"]][1] = 60
  params_general[["windowsizes"]][2] = 60
  params_general[["windowsizes"]][3] = 120
  params_general[["dataFormat"]] = "sensewear_xls"
  params_general[["extEpochData_timeformat"]] = "%d-%b-%Y %H:%M:%S"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_sensewear.xls.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 0)
  expect_equal(nrow(M$metashort), 60)
  expect_equal(ncol(M$metashort), 4)
  expect_true(all(c("timestamp", "ExtAct", "ExtStep",
                    "ExtSleep") %in% colnames(M$metashort)))
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  # Philips Health Band
  cat("\nPhilips Health Band")
  move2folder(system.file("testfiles/DataList_AH1234567890_PhilipsHealthBand.xlsx",
                          package = "GGIRread")[1], dn)
  move2folder(system.file("testfiles/Sleep_Wake_AH1234567890_PhilipsHealthBand.xlsx",
                          package = "GGIRread")[1], dn)
  params_general = load_params()$params_general
  params_general[["windowsizes"]][1] = 60
  params_general[["dataFormat"]] = "phb_xlsx"
  params_general[["extEpochData_timeformat"]] = "%m-%d-%Y %H:%M:%S"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  
  load(paste0(QCbasis, "/meta_tmp_testdata.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 0)
  expect_equal(nrow(M$metashort), 240)
  expect_equal(ncol(M$metashort), 5)
  expect_true(all(c("timestamp", "ExtAct", "ExtStep", "marker",
                    "ExtSleep") %in% colnames(M$metashort)))
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  cat("\nFitbit")
  dir.create(paste0(dn, "/participant1"), recursive = TRUE)
  move2folder(system.file("testfiles/calories-1995-06-23_Fitbit.json",
                          package = "GGIRread")[1], paste0(dn, "/participant1"))
  move2folder(system.file("testfiles/sleep-1995-06-23_Fitbit.json",
                          package = "GGIRread")[1], paste0(dn, "/participant1"))
  move2folder(system.file("testfiles/steps-1995-06-23_Fitbit.json",
                          package = "GGIRread")[1], paste0(dn, "/participant1"))
  params_general = load_params()$params_general
  params_general[["windowsizes"]][1] = 60
  params_general[["dataFormat"]] = "fitbit_json"
  convertEpochData(datadir = dn, metadatadir = "./output_tmp_testdata",
                   params_general = params_general)
  if (dir.exists(dn))  unlink(dn, recursive = TRUE)
  load(paste0(QCbasis, "/meta_participant1.RData"))
  expect_equal(sum(M$metalong$nonwearscore), 4782)
  expect_equal(nrow(M$metashort), 23925)
  expect_equal(ncol(M$metashort), 4)
  expect_equal(ncol(M$QClog), 10)
  expect_equal(M$QClog$filehealth_2vars_missing, 99.81)
  expect_true(all(c("timestamp", "ExtAct", "ExtStep", "ExtSleep") %in% colnames(M$metashort)))
  
  # Tidy up by deleting output folder
  if (file.exists(outputdir)) unlink(outputdir, recursive = TRUE)
  
  
})
