library(GGIR)
context("gloadlog")
test_that("gloadlog is able to load different log formats", {
  tempdir = "mytestdir"
  if (dir.exists(tempdir) == FALSE) dir.create(tempdir)
  ID = "123A"

  # test that a sleep log with any separator from the set of [,\t |;] can be successfully parsed
  for (sep in c(",", "\t", " ", "|", ";")) {
    create_test_sleeplog_csv(Nnights = 7, advanced = TRUE, sep = sep, type = "sleeplog")
    fn = "testsleeplogfile.csv"
    expect_true(file.exists(fn))

    # rec_starttime = "2016-06-25T20:20:20+0200"
    rec_starttime = format(as.POSIXct("2016-06-25 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
    save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
    cat(paste0("\nLocal timezone: ", Sys.timezone()))
    logs1 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                      meta.sleep.folder = tempdir , desiredtz = "")
    # after deprecating nnights, the whole sleeplog is read (it contains 7 nights)
    # amend tests as needed
    expect_equal(nrow(logs1$sleeplog), 7) 
    expect_equal(ncol(logs1$sleeplog), 5)
    expect_equal(logs1$sleeplog$night, as.character(1:7))
    expect_equal(logs1$sleeplog$sleepwake, c("7:0:2", "7:0:3", "7:0:4", "7:0:5", "7:0:6", "7:0:7", "7:0:8"))
    expect_equal(nrow(logs1$nonwearlog), 8)
    expect_equal(ncol(logs1$nonwearlog), 4)
    expect_equal(nrow(logs1$naplog), 8)
    expect_equal(ncol(logs1$naplog), 6)
    
    # start of accelerometer recording 6 days earlier
    rec_starttime = format(as.POSIXct("2016-06-20 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
    save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
    logs2 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                     meta.sleep.folder = tempdir , desiredtz = "")
    expect_equal(nrow(logs2$sleeplog), 7)
    expect_equal(ncol(logs2$sleeplog), 5)
    expect_equal(logs2$sleeplog$night, as.character(6:12)) # these are nights in the acc recording
    expect_equal(logs2$sleeplog$sleepwake, c("7:0:2", "7:0:3", "7:0:4", "7:0:5", "7:0:6", "7:0:7", "7:0:8"))
    expect_equal(nrow(logs2$nonwearlog), 8)
    expect_equal(ncol(logs2$nonwearlog), 4)
    expect_equal(nrow(logs2$naplog), 8)
    expect_equal(ncol(logs2$naplog), 6)
    
    # start of accelerometer recording 3 days later
    rec_starttime = format(as.POSIXct("2016-06-29 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
    save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
    logs3 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                      meta.sleep.folder = tempdir , desiredtz = "")
    expect_equal(nrow(logs3$sleeplog), 3)
    expect_equal(ncol(logs3$sleeplog), 5)
    expect_equal(logs3$sleeplog$night, as.character(1:3)) # 1:3 because these are the first three nights of the acc recording
    expect_equal(logs3$sleeplog$sleeponset, c("23:0:5", "23:0:6", "23:0:7"))
    expect_equal(nrow(logs3$nonwearlog), 4)
    expect_equal(ncol(logs3$nonwearlog), 4)
    expect_equal(nrow(logs3$naplog), 4)
    expect_equal(ncol(logs3$naplog), 6)
  }
  
  # Test basic sleeplog with only 1 night:
  create_test_sleeplog_csv(Nnights = 1, advanced = FALSE, sep = ",")
  fn = "testsleeplogfile.csv"
  expect_true(file.exists(fn))
  
  # rec_starttime = "2016-06-25T20:20:20+0200"
  rec_starttime = format(as.POSIXct("2016-06-25 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
  save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
  logs4 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                    meta.sleep.folder = tempdir , desiredtz = "")
  expect_equal(nrow(logs4$sleeplog), 1)
  expect_equal(ncol(logs4$sleeplog), 5)
  expect_equal(logs4$sleeplog$night, "1")
  
  
  # Test advanced sleeplog with only 1 night:
  create_test_sleeplog_csv(Nnights = 1, advanced = TRUE, sep = ",")
  fn = "testsleeplogfile.csv"
  expect_true(file.exists(fn))
  rec_starttime = format(as.POSIXct("2016-06-25 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
  save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
  logs5 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                    meta.sleep.folder = tempdir , desiredtz = "")
  expect_equal(nrow(logs5$sleeplog), 1)
  expect_equal(ncol(logs5$sleeplog), 5)
  expect_equal(logs5$sleeplog$night, "1")
  
  
  # Test advanced bedlog:
  create_test_sleeplog_csv(Nnights = 3, advanced = TRUE, sep = ",", type = "bedlog")
  fn = "testsleeplogfile.csv"
  expect_true(file.exists(fn))
  rec_starttime = format(as.POSIXct("2016-06-25 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
  save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
  logs6 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                    meta.sleep.folder = tempdir , desiredtz = "")
  expect_equal(logs6$sleeplog, NULL)
  expect_equal(nrow(logs6$bedlog), 3)
  expect_equal(colnames(logs6$bedlog), c("ID", "night", "duration", "bedstart", "bedend"))
  expect_equal(logs6$bedlog$night, c("1", "2", "3"))
  
  
  # Test advanced bedlog + sleeplog:
  create_test_sleeplog_csv(Nnights = 3, advanced = TRUE, sep = ",", type = "both")
  fn = "testsleeplogfile.csv"
  expect_true(file.exists(fn))
  rec_starttime = format(as.POSIXct("2016-06-25 20:20:20"), "%Y-%m-%dT%H:%M:%S%z")
  save(ID, rec_starttime, file = "mytestdir/dummyms3.RData")
  logs7 = g.loadlog(loglocation = fn, coln1 = 2, colid = 1,
                    meta.sleep.folder = tempdir , desiredtz = "")
  expect_equal(nrow(logs7$sleeplog), 3)
  expect_equal(ncol(logs7$sleeplog), 5)
  expect_equal(nrow(logs7$bedlog), 3)
  expect_equal(ncol(logs7$bedlog), 5)
  expect_equal(logs7$bedlog$bedend[1], "8:0:2")
  expect_equal(logs7$bedlog$bedstart[1], "22:0:1")
  expect_equal(logs7$sleeplog$sleepwake[1], "7:0:2")
  expect_equal(logs7$sleeplog$sleeponset[1], "23:0:1")
  
  if (dir.exists(tempdir)) unlink(tempdir, recursive = TRUE)
  if (file.exists(fn)) unlink(fn, recursive = TRUE)
})

test_that("simple sleep diaries can represent time in bed", {
  filename = tempfile(fileext = ".csv")
  on.exit(unlink(filename), add = TRUE)
  write.csv(data.frame(ID = c("A01", "A02"), bedtime = c("22:30", "01:15"),
                       outofbed = c("07:00", "06:45")), filename, row.names = FALSE)
  result = g.loadlog(loglocation = filename, coln1 = 2, colid = 1, sleepwindowType = "TimeInBed")

  expect_null(result$sleeplog)
  expect_equal(result$bedlog$ID, c("A01", "A02"))
  expect_equal(as.numeric(result$bedlog$duration), c(8.5, 5.5))
})

test_that("sleep diaries reject duplicate participant rows", {
  filename = tempfile(fileext = ".csv")
  on.exit(unlink(filename), add = TRUE)
  write.csv(data.frame(ID = c("A01", "A01"), onset = c("22:30", "23:00"),
                       wake = c("07:00", "07:30")), filename, row.names = FALSE)

  expect_error(g.loadlog(loglocation = filename, coln1 = 2, colid = 1),
               "duplicated entries.*A01")
})

test_that("dated sleep diaries align imputation codes and pre-dawn recording starts", {
  dir = tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  milestones = file.path(dir, "ms3.out")
  dir.create(milestones)
  ID = "A01"
  rec_starttime = "2024-01-01T03:00:00+0000"
  save(ID, rec_starttime, file = file.path(milestones, "recording.RData"))
  filename = file.path(dir, "diary.csv")
  diary = data.frame(ID = ID, date1 = "2024-01-01", onset1 = "23:00:00",
                     date2 = "2024-01-02", wakeup2 = "07:00:00", impute2 = "code 2",
                     onset2 = "22:30:00", date3 = "2024-01-03", wakeup3 = "06:30:00",
                     impute3 = "code -1")
  write.csv(diary, filename, row.names = FALSE)

  logs = g.loadlog(loglocation = filename, coln1 = 2, colid = 1,
                   meta.sleep.folder = milestones, desiredtz = "UTC")

  expect_equal(logs$sleeplog$ID, rep(ID, 2))
  expect_equal(logs$sleeplog$night, c("2", "3"))
  expect_equal(as.numeric(logs$sleeplog$duration), c(8, 8))
  expect_equal(logs$imputecodelog$ID, rep(ID, 2))
  expect_equal(logs$imputecodelog$date, as.Date(c("2024-01-01", "2024-01-02")))
  expect_equal(logs$imputecodelog$imputecode, c("2", "-1"))

  diary$date3 = diary$date2
  write.csv(diary, filename, row.names = FALSE)
  expect_error(g.loadlog(loglocation = filename, coln1 = 2, colid = 1,
                         meta.sleep.folder = milestones, desiredtz = "UTC"),
               "A01 has duplicate dates.*2024-01-02")
})
