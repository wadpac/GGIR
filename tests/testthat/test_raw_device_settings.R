test_that("Raw-data chunk lengths and clipping thresholds follow the device format", {
  rawdata = list(chunksize = 0.5, nonwear_range_threshold = 45,
                 rmc.dynamic_range = 6, rmc.noise = 0.01)
  settings = function(monitor, format, serial = "", sf = 50) {
    get_nw_clip_block_params(monitor, format, serial, sf, rawdata)
  }

  expect_equal(settings(MONITOR$GENEA, FORMAT$BIN, sf = 80)$blocksize, round(21467 / 2))
  expect_equal(settings(MONITOR$ACTIGRAPH, FORMAT$GT3X, "CLE123")$clipthres, 5.5)
  expect_equal(settings(MONITOR$ACTIGRAPH, FORMAT$GT3X, "MOS123")$clipthres, 7.5)
  expect_equal(settings(MONITOR$ACTIGRAPH, FORMAT$CSV, "NEO123")$clipthres, 5.5)
  expect_equal(settings(MONITOR$ACTIGRAPH, FORMAT$GT3X)$blocksize, 12 * 3600)
  expect_equal(settings(MONITOR$AXIVITY, FORMAT$CWA, sf = 100)$blocksize, 12 * 3600 * 100 / 80)
  expect_equal(settings(MONITOR$AXIVITY, FORMAT$CSV)$blocksize, 14512 / 2)
  expect_equal(settings(MONITOR$PARMAY_MTX, FORMAT$BIN)$blocksize, 360)
  expect_equal(settings(MONITOR$MOVISENS, FORMAT$BIN),
               list(clipthres = 15.5, blocksize = 50 * 86400, sdcriter = 0.013, racriter = 0.045))
  expect_equal(settings(MONITOR$VERISENSE, FORMAT$CSV)$racriter, 0.20)
  expect_equal(settings(MONITOR$AD_HOC, FORMAT$AD_HOC_CSV),
               list(clipthres = 6, blocksize = 14512 / 2, sdcriter = 0.012, racriter = 0.045))
  rawdata$rmc.noise = NULL
  expect_error(settings(MONITOR$AD_HOC, FORMAT$AD_HOC_CSV), "rmc.noise not specified")
})

test_that("CSV decimal detection reads past zeros and accepts an ad-hoc override", {
  path = tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  original = options(OutDec = ".")
  on.exit(options(original), add = TRUE)

  writeLines(character(), path)
  expect_error(g.dotorcomma(path, FORMAT$CSV, MONITOR$ACTIGRAPH), "Problem with reading .csv")
  writeLines(c(rep("0,0", 10101), rep('1,"0,25"', 10)), path)
  expect_identical(g.dotorcomma(path, FORMAT$CSV, MONITOR$ACTIGRAPH), ",")
  writeLines(c(rep("0,0", 101), rep("1,0.25", 10)), path)
  expect_identical(g.dotorcomma(path, FORMAT$CSV, MONITOR$ACTIGRAPH), ".")
  expect_identical(g.dotorcomma(path, FORMAT$CSV, MONITOR$ACTIGRAPH,
                               rmc.firstrow.acc = 1, rmc.dec = ","), ",")
})

test_that("Movisens temperature is resampled at the actual sensor frequency", {
  workspace = tempfile("ggir-unisens-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  acceleration = file.path(workspace, "acc.bin")
  writeBin(rep(c(0L, 0L, 1000L), 256), acceleration, size = 2L, endian = "little")
  writeBin(as.integer(20:27), file.path(workspace, "temp.bin"), size = 2L, endian = "little")
  signal = function(id, sample_rate, channels, scale) {
    c(paste0('<signalEntry id="', id, '" dataType="int16" sampleRate="', sample_rate,
             '" adcResolution="16" lsbValue="', scale, '">'),
      '<binFileFormat endianess="LITTLE" />', paste0('<channel name="', channels, '" />'),
      '</signalEntry>')
  }
  inspect = list(monc = MONITOR$MOVISENS, dformc = FORMAT$BIN, sf = 64)
  for (temp_hz in c(1, 2)) {
    writeLines(c('<unisens xmlns="http://www.unisens.org/unisens2.0" version="2.0">',
                 signal("acc.bin", 64, c("accX", "accY", "accZ"), 0.001),
                 signal("temp.bin", temp_hz, "temp", 1), '</unisens>'),
               file.path(workspace, "unisens.xml"))
    block = g.readaccfile(acceleration, blocksize = 300, blocknumber = 1,
                          filequality = list(filecorrupt = FALSE, filetooshort = FALSE),
                          ws = 1, inspectfileobject = inspect)
    expect_true(block$isLastBlock)
    expect_equal(nrow(block$P$data), 256)
    expect_equal(block$P$data$z, rep(1, 256))
    expect_equal(as.numeric(block$P$data$temperature), seq(20, 19 + 4 * temp_hz, length.out = 256))
  }
})
