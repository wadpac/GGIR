library(GGIR)

test_that("Count-based inactivity algorithms classify both available count channels", {
  epoch = 5
  per_minute = 60 / epoch
  minutes = 60
  counts = rep(c(rep(600, 20), rep(0, 20), rep(600, 20)) / per_minute, each = per_minute)
  time = seq_along(counts) * epoch
  for (algorithm in c("Sadeh1994", "ColeKripke1992", "Galland2012", "Oakley1997")) {
    result = HASIB(HASIB.algo = algorithm, time = time, ws3 = epoch,
                   zeroCrossingCount = counts, NeishabouriCount = counts * 2,
                   oakley_threshold = 40)
    expect_identical(names(result), paste0(algorithm, c("_ZC", "_Neishabouri")))
    expect_equal(nrow(result), minutes * per_minute)
    expect_true(all(result[35 * per_minute, ] == 1), info = algorithm)
    expect_true(all(result[10 * per_minute, ] == 0), info = algorithm)
  }
  expect_error(HASIB("ColeKripke1992", time = time, ws3 = 120, zeroCrossingCount = counts),
               "epochs larger than 1 minute")
  expect_error(HASIB("Oakley1997", time = time, ws3 = 120, zeroCrossingCount = counts),
               "epoch sizes up to 1 minute")
})

test_that("Angle-based inactivity distinguishes constant angles from frequent posture changes", {
  time = seq(5, 600, by = 5)
  inactivity = function(angle) {
    HASIB("vanHees2015", timethreshold = 5, anglethreshold = 5,
          time = time, anglez = angle, ws3 = 5)$T5A5
  }
  expect_equal(inactivity(rep(20, length(time))), rep(1, length(time)))
  expect_equal(inactivity(rep(c(-25, 25), length.out = length(time))), rep(0, length(time)))
})

test_that("NotWorn classifies a sustained zero-activity stretch", {
  activity = c(rep(0.1, 15), rep(0, 30), rep(0.2, 15))
  result = HASIB("NotWorn", ws3 = 60, activity = activity)
  expect_identical(names(result), "NotWorn")
  expect_equal(which(result$NotWorn == 1), 18:43)
  expect_equal(HASIB("NotWorn", ws3 = 300, activity = rep(0, 12))$NotWorn, rep(1, 12))
})
context("HASIB")
test_that("HASIB generate correct output", {
  skip_on_cran()
  time = seq(as.POSIXlt(x = "2021-3-3 15:00:00", tz = "Europe/Amsterdam"),
             as.POSIXlt(x = "2021-3-3 16:05:00", tz = "Europe/Amsterdam"), by = 5)
  tmp = c(rep(0, 10), 10, 20, 30, rep(30, 310), 20, 10, -5, -20, 0, -15, -30, rep(-40, 400))
  anglez = c(tmp, rep(0, length(time) - length(tmp)))
  set.seed(1245)
  zeroCrossingCount = round(abs(rnorm(n = length(anglez), mean = 0, sd = 50)))
  zeroCrossingCount[40:500] = 0
  vanHees2015 = HASIB(HASIB.algo = "vanHees2015", timethreshold = 5, anglethreshold = 5, 
                   time = time, anglez = anglez, ws3 = 5, zeroCrossingCount = c())
  Sadeh1994 = HASIB(HASIB.algo = "Sadeh1994", timethreshold = c(), anglethreshold = c(), 
                      time = time, anglez = c(), ws3 = 5, zeroCrossingCount = zeroCrossingCount)
  ColeKripke1992 = HASIB(HASIB.algo = "ColeKripke1992", timethreshold = c(), anglethreshold = c(), 
                    time = time, anglez = c(), ws3 = 5, zeroCrossingCount = zeroCrossingCount)
  Galland2012 = HASIB(HASIB.algo = "Galland2012", timethreshold = c(), anglethreshold = c(), 
                    time = time, anglez = c(), ws3 = 5, zeroCrossingCount = zeroCrossingCount)
  Oakley1997 = HASIB(HASIB.algo = "Oakley1997", timethreshold = c(), anglethreshold = c(), 
                     time = time, anglez = c(), ws3 = 5, zeroCrossingCount = zeroCrossingCount,
                     oakley_threshold = 20)
  
  expect_equal(nrow(vanHees2015), 781)
  expect_equal(nrow(Sadeh1994), 781)
  expect_equal(nrow(Galland2012), 781)
  expect_equal(nrow(ColeKripke1992), 781)
  expect_equal(nrow(Oakley1997), 781)
  expect_equal(length(which(vanHees2015[,1] == 1)), 713)
  expect_equal(length(which(Sadeh1994[,1] == 1)), 372)
  expect_equal(length(which(ColeKripke1992[,1] == 1)), 372)
  expect_equal(length(which(Galland2012[,1] == 1)), 396)
  expect_equal(length(which(Oakley1997[,1] == 1)), 435)
})
