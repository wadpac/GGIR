test_that("External feature settings validate per-column types and aggregation", {
  feature = list(FUN = identity, parameters = NULL, expected_sample_rate = 30,
                 expected_unit = "g", colnames = c("activity", "posture"),
                 minlength = 30, outputres = 5, outputtype = c("numeric", "character"))
  validate = function(...) check_myfun(modifyList(feature, list(...)), windowsizes = 10)
  expect_error(validate(), "aggfunction must be provided")
  expect_error(validate(outputtype = rep("numeric", 3)), "one value for each output column")
  expect_error(validate(outputtype = "factor"), "unsupported output type")
  expect_error(validate(aggfunction = mean), "both numeric and character")
  expect_error(validate(aggfunction = list(mean)), "one function for each output column")
  expect_error(validate(aggfunction = list(mean, "identity")), "should be a function object")
  expect_error(validate(aggfunction = "mean"), "a function or a list of functions")
  expect_error(validate(reporttype = 1, outputres = 10), "reporttype.*character")
  expect_error(validate(reporttype = rep("event", 3), outputres = 10), "reporttype.*one value")
  expect_error(validate(reporttype = "unknown", outputres = 10), "unsupported report type")
  expect_equal(validate(aggfunction = list(mean, identity), reporttype = c("scalar", "type")), 0)
})
