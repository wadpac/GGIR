test_that("Part 2 QC plots label temperature, counts, and each type of masking", {
  start = as.POSIXct("2024-01-01 06:00:00", tz = "UTC")
  timestamps = format(start + (0:47) * 3600, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  M = list(windowsizes = c(3600, 3600, 3600),
           metalong = data.frame(timestamp = timestamps,
                                 nonwearscore = rep(0:3, 12),
                                 temperaturemean = rep(c(26, 29), 24)),
           metashort = data.frame(timestamp = timestamps, ENMO = rep(0.1, 48)))
  IMP = list(rout = cbind(nonwear = seq_along(timestamps) %in% c(1:4, 45:48),
                          clipping = seq_along(timestamps) %in% 5:8,
                          additional = seq_along(timestamps) %in% 10:12,
                          protocol = seq_along(timestamps) %in% 14:18))
  I = list(filename = "participant_______session.bin", monc = MONITOR$GENEACTIV,
           monn = "geneactive", dformc = FORMAT$BIN)

  plot_labels = function(IMP, M, I) {
    labels = character()
    capture_plot = function(..., xlab, ylab, main = "") {
      labels <<- c(labels, main, if (is.character(ylab)) ylab)
      graphics::plot(..., xlab = xlab, ylab = ylab, main = main)
    }
    capture_legend = function(..., legend) {
      labels <<- c(labels, legend)
      graphics::legend(..., legend = legend)
    }
    plot_fixture = g.plot
    environment(plot_fixture) = list2env(list(plot = capture_plot, legend = capture_legend),
                                         parent = environment(plot_fixture))
    path = tempfile(fileext = ".pdf")
    on.exit(unlink(path), add = TRUE)
    grDevices::pdf(path)
    tryCatch(plot_fixture(IMP, M, I, durplot = 2), finally = grDevices::dev.off())
    labels
  }

  labels = plot_labels(IMP, M, I)
  for (label in c("participantsession.bin", "Temp.", "not worn", "signal clipping",
                  "also not worn", "study protocol masked", "Non-wear score")) {
    expect_true(any(grepl(label, labels, fixed = TRUE)), info = label)
  }

  I$monc = MONITOR$ACTIGRAPH
  I$monn = "actigraph"
  I$dformc = FORMAT$CSV
  M$metashort = data.frame(timestamp = c(timestamps, "2024-01-03 06:00:00"),
                           ActivityCounts = rep(800, 49))
  labels = plot_labels(IMP, M, I)
  expect_true("ActivityCounts (counts)" %in% labels)
  expect_false("Temp. (C)" %in% labels)
})
