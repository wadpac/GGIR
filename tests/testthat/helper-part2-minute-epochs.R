analyse_minute_epochs = function(timestamps, signals, tz = "UTC", qwindow = c(0, 24), myfun) {
  time = format(timestamps, "%Y-%m-%dT%H:%M:%S%z", tz = tz)
  midnights = which(format(timestamps, "%H:%M:%S", tz = tz) == "00:00:00")
  epochs = data.frame(timestamp = time, signals)
  params = load_params()
  params$params_247$qwindow = qwindow
  params$params_general$desiredtz = tz
  external = which(names(epochs) %in% myfun$colnames)
  averageday = as.matrix(signals[seq_len(1440), ])
  averageday[, myfun$colnames[myfun$reporttype == "type"]] = NA

  result = g.analyse.perday(ndays = length(midnights) + 1, firstmidnighti = midnights[1],
                            time = time, nfeatures = 180, midnightsi = midnights,
                            metashort = epochs, averageday = averageday,
                            doiglevels = FALSE, nfulldays = diff(range(midnights)) / 1440,
                            lastmidnight = time[tail(midnights, 1)], ws3 = 60, ws2 = 60,
                            qcheck = rep(0, nrow(epochs)), fname = "recording.csv",
                            sensor.location = "wrist", wdayname = "Monday", tooshort = 0,
                            includedaycrit = 0, doquan = FALSE, quantiletype = 7,
                            doilevels = FALSE, domvpa = FALSE, mvpanames = NULL,
                            wdaycode = 1, ID = "P01", deviceSerialNumber = "device",
                            ExtFunColsi = external, myfun = myfun, params_247 = params$params_247,
                            params_phyact = params$params_phyact, params_general = params$params_general)
  keep = nzchar(result$ds_names)
  summary = as.data.frame(result$daysummary[, keep, drop = FALSE])
  names(summary) = result$ds_names[keep]
  summary
}
