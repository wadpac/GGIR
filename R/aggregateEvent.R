aggregateEvent = function(metric_name, epochsize,
                          daysummary,  ds_names, fi, di,
                          vari, segmentInfo, myfun = NULL, params_247) {
  anwi_nameindices = segmentInfo$anwi_nameindices
  anwi_index = segmentInfo$anwi_index
  anwi_t0 = segmentInfo$anwi_t0
  anwi_t1 = segmentInfo$anwi_t1
  if ("ilevels" %in% names(myfun) == FALSE) myfun$ilevels = c(0, 80)
  if ("clevels" %in% names(myfun) == FALSE) myfun$clevels = c(0, 30)
  if ("qlevels" %in% names(myfun) == FALSE) myfun$qlevels = c(0.25, 0.5, 0.75)
  if (length(myfun$ilevels) == 0) myfun$ilevels = 0
  if (length(myfun$clevels) == 0) myfun$clevels = 0
  if (length(myfun$qlevels) == 0) myfun$qlevels = 0.5
  acc.thresholds = myfun$ilevels
  cadence.thresholds = myfun$clevels
  qlevels = myfun$qlevels
  event_suffix = ""
  if (all(c("colnames", "reporttype") %in% names(myfun))) {
    reporttypes = rep(myfun$reporttype, length.out = length(myfun$colnames))
    if (sum(reporttypes == "event") > 1) {
      event_suffix = paste0("_", metric_name)
    }
  }
  fi_start = fi
  cadence = vari[, metric_name] * (60/epochsize) # assumption now that cadence is also relevant if the event detected is not steps
  # aggregate per window total
  varnameevent = paste0("ExtFunEvent_tot_", metric_name, anwi_nameindices[anwi_index])
  daysummary[di, fi] = sum(vari[, metric_name])
  ds_names[fi] = varnameevent; fi = fi + 1
  
  # cadence
  varnameevent = paste0("ExtFunEvent_mn_cad", event_suffix,
                        anwi_nameindices[anwi_index])
  daysummary[di, fi] = mean(cadence, na.rm = TRUE)
  ds_names[fi] = varnameevent; fi = fi + 1
  
  # cadence percentiles
  cadence_quantiles = quantile(cadence, probs = qlevels)
  varnameevent = paste0("ExtFunEvent_cad_p", qlevels * 100, event_suffix,
                        anwi_nameindices[anwi_index])
  daysummary[di, fi:(fi + length(qlevels) - 1)] = as.numeric(cadence_quantiles)
  ds_names[fi:(fi + length(qlevels) - 1)] = varnameevent; fi = fi + length(qlevels)
  
  #========================================
  # Identify metrics and define their reporting units
  # Convert acceleration from g to mg and keep other metrics in their original units.
  cn_vari = colnames(vari)
  g_metrics = c("ENMO", "LFENMO", "BFEN", "EN", "HFEN", "HFENplus", "MAD", "ENMOa")
  count_metrics = c("ZCX", "ZCY", "ZCZ", "BrondCount_x", "BrondCount_y",
                    "BrondCount_z", "NeishabouriCount_x", "NeishabouriCount_y",
                    "NeishabouriCount_z", "NeishabouriCount_vm")
  ggir_acc_metrics = c(g_metrics, count_metrics, "ExtAct", "ExtHeartRate")
  ext_scalar_metrics = NULL
  if (all(c("colnames", "reporttype") %in% names(myfun))) {
    ext_reporttypes = rep(myfun$reporttype, length.out = length(myfun$colnames))
    ext_scalar_metrics = myfun$colnames[ext_reporttypes == "scalar"]
  }
  metrics = cn_vari[cn_vari %in% c(ggir_acc_metrics, ext_scalar_metrics) &
                          cn_vari != metric_name]
  
  # External scalars and ExtAct have no common unit. Keep their original values.
  in_g = metrics %in% g_metrics
  scale_factor = ifelse(in_g, 1000, 1)
  unit = rep("", length(metrics))
  unit[in_g] = "_mg"
  unit[metrics %in% count_metrics] = "_cnt"
  unit[metrics == "ExtHeartRate"] = "_bpm"

  #========================================
  # Event totals and mean cadence by acceleration level
  for (ami in seq_along(metrics)) {
    vari[, metrics[ami]] = as.numeric(vari[, metrics[ami]])
    # Apply the intensity thresholds in myfun$ilevels (mg) only to acceleration.
    if (!in_g[ami]) next
    for (ti in 1:length(acc.thresholds)) {
      # step_count per acceleration level
      if (ti < length(acc.thresholds)) {
        acc_level_name = paste0(acc.thresholds[ti], "-", acc.thresholds[ti + 1], "mg",  "_",  metrics[ami])
        whereAccLevel = which(vari[, metrics[ami]] >= (acc.thresholds[ti]/1000) &
                                vari[, metrics[ami]] < (acc.thresholds[ti + 1]/1000))
      } else {
        acc_level_name = paste0("atleast", acc.thresholds[ti], "mg",  "_",  metrics[ami])
        whereAccLevel = which(vari[,metrics[ami]] >= (acc.thresholds[ti]/1000))
      }
      varnameevent = paste0("ExtFunEvent_tot_", metric_name, "_acc", acc_level_name, anwi_nameindices[anwi_index])
      if (length(whereAccLevel) > 0)  {
        daysummary[di, fi] = sum(vari[whereAccLevel, metric_name], na.rm = TRUE)
      } else {
        daysummary[di, fi] = 0
      }
      ds_names[fi] = varnameevent; fi = fi + 1
      
      # cadence per acceleration level
      varnameevent = paste0("ExtFunEvent_mn_cad_acc", acc_level_name,
                            event_suffix, anwi_nameindices[anwi_index])
      if (length(whereAccLevel) > 0)  {
        daysummary[di, fi] = mean(cadence[whereAccLevel], na.rm = TRUE)
      } else {
        daysummary[di, fi] = 0
      }
      ds_names[fi] = varnameevent; fi = fi + 1
    }
  }
  
  #========================================
  # Event totals, time and mean values by cadence level
  for (ti in 1:length(cadence.thresholds)) {
    # define cadence level
    if (ti < length(cadence.thresholds)) {
      cadence_level_name = paste0(cadence.thresholds[ti], "-", cadence.thresholds[ti + 1], "spm")
      whereCadenceLevel = which(cadence >= cadence.thresholds[ti] &
                                  cadence < cadence.thresholds[ti + 1])
    } else {
      cadence_level_name = paste0("atleast", cadence.thresholds[ti], "spm")
      whereCadenceLevel = which(cadence >= cadence.thresholds[ti])
    }
    # cadence per cadence level
    varnameevent = paste0("ExtFunEvent_mn_cad_cad", cadence_level_name,
                          event_suffix, anwi_nameindices[anwi_index])
    if (length(whereCadenceLevel) > 0)  {
      daysummary[di, fi] = mean(cadence[whereCadenceLevel], na.rm = TRUE)
    } else {
      daysummary[di, fi] = 0
    }
    ds_names[fi] = varnameevent; fi = fi + 1
    
    # step count per cadence level
    varnameevent = paste0("ExtFunEvent_tot_", metric_name, "_cad", 
                          cadence_level_name, anwi_nameindices[anwi_index])
    if (length(whereCadenceLevel) > 0)  {
      daysummary[di, fi] = sum(vari[whereCadenceLevel, metric_name], na.rm = TRUE)
    } else {
      daysummary[di, fi] = 0
    }
    ds_names[fi] = varnameevent; fi = fi + 1
    
    # time per cadence level
    varnameevent = paste0("ExtFunEvent_dur_cad", cadence_level_name,
                          event_suffix, anwi_nameindices[anwi_index])
    daysummary[di, fi] = length(whereCadenceLevel) / (60/epochsize)
    ds_names[fi] = varnameevent; fi = fi + 1
    
    for (ami in seq_along(metrics)) {
      # Average each metric over the epochs in this cadence range.
      varnameevent = paste0("ExtFunEvent_mn_", metrics[ami], "_cad",
                            cadence_level_name, event_suffix,
                            anwi_nameindices[anwi_index])
      if (length(whereCadenceLevel) > 0)  {
        daysummary[di,fi] = mean(vari[whereCadenceLevel, metrics[ami]], na.rm = TRUE) * scale_factor[ami]
      } else {
        daysummary[di, fi] = 0
      }
      ds_names[fi] = varnameevent; fi = fi + 1
    }
  }
  #========================================
  # Timing, means and percentiles for the lowest and highest cadence windows (LX/MX)
  if (length(params_247[["winhr"]]) > 0) {
    tseg = c((anwi_t0[anwi_index] - 1) / (3600 / epochsize), anwi_t1[anwi_index] / (3600 / epochsize))
    for (winhr_value in params_247[["winhr"]]) {
      MXLXout = MXLX(Y = cadence, X = winhr_value, epochSize = epochsize,
                     tseg = tseg,
                     resolutionMin = params_247[["M5L5res"]])
      # Describe for MX and LX:
      LXMXwindow_name = anwi_nameindices[anwi_index]
      for (WX in c("L", "M")) {
        # When LX/MX cannot be calculated (e.g., segment shorter than winhr),
        # the variables are still stored (as NA) to keep the columns aligned
        # across days
        LXMXavailable = !all(is.na(MXLXout[, grep("M", names(MXLXout))]))
        if (LXMXavailable) {
          i0 = MXLXout[, grep(paste0("start_", WX, winhr_value), names(MXLXout))]
          i1 = MXLXout[, grep(paste0("end_", WX, winhr_value), names(MXLXout))]
          WXi = i0:i1
        }
        # # Code used to help check that MXLX makes sense with real study data
        # x11()
        # plot(cadence, type = "l")
        # lines(WXi, cadence[WXi], type = "l", col = "red")
        
        # Timing
        daysummary[di, fi] = MXLXout[, which(names(MXLXout) == paste0(WX, winhr_value, "hr"))]
        ds_names[fi] = paste0("ExtFunEvent_", WX, winhr_value, "hr_cad",
                              event_suffix, LXMXwindow_name); fi = fi + 1
        # cadence in the form of mean, percentiles.
        daysummary[di, fi] = ifelse(LXMXavailable, mean(cadence[WXi]), NA)
        ds_names[fi] = paste0("ExtFunEvent_", WX, winhr_value, "_cad_meancad",
                              event_suffix, LXMXwindow_name); fi = fi + 1
        if (length(params_247[["qM5L5"]]) > 0) {
          for (qle in params_247[["qM5L5"]]) {
            daysummary[di, fi] = ifelse(LXMXavailable, quantile(x = cadence[WXi], probs = qle), NA)
            ds_names[fi] = paste0("ExtFunEvent_", WX, winhr_value, "_cad_q",
                                  qle * 100, "cad", event_suffix,
                                  LXMXwindow_name); fi = fi + 1
          }
        }
        for (ami in seq_along(metrics)) {
          # Metric means and percentiles within the cadence window.
          daysummary[di, fi] = ifelse(LXMXavailable, mean(vari[WXi, metrics[ami]]) * scale_factor[ami], NA)
          ds_names[fi] = paste0("ExtFunEvent_", WX, winhr_value, "_cad_mean_",
                                metrics[ami], unit[ami], event_suffix,
                                LXMXwindow_name); fi = fi + 1
          if (length(params_247[["qM5L5"]]) > 0) {
            for (qle in params_247[["qM5L5"]]) {
              daysummary[di, fi] = ifelse(LXMXavailable, quantile(x = vari[WXi, metrics[ami]], probs = qle) * scale_factor[ami], NA)
              ds_names[fi] = paste0("ExtFunEvent_", WX, winhr_value, "_cad_q",
                                    qle * 100, "_", metrics[ami], unit[ami], event_suffix,
                                    LXMXwindow_name); fi = fi + 1
            }
          }
        }
      }
    }
  }
  invisible(list(ds_names = ds_names, daysummary = daysummary, fi = fi))
}
