test_that("Part 4 matches diary IDs from recording filenames", {
  cases = data.frame(idloc = c(2, 5, 6, 7),
                     filename = c("A0007_recording.bin", "ID08 recording.bin",
                                  "P09.recording.bin", "P10-recording.bin"),
                     recording_id = c("A0007", "ID08", "P09", "P10"),
                     diary_id = c("7", "id08", "09", "P10"))

  for (i in seq_len(nrow(cases))) {
    result = g.part4_extractid(cases$idloc[i], cases$filename[i], dolog = TRUE,
                               sleeplog = data.frame(ID = c("other", cases$diary_id[i])))
    expect_identical(result$accid, cases$recording_id[i])
    expect_identical(result$matching_indices_sleeplog, 2L)
  }
})

test_that("Part 4 warns when distinct diary IDs match the same recording", {
  diary = data.frame(ID = c("B7", "C7", "B7", "8"))

  expect_warning(result <- g.part4_extractid(2, "A7_recording.bin", dolog = TRUE,
                                             sleeplog = diary),
                 "matched to more than one entrance.*B7, C7")
  expect_identical(result$matching_indices_sleeplog, c(1L, 3L))
})
