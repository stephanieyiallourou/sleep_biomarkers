# Invented inputs only. Generates the synthetic tables from the dictionary and
# checks them with the workbench's structure check, including deliberately
# broken copies, which must report names, types and level labels, never values.
test_that("synthetic inputs match the dictionary and reproduce from the seed", {
  tables <- generate_synthetic_tables(dictionary, blocks, synthetic_effects())
  directory <- tempfile("synthetic-structure-")
  on.exit(unlink(directory, recursive = TRUE))
  main_path <- write_table(tables$main, file.path(directory, "example1.csv"))
  batch_path <- write_table(
    tables$batch,
    file.path(directory, "biomarker_batches.csv")
  )

  expect_length(check_structure(fread(main_path), "main", dictionary), 0L)
  expect_length(check_structure(fread(batch_path), "batch", dictionary), 0L)
  expect_all(
    nrow(tables$main) == 241L,
    !anyDuplicated(tables$main$subject_id),
    tables$batch[
      `Sample Type` == "Plasma",
      uniqueN(sub("_.*", "", `SIMOA ID`))
    ] ==
      2L,
    tables$main$ptau217_mean_conc_plasma > 0 |
      is.na(tables$main$ptau217_mean_conc_plasma)
  )
  # The same seed reproduces identical inputs.
  expect_identical(
    tables$main,
    generate_synthetic_tables(dictionary, blocks, synthetic_effects())$main
  )
})

test_that("input drift is reported by name, type and level label only", {
  main <- generate_synthetic_tables(
    dictionary,
    blocks,
    synthetic_effects()
  )$main
  broken <- copy(main)
  broken[, bmi := NULL]
  broken[, psg_tst := paste0("<", psg_tst)]
  broken[1L, sex := "F"]
  broken[, unused_extra := 1]
  broken[, diabetes_meds := seq_len(.N) + 100.5]
  broken[, depression_meds := paste0("text", seq_len(.N))]
  path <- write_table(broken, tempfile(fileext = ".csv"))
  problems <- check_structure(fread(path), "main", dictionary)
  expect_all(
    "Missing column: bmi" %in% problems,
    "Type of psg_tst: dictionary numeric, file categorical" %in% problems,
    "Undeclared levels of sex: 'F'" %in% problems,
    "Type of diabetes_meds: dictionary categorical, file numeric" %in% problems,
    "depression_meds has more than 10 undeclared levels (not printed)" %in%
      problems,
    length(problems) == 5L,
    !any(grepl("[0-9]{3}", problems))
  )
  expect_error(
    read_checked(path, "main", dictionary),
    "does not match the dictionary"
  )
})
