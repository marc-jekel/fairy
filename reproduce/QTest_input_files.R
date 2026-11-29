# Writes the input for QTest, the program with which the data analyses of Online Supplement E (Tables E3, E5 and E6) were computed.
# With these files, the analyses can be repeated in QTest (see the page "Analysis in QTest" on modeling-for-everyone.eu).
# Needs the R package fairy; see https://modeling-for-everyone.eu/posts/fairy/#reproduce
# Run:  Rscript QTest_input_files.R   (writes the folder QTest_input; a few seconds)
source("_models.R")

# ===== PART 1: the fairy. The models of Tables E3, E5 (Models 1 to 10) and E6 (replication models, 3 labs). =====
rep3 <- function(nm, type) fairy_replicate(m[[nm]], 3, type, reduce = FALSE)
models <- c(m, list(M4_identical = rep3("M4", "identical"), M4_joint = rep3("M4", "joint"), M4_substitutable = rep3("M4", "substitutable"),
                    M9_identical = rep3("M9", "identical"), M9_joint = rep3("M9", "joint"), M9_substitutable = rep3("M9", "substitutable"),
                    M10_identical = rep3("M10", "identical"), M10_joint = rep3("M10", "joint"), M10_substitutable = rep3("M10", "substitutable")))
with_equality <- c("M5", "M6", "M4_identical", "M9_identical", "M10_identical")       # QTest reads these from their vertices

# ===== PART 2: the files. =====
dir.create("QTest_input", showWarnings = FALSE); dir.create("QTest_input/H-representation", showWarnings = FALSE)
dir.create("QTest_input/V-representation", showWarnings = FALSE); dir.create("QTest_input/data", showWarnings = FALSE)
# H-representation (inequalities) of every model without equalities
tar_file <- fairy_write_qtest(models[setdiff(names(models), with_equality)], file = file.path(getwd(), "QTest_input/h.tar"), reduce = FALSE)
untar(tar_file, exdir = "QTest_input/H-representation"); unlink(tar_file)
# V-representation (vertices) of the models with equalities, in the format of the app's QTest download (one column per vertex)
for (nm in with_equality) {
  v <- t(as.matrix(fairy_vertices(models[[nm]])))
  writeLines(c(paste0("V", seq_len(ncol(v)), collapse = ","), paste(rep(1, ncol(v)), collapse = ","), "",
               apply(format(round(v, 6), scientific = FALSE, trim = TRUE), 1, paste, collapse = ",")),
             file.path("QTest_input/V-representation", paste0(nm, ".csv")))
}
# the data in QTest's format (button "Load Observations"): first line = number of probabilities, 2, number of data sets, 1 (sets have names);
# then for every data set its name and one line per probability: how many cringed (A) and how many did not (B)
qtest_data <- function(sets, file) {
  out <- paste(nrow(sets[[1]]), 2, length(sets), 1)
  for (nm in names(sets)) out <- c(out, "", paste0('"', nm, '"'), paste(sets[[nm]]$frequency, sets[[nm]]$n - sets[[nm]]$frequency))
  writeLines(out, file)
}
qtest_data(data_sets, "QTest_input/data/data_Tables_E3_E5.txt")                                  # 6 probabilities, three data sets
all3 <- do.call(rbind, unname(data_sets))                                                     # 18 probabilities: lab 1 (Mike), lab 2 (Marc), lab 3 (Meichai)
qtest_data(list("All three labs" = all3), "QTest_input/data/data_Table_E6.txt")

writeLines(c("Input for QTest (https://regenwetterlab.web.illinois.edu/qtest/), written by the R package fairy.",
             "1. Set the number of Gamble pairs: 6 for Tables E3 and E5, 18 for Table E6. A probability is the share of people who cringed (A in QTest).",
             "2. Data (folder data): click Load Observations.",
             "   data_Tables_E3_E5.txt: Mike's, Marc's and Meichai's data (6 probabilities each).",
             "   data_Table_E6.txt: all three labs in one data set (18 probabilities: Mike p1 to p6, then Marc, then Meichai).",
             "3. Models without equalities (folder H-representation): under Probabilistic specifications choose 'From file:' and click its Load button.",
             "4. Models with equalities (folder V-representation: M5, M6 and the identical replication models): in the Theories panel click Load,",
             "   give the theory a name, then under Probabilistic specifications choose 'Mixture from vertices'. QTest computes the inequalities.",
             "More on the steps in QTest: https://modeling-for-everyone.eu/posts/qtest-analysis/"), "QTest_input/README.txt")
message("written: QTest_input (", length(models), " models)")
