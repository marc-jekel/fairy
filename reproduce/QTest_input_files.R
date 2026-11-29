# Writes the input for QTest, the program with which the data analyses of Online Supplement E (Tables E3, E5 and E6) were computed.
# With these files, the analyses can be repeated in QTest (see the page "Analysis in QTest" on modeling-for-everyone.eu).
# Needs the R package fairy; see https://modeling-for-everyone.eu/posts/fairy/#reproduce
# Run:  Rscript QTest_input_files.R   (writes the folder QTest_input, one subfolder per table; a few seconds)
source("_models.R")

# ===== PART 1: the fairy. The models of Tables E3 and E5 (Models 1 to 10) and of Table E6 (replication models, 3 labs). =====
num <- function(nm) sprintf("Model_%02d", as.integer(sub("M", "", nm)))
e3 <- setNames(m, num(names(m)))
e6 <- list()
for (nm in c("M4", "M9", "M10")) for (type in c("identical", "joint", "substitutable"))
  e6[[paste0(num(nm), "_", type, "_replication")]] <- fairy_replicate(m[[nm]], 3, type, reduce = FALSE)

# ===== PART 2: the files. =====
# a model without equalities: its inequalities (H-representation, .txt); a model with equalities (QTest cannot read them as inequalities):
# its vertices (V-representation, _vertices.csv, in the format of the app's QTest download, one column per vertex)
write_models <- function(models, dir, with_equality) {
  tar_file <- fairy_write_qtest(models[setdiff(names(models), with_equality)], file = file.path(getwd(), dir, "h.tar"), reduce = FALSE)
  untar(tar_file, exdir = dir); unlink(tar_file)
  for (nm in with_equality) {
    v <- t(as.matrix(fairy_vertices(models[[nm]])))
    writeLines(c(paste0("V", seq_len(ncol(v)), collapse = ","), paste(rep(1, ncol(v)), collapse = ","), "",
                 apply(format(round(v, 6), scientific = FALSE, trim = TRUE), 1, paste, collapse = ",")),
               file.path(dir, paste0(nm, "_vertices.csv")))
  }
}
# the data in QTest's format: first line = number of probabilities, 2, number of data sets, 1 (sets have names);
# then for every data set its name and one line per probability: how many cringed (A) and how many did not (B)
write_data <- function(sets, file) {
  out <- paste(nrow(sets[[1]]), 2, length(sets), 1)
  for (nm in names(sets)) out <- c(out, "", paste0('"', nm, '"'), paste(sets[[nm]]$frequency, sets[[nm]]$n - sets[[nm]]$frequency))
  writeLines(out, file)
}
unlink("QTest_input", recursive = TRUE)
for (d in c("QTest_input", "QTest_input/Tables_E3_E5", "QTest_input/Table_E6")) dir.create(d, showWarnings = FALSE)
write_models(e3, "QTest_input/Tables_E3_E5", c("Model_05", "Model_06"))
write_data(data_sets, "QTest_input/Tables_E3_E5/data.txt")                                       # 6 probabilities, three data sets
write_models(e6, "QTest_input/Table_E6", grep("identical", names(e6), value = TRUE))
write_data(list("All three labs" = do.call(rbind, unname(data_sets))), "QTest_input/Table_E6/data.txt")   # 18 probabilities: Mike, Marc, Meichai

writeLines(c("Input for QTest (https://regenwetterlab.web.illinois.edu/qtest/), written by the R package fairy.",
             "Tables_E3_E5/: Models 1 to 10 (6 probabilities) and the data of Mike, Marc and Meichai (three data sets in data.txt).",
             "Table_E6/: the replication models of Models 4, 9 and 10 (identical, joint, substitutable; 18 probabilities) and the data of",
             "  all three labs in one data set (data.txt: Mike p1 to p6, then Marc, then Meichai).",
             "Steps in QTest:",
             "1. Set the number of Gamble pairs: 6 for Tables E3 and E5, 18 for Table E6. A probability is the share of people who cringed (A in QTest).",
             "2. Load data.txt (Load Observations).",
             "3. Model files ending in .txt (inequalities): under Probabilistic specifications choose 'From file:' and click its Load button.",
             "4. Model files ending in _vertices.csv (models with equalities: Models 5 and 6, and the identical replication models):",
             "   in the Theories panel click Load and give the theory a name; then under Probabilistic specifications choose 'Mixture from vertices'.",
             "More on the steps in QTest: https://modeling-for-everyone.eu/posts/qtest-analysis/"), "QTest_input/README.txt")
message("written: QTest_input (", length(e3) + length(e6), " models)")
