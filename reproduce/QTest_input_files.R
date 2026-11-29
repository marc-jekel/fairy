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
# the data: number of people asked (n) and number who cringed (k), one row per probability
for (d in names(data_sets)) write.csv(data_sets[[d]], file.path("QTest_input/data", paste0(gsub("[^A-Za-z]+", "_", sub("'s data", "", d)), ".csv")), row.names = FALSE)
all3 <- do.call(rbind, lapply(names(data_sets), function(d) transform(data_sets[[d]], probability = paste0(probability, "_", sub("'s data", "", d)))))
write.csv(all3, "QTest_input/data/all_three_labs_for_Table_E6.csv", row.names = FALSE)

writeLines(c("Input for QTest (https://regenwetterlab.web.illinois.edu/qtest/), written by the R package fairy.",
             "H-representation/: the inequalities of every model without equalities (Tables E3, E5 and E6).",
             "V-representation/: the vertices of the five models with equalities (M5, M6 and the identical replication models);",
             "  QTest builds their H-representation from them.",
             "data/: n (people asked) and frequency (people who cringed) per probability; for Table E6 all three labs in one file.",
             "The steps in QTest are described on https://modeling-for-everyone.eu/posts/qtest-analysis/"), "QTest_input/README.txt")
message("written: QTest_input (", length(models), " models)")
