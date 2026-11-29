# Reproduces Tables E3 and E5 of Online Supplement E (without the frequentist p-values): order-constrained inference for the hypothetical cringyness data
# (Mike's data, Marc's replication with 2.5 times the sample size, and Meichai's data), Models 1 to 10.
# Bayesian p-values (Bp) and Bayes factors (BF, against the unconstrained model) come from the R package multinomineq,
# run through fairy_analyze_multinomineq(). Frequentist p-values (Fp) are computed by the software QTest and are not part of this script.
# Needs the R packages fairy (0.7.2 or newer), multinomineq and coda; see https://modeling-for-everyone.eu/posts/fairy/#reproduce
# Run:  Rscript Tbl_E3_E5_DataAnalysis.R   (writes Tbl_E3_DataAnalysis.pdf and Tbl_E5_DataAnalysis.pdf; 4 to 7 minutes)
source("_models.R"); source("_table_pdf.R")


# ===== PART 1: the fairy. This is all that is needed to get the numbers. =====
# the hypothetical data (Mike's, Marc's and Meichai's; Tables E2 and E4) are defined in _models.R: data_sets

settings <- list(bf_samples = 1e6, seed = 2026)     # more samples = more precise Bayes factors

# Some Bayes factors are so small that not one sample falls inside the model: the plain estimate is 0. multinomineq can then
# compute them stepwise (one constraint after the other). This takes longer, so it is switched on for the cells where it finishes:
stepwise_cells <- list("Mike's data" = c("M3", "M7", "M8"), "Meichai's data" = "M8")                   # about 3 minutes together
# Model 8 is tiny, and with Marc's data not one sample falls inside: 100 million samples give a much tighter upper limit
more_samples <- list("Marc's data" = c(M8 = 1e8))
stepwise <- list(step_zero = TRUE, step_samples = 1e5, step_min = 200, step_burnin = 20)             # settings of the stepwise method

analyse <- function(dat, who) {
  # one call per model (the models are H-representations, Models 7 and 8 with approximate equalities, Model 10 the mixture)
  res <- lapply(names(m), function(nm) {
    use <- if (nm %in% stepwise_cells[[who]]) c(settings, stepwise) else settings
    if (length(use) > length(settings)) message(who, ", ", nm, ": stepwise")
    if (nm %in% names(more_samples[[who]])) { use$bf_samples <- more_samples[[who]][[nm]]; message(who, ", ", nm, ": more samples") }
    for (seed in settings$seed + 0:19) {     # the posterior sampler sometimes breaks down (most often for Model 6, exact equalities): then try another seed
      r <- fairy_analyze_multinomineq(setNames(list(m[[nm]]), nm), data = dat, n_p = 6,
                                      settings = modifyList(use, list(seed = seed)))$results
      if (is.finite(r$ppp)) break      # Model 6: exact equalities are only approximated by multinomineq (thin slabs), and about every second seed fails
    }
    data.frame(model = nm, Bp = r$ppp, BF = r$bf_0u, upper = r$bf_0u_ci95,        # upper: upper end of multinomineq's interval
               stepwise = grepl("stepwise", r$note))
  })
  do.call(rbind, res)
}
res <- Map(analyse, data_sets, names(data_sets))
print(res)       # Bayesian p-value (Bp) and Bayes factor (BF) for every model and data set


# ===== PART 2: layout only (formatting for the PDF); not needed for the result. =====
fmt_p  <- function(x) ifelse(is.na(x), "N/A", ifelse(x < 0.001, "<0.001", formatC(x, digits = 2, format = "fg")))
num <- function(x) trimws(ifelse(x < 1e-3, formatC(x, digits = 2, format = "e"), ifelse(x >= 100, formatC(x, digits = 3, format = "fg"), formatC(x, digits = 2, format = "fg"))))
up  <- function(x) { step <- 10^(floor(log10(x)) - 1); num(ceiling(x / step) * step) }                 # rounded up: stays an upper limit
# an estimate of 0 means that no sample fell inside the model: then the upper end of multinomineq's interval is shown
fmt_bf <- function(r) mapply(function(x, u, s) if (x > 0) paste0(num(x), if (s) " *" else "") else if (is.finite(u) && u > 0) paste0("< ", up(u)) else "not resolved", r$BF, r$upper, r$stepwise)
# the Bayes factors as reported in Tables E3 and E5 of the Online Supplement (Models 1 to 10), shown next to the script's values
supplement <- list("Mike's data"    = c("< 0.1", "0.002", "< 1e-7", "< 1e-7", "0.083", "< 1e-5", "< 1e-5", "0.22", "100", "22.5"),
                   "Marc's data"    = c("0.01", "< 1e-5", "< 1e-16", "< 1e-16", "< 1e-8", "< 1e-13", "< 1e-11", "< 1e-5", "194", "22.5"),
                   "Meichai's data" = c("2.9", "0.8", "28", "198", "< 0.001", "< 0.001", "< 0.01", "< 0.01", "< 1e-10", "22.4"))
tab <- do.call(cbind, lapply(names(res), function(d) {
  out <- cbind(fmt_p(res[[d]]$Bp), fmt_bf(res[[d]]), supplement[[d]]); colnames(out) <- paste(d, c("Bp", "BF", "BF (Supplement)")); out }))
rownames(tab) <- sub("M", "Model ", names(m))
note <- paste(c("Bp: Bayesian p-value; BF: Bayes factor against the unconstrained model. Frequentist p-values (Fp) come from QTest and are not shown.",
              "* No sample fell inside the model: computed with the stepwise method of multinomineq (an estimate; it can be off by some tens of percent).",
              "< : not one of the random samples fell inside the model, so the script can only give an upper limit (the upper end of the interval that",
              "    multinomineq reports); the more samples, the lower this limit can go. For these cells the Supplement reports a smaller value or also an upper limit.",
              "BF (Supplement): the value in the Online Supplement, computed with QTest (input files: QTest_input_files.R).",
              "Model 6 has an exact equality, which multinomineq approximates (a thin slab around it): its values are estimates."), collapse = "\n")
e5 <- grepl("^Meichai", colnames(tab))                  # Table E3: Mike's data and Marc's replication; Table E5: Meichai's data
table_pdf(tab[, !e5], "Tbl_E3_DataAnalysis.pdf", "Table E3: Mike's data and Marc's replication (Bayesian p and Bayes factor)", cex = 0.6, note = note)
table_pdf(tab[, e5], "Tbl_E5_DataAnalysis.pdf", "Table E5: Meichai's data (Bayesian p and Bayes factor)", cex = 0.6, note = note)
