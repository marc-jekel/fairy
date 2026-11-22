# Reproduces the data analyses of Online Supplement F: order-constrained inference for the hypothetical cringyness data
# (Mike's data, Marc's replication with 2.5 times the sample size, and Meichai's data), Models 1 to 10.
# Bayesian p-values (Bp) and Bayes factors (BF, against the unconstrained model) come from the R package multinomineq,
# run through fairy_analyze_multinomineq(). Frequentist p-values (Fp) are computed by the software QTest and are not part of this script.
# Needs the R packages fairy, multinomineq and coda; see https://modeling-for-everyone.eu/reproduce.html
# Run:  Rscript supplement_F_data_analysis.R   (writes supplement_F_data_analysis.pdf and .csv; a few minutes)
source("_models.R"); source("_table_pdf.R")

# --- the hypothetical data (frequencies of "cringe" out of n per cell; order p1..p6 as in Table 1 of the supplement) --------------
data_sets <- list(
  "Mike's data"    = data.frame(probability = paste0("p", 1:6), n = 100, frequency = c(60, 64, 68, 60, 50, 38)),
  "Marc's data"    = data.frame(probability = paste0("p", 1:6), n = 250, frequency = c(150, 160, 170, 150, 125, 95)),
  "Meichai's data" = data.frame(probability = paste0("p", 1:6), n = 100, frequency = c(44, 40, 36, 50, 60, 70))
)

settings <- list(bf_samples = 1e6, seed = 2026)     # more samples = more precise Bayes factors

analyse <- function(dat) {
  # one call per model (the models are H-representations, Models 7 and 8 with approximate equalities, Model 10 the mixture)
  res <- lapply(names(m), function(nm) {
    for (seed in settings$seed + 0:4) {      # the posterior sampler sometimes cannot start: then try another seed
      r <- fairy_analyze_multinomineq(setNames(list(m[[nm]]), nm), data = dat, n_p = 6,
                                      settings = modifyList(settings, list(seed = seed)))$results
      if (is.finite(r$ppp) || nm == "M6") break      # Model 6 has exact equalities: no Bayesian p-value (N/A in the paper)
    }
    data.frame(model = nm, Bp = r$ppp, BF = r$bf_0u)
  })
  do.call(rbind, res)
}
res <- lapply(data_sets, analyse)

# --- table: Bp and BF per data set --------------------------------------------------------------------------------------------
fmt_p  <- function(x) ifelse(is.na(x), "N/A", ifelse(x < 0.001, "<0.001", formatC(x, digits = 2, format = "fg")))
# a Bayes factor of 0 means "smaller than the sampler can resolve" (1 / number of samples)
fmt_bf <- function(x) ifelse(x < 1 / settings$bf_samples, paste0("<", formatC(1 / settings$bf_samples, digits = 1, format = "e")),
                      ifelse(x < 1e-3, formatC(x, digits = 2, format = "e"), ifelse(x >= 100, formatC(x, digits = 3, format = "fg"), formatC(x, digits = 2, format = "fg"))))
tab <- do.call(cbind, lapply(names(res), function(d) {
  out <- cbind(fmt_p(res[[d]]$Bp), fmt_bf(res[[d]]$BF)); colnames(out) <- paste(d, c("Bp", "BF")); out }))
rownames(tab) <- sub("M", "Model ", names(m))
print(tab)
write.csv(do.call(rbind, lapply(names(res), function(d) cbind(data = d, res[[d]]))), "supplement_F_data_analysis.csv", row.names = FALSE)
table_pdf(tab, "supplement_F_data_analysis.pdf", "Order-constrained inference for the hypothetical data (Bayesian p and Bayes factor)", cex = 0.6,
          note = "Bp: Bayesian p-value; BF: Bayes factor against the unconstrained model. Frequentist p-values (Fp) come from QTest and are not shown.")
