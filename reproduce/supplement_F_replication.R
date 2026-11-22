# Reproduces the replication analysis of Online Supplement F: Models 4, 9 and 10, each as identical, joint and substitutable
# replication model, fitted to the three hypothetical data sets jointly (Mike's, Marc's and Meichai's data = three labs, 18 probabilities).
# Bayesian p-values (Bp) and Bayes factors (BF, against the unconstrained model) come from multinomineq via fairy_analyze_multinomineq().
# Frequentist p-values (Fp) are computed by QTest and are not part of this script.
# Needs the R packages fairy, multinomineq and coda; see https://modeling-for-everyone.eu/reproduce.html
# Run:  Rscript supplement_F_replication.R   (writes supplement_F_replication.pdf and .csv)
# The substitutable version of Model 10 has 4,032 constraints in 18 dimensions: building it takes 10 to 30 minutes.
source("_models.R"); source("_table_pdf.R")

labs <- list(c(60, 64, 68, 60, 50, 38) , c(150, 160, 170, 150, 125, 95), c(44, 40, 36, 50, 60, 70))
n    <- c(100, 250, 100)                                       # observations per cell in the three labs
dat  <- data.frame(probability = paste0("p", 1:18), n = rep(n, each = 6), frequency = unlist(labs))

settings <- list(bf_samples = 1e6, seed = 2026)
fmt_p  <- function(x) ifelse(is.na(x), "N/A", ifelse(x < 0.001, "<0.001", formatC(x, digits = 2, format = "fg")))
fmt_bf <- function(x) ifelse(x < 1 / settings$bf_samples, paste0("<", formatC(1 / settings$bf_samples, digits = 1, format = "e")),
                      ifelse(x < 1e-3, formatC(x, digits = 2, format = "e"), formatC(x, digits = 3, format = "fg")))

fit <- function(h) {
  for (seed in settings$seed + 0:4) {                # the posterior sampler sometimes cannot start: then try another seed
    r <- fairy_analyze_multinomineq(list(model = h), data = dat, n_p = 18, settings = modifyList(settings, list(seed = seed)))$results
    if (is.finite(r$ppp)) break
  }
  c(Bp = r$ppp, BF = r$bf_0u)
}

rows <- list()
for (nm in c("M4", "M9", "M10")) for (type in c("identical", "joint", "substitutable")) {
  message(nm, " ", type)
  h <- fairy_replicate(m[[nm]], 3, type)
  rows[[length(rows) + 1]] <- c(model = sub("M", "Model ", nm), type = type, setNames(fit(h), c("Bp", "BF")))
}
res <- do.call(rbind, lapply(rows, function(r) data.frame(model = r[[1]], type = r[[2]], Bp = as.numeric(r[[3]]), BF = as.numeric(r[[4]]))))
write.csv(res, "supplement_F_replication.csv", row.names = FALSE)
tab <- data.frame(Model = res$model, `Replication type` = res$type, Bp = fmt_p(res$Bp), BF = fmt_bf(res$BF), check.names = FALSE)
print(tab)
table_pdf(tab, "supplement_F_replication.pdf", "Order-constrained inference for the replication models (all three data sets jointly)", row_names = FALSE, cex = 0.7,
          note = "Bp: Bayesian p-value; BF: Bayes factor against the unconstrained model. Frequentist p-values (Fp) come from QTest and are not shown.")
