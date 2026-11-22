# Reproduces Table 4 of the paper: replication models (identical, joint, substitutable) for r = 3 labs.
# Needs the R package fairy; see https://modeling-for-everyone.eu/reproduce.html
# Run:  Rscript table_4_replication.R   (writes table_4_replication.csv)
# Note: the substitutable version of Model 10 (46,739 vertices, 4,032 constraints) takes hours (removing redundant constraints in 18 dimensions); set include_model_10 <- TRUE below to add Model 10.
source("_models.R"); source("_table_pdf.R")

include_model_10 <- FALSE    # TRUE adds Model 10; its substitutable version takes hours, so it is off by default

set.seed(2026)                                   # the volume of the 18-dimensional substitutable model is a random-walk estimate (volesti)

rep_table <- function(h, r = 3) {
  ident <- fairy_info(fairy_replicate(h, r, "identical"), volume = FALSE)
  joint <- fairy_info(fairy_replicate(h, r, "joint"), method = "exact")
  sub_h <- fairy_replicate(h, r, "substitutable")
  subst <- fairy_info(sub_h, volume = FALSE)
  subst$max_bf <- fairy_max_bf(sub_h, method = "volesti")     # an estimate (about 1.3e11 to 1.5e11 depending on the seed); the paper reports 1.37e11
  ident$max_bf <- NA_real_                       # volume zero: no upper bound
  out <- rbind(identical = ident, joint = joint, substitutable = subst)
  out[, c("dim", "vertices", "inequalities", "equalities", "max_bf")]
}

t4 <- do.call(rbind, lapply(c("M4", "M9", if (include_model_10) "M10"), function(nm)
  cbind(model = sub("M", "Model ", nm), rep_table(m[[nm]]), type = c("identical", "joint", "substitutable"))))
print(t4)
write.csv(t4, "table_4_replication.csv", row.names = FALSE)
pdf_tab <- data.frame(Model = t4$model, Version = t4$type, Dimension = t4$dim, Vertices = t4$vertices, Inequalities = t4$inequalities,
                      Equalities = t4$equalities, `Max Bayes factor` = ifelse(is.na(t4$max_bf), "none (volume 0)", format(signif(t4$max_bf, 3), scientific = TRUE)), check.names = FALSE)
table_pdf(pdf_tab, "table_4_replication.pdf", "Table 4: replication models, r = 3 labs", row_names = FALSE, cex = 0.7)
