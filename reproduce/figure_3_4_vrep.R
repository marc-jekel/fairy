# Reproduces Figures 3 and 4 of the paper: the V-representation (extreme cases) of Model 4 (Figure 3) and Model 6 (Figure 4),
# as numbers (left) and cast in words (right).
# Needs the R package fairy; see https://modeling-for-everyone.eu/reproduce.html
# Run:  Rscript figure_3_4_vrep.R   (writes figure_3_vrep_model4.pdf and figure_4_vrep_model6.pdf)
# (The order of the vertices V1, V2, ... is arbitrary; the script lists them in a fixed order, the app in the order of its algorithm.)
source("_models.R"); source("_table_pdf.R")

sym <- c("\u21ac", "\u21ac", "\u21ac", "\u2661", "\u2661", "\u2661"); cond <- c("C", "T", "A", "C", "T", "A")   # symbols and groups of the six probabilities
nm <- paste0("P^", sym, "_", cond)                                      # plain names (column names of the data)
pname <- function(i) bquote(italic(P)[.(cond[i])]^.(sym[i]))            # typeset: P with the symbol up and the group down
header <- c(list(NULL), lapply(1:6, pname), list(NULL), lapply(1:6, pname))   # first entry: the vertex column

vrep_figure <- function(h, file, title) {
  num   <- as.matrix(fairy_v_table(h))                 # extreme cases as numbers (fractions where needed)
  words <- as.matrix(fairy_words(h))                   # the same extreme cases in words: 0 = none, 1 = all
  colnames(num) <- colnames(words) <- nm
  both <- cbind(num, ` ` = "", words)
  print(both)
  table_pdf(both, file, title, cex = 0.55, header_expr = header)
}
vrep_figure(m$M4, "figure_3_vrep_model4.pdf", "Figure 3: V-representation of Model 4")
vrep_figure(m$M6, "figure_4_vrep_model6.pdf", "Figure 4: V-representation of Model 6")
