# Reproduces Figure 2 of the paper: the fairy's minimal description (H-representation) of Model 4.
#
# Needs the R package fairy (https://github.com/marc-jekel/fairy, folder pkg):
#   install.packages("remotes"); remotes::install_github("marc-jekel/fairy", subdir = "pkg")
# Run:  Rscript figure_2_hrep_model4.R      (writes figure_2_hrep_model4.pdf and .png next to the script)

library(fairy)

# --- Model 4 ------------------------------------------------------------------------------
# six probabilities: p1..p3 = P(->)_C, P(->)_T, P(->)_A (joke type 1) and p4..p6 = P(heart)_C, P(heart)_T, P(heart)_A (joke type 2)
model4 <- "p1 > p2 > p3; p4 < p5 < p6; p1 < p4; p2 < p5; p3 < p6"
h <- fairy_h(model4, n_p = 6)

# the non-redundant constraints, one per row (the paper shows them as "left side <= right side")
tab <- fairy_h_table(h, style = "text")
print(tab)
parts <- strsplit(tab$Constraint, " <= ", fixed = TRUE)   # "p2 <= p1" -> "p2", "p1"
lhs <- vapply(parts, `[`, "", 1); rhs <- vapply(parts, `[`, "", 2)

# --- drawing ------------------------------------------------------------------------------
# colour and typeset name of every probability (the colours of the app)
cols  <- c("#2f5fe0", "#d62728", "#10a050", "#e08a1a", "#8a3fd0", "#1f9ab5")
sym   <- c("↬", "↬", "↬", "♡", "♡", "♡")      # looparrowright, heart
cond  <- c("C", "T", "A", "C", "T", "A")
pname <- function(i) bquote(italic(P)[.(cond[i])]^.(sym[i]))

# a row's side such as "p3" or "1" or "0" -> expression
side <- function(s) {
  if (grepl("^p[1-6]$", s)) pname(as.integer(substring(s, 2))) else s
}
col_of <- function(s) if (grepl("^p[1-6]$", s)) cols[as.integer(substring(s, 2))] else "black"

draw <- function() {
  n <- nrow(tab)
  op <- par(mar = c(0.4, 0.4, 0.4, 0.4), family = "serif"); on.exit(par(op))
  plot.new(); plot.window(xlim = c(0, 1), ylim = c(n + 0.5, 0.5))
  for (r in seq_len(n)) {
    if (r %% 2 == 0) rect(0.2, r - 0.5, 0.8, r + 0.5, col = "#f3f5f9", border = NA)
    l <- lhs[r]; rr <- rhs[r]
    text(0.38, r, side(l), col = col_of(l), adj = 1, cex = 1.2)
    text(0.5,  r, "≤", cex = 1.2)
    text(0.62, r, side(rr), col = col_of(rr), adj = 0, cex = 1.2)
  }
}

grDevices::cairo_pdf("figure_2_hrep_model4.pdf", width = 5, height = 2.8); draw(); dev.off()
grDevices::png("figure_2_hrep_model4.png", width = 1500, height = 840, res = 300, type = "cairo"); draw(); dev.off()
message("written: figure_2_hrep_model4.pdf / .png")
