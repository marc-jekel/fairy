# Modeling Fairy App

A Shiny app for specifying, testing, and exporting probabilistic order-constrained
models — the kind of linear inequality/equality systems over choice probabilities
used with tools like [QTest](https://regenwetterlab.web.illinois.edu/qtest/) and
[multinomineq](https://www.dwheck.de/software/multinomineq/).

**Live app:** https://modeling-for-everyone.eu/posts/fairy/
(embeds the app directly from https://fairy.decision-research.de/)

**Authors:** Marc Jekel, Michel Regenwetter, Meichai Chen, Emily N. Line

**Article:** Jekel, M., Regenwetter, M., Chen, M., & Line, E. N. (in press).
"Wait, what are you saying, exactly?" A theoretical framework for codifying and
evaluating verbal hypotheses about proportions. *Psychological Review.*
The Online Supplement of the accepted article is in the folder [`paper/`](paper).
The joke-cringeyness example used throughout the app's tutorial is the article's
running example.

**Accompanying work:**
- Tutorial: the [live-app page above](https://modeling-for-everyone.eu/posts/fairy/)
  is also the full write-up, walking through H-/V-representations, QTest,
  and how to use the app on that same example, alongside the embedded app
  itself.
- Reproducing the article: the [Reproduce tab](https://modeling-for-everyone.eu/posts/fairy/#reproduce)
  of the app page has an R script for every figure and table that the fairy produces;
  the scripts are also in the folder [`reproduce/`](reproduce).
- Run the scripts in the browser, without installing anything:
  [![Binder](https://mybinder.org/badge_logo.svg)](https://mybinder.org/v2/gh/marc-jekel/fairy/HEAD?urlpath=rstudio)
  — RStudio opens in the folder `reproduce`; in its Terminal tab, type `Rscript run_all.R`

> 🧚 The app is under active development. Found a bug? [Open an issue](https://github.com/marc-jekel/fairy/issues) or [send an email](mailto:mjekel@uni-koeln.de?subject=bug-report%20fairy%20app).
> For computationally heavier models, running it locally (see below) is faster
> than the hosted version.

## What it does

- Define one or more models as linear constraints over named probabilities
  (`p1`, `p2`, ... or custom names), including equalities, shared constraints
  across models, and repeated/replicated items (joint, substitutable,
  identical, or averaged).
- Combine models via intersection or mixture, and compare them side by side.
- Compute and display each model's H-representation (inequality system) and
  V-representation (vertices), with Aligned/Compact layout and optional
  per-parameter coloring.
- Export models for downstream analysis:
  - **QTest** H-representation (`.txt`) — equalities are eliminated by
    substitution first, since QTest's format has no way to express `=`.
  - **multinomineq** H-representation (`A`/`b` CSV pairs) — equalities are
    kept as two inequality rows instead, preserving the full parameter space.
  - LaTeX (H- and V-representation).
- Run parsimony analysis (volume/dimensionality by algorithm) across models.
- Plot polytopes and edge cases.
- Upload/download the full app state as `.xlsx`.

## R package: `fairy`

Everything the app computes is also available as an R package, for scripts and
reproducible analyses. It lives in the folder [`pkg/`](pkg) of this repository:

```r
# install.packages("remotes")
remotes::install_github("marc-jekel/fairy", subdir = "pkg", build_vignettes = TRUE)
library(fairy)

fairy_constraints("p1 > p2 > p3")   # H-representation as readable constraints
fairy_words("p1 > p2 > p3")         # extreme cases (V-representation), in words
fairy_max_bf("p1 > p2 > p3", method = "exact")   # parsimony: largest possible Bayes factor (6)
```

It also builds intersections, mixtures, and replication models (identical, joint,
substitutable), compares sets of models, and writes QTest / multinomineq files.

Documentation, openable without R:

- **Overview of all functions** with the constraint syntax and an example for each:
  [HTML](pkg/doc/fairy.html) / [PDF](pkg/doc/fairy.pdf), or `vignette("fairy")` after installing.
- **Reproducing the paper and its supplement** (the cringeyness study, Tables 1 and 2, and the
  Heuristic-Systematic Model case study), entering each model as a constraint string:
  [HTML](pkg/doc/paper-examples.html) / [PDF](pkg/doc/paper-examples.pdf), or `vignette("paper-examples")`.
- [`pkg/README.md`](pkg/README.md): the list of all functions.

## Running locally

Requires R and the packages the app loads at the top of `app.R` (installed
automatically via `install.packages()` on first run if missing). Then, from
this directory:

```r
shiny::runApp("app.R")
```

## Project files

- `app.R` — the entire app (UI + server).
- `pkg/` — the `fairy` R package (see above), with tests that check every number
  reproduced from the paper.
- `fairy.Rproj` — RStudio project file (not tracked in git — generate your
  own via RStudio's *New Project > Existing Directory* if you want one).
- `paper/` — the Online Supplement of the accepted article.
- `reproduce/` — the R scripts that rebuild the figures and tables of the article.
- `binder/` — the setup for running the scripts in the browser with Binder.

## Contributing / bugs

This is a research tool under active development. Bug reports and feedback
are very welcome — email mjekel@uni-koeln.de or open an issue on this repo.

## Tests

- R package: `devtools::test("pkg")`
- App helpers (the functions of `app.R` that read the specification text: chains, duplicates, tolerances):
  `Rscript -e 'testthat::test_file("tests/test-app-helpers.R")'`


## Publishing

`./deploy.sh` reads the server and folder from a local file `deploy.local` (not in git), checks the syntax, runs the helper tests, pushes to git, uploads `app.R` to the server, restarts it and compares the md5. `./deploy.sh --full` also runs the browser smoke test in `tests/smoke.R` (about a minute); it is only run on request. The smoke test alone: `NOT_CRAN=true Rscript -e 'testthat::test_file("tests/smoke.R")'`.
