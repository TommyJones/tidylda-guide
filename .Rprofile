# knitr chunk cache keys, for rendering the book (see README, "Building the
# book"). A cached chunk re-runs when its code changes, when an object it uses
# changes (autodep, in _quarto.yml), or when anything below changes:
#   - the random seed the chunk starts from;
#   - the shared code in R/ and the data in data/;
#   - the installed tidylda build (its DESCRIPTION is rewritten on install).
# Set here because _quarto.yml cannot hold an R expression.
setHook(packageEvent("knitr", "onLoad"), function(...) {
  knitr::opts_chunk$set(cache.extra = quote(list(
    .GlobalEnv$.Random.seed,
    tools::md5sum(c(
      Sys.glob("R/*.R"),
      Sys.glob("data/*.rds"),
      system.file("DESCRIPTION", package = "tidylda")
    ))
  )))
})
