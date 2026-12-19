# Topic Modeling with tidylda

A practitioner's guide to topic modeling in R with
[tidylda](https://github.com/TommyJones/tidylda): Latent Dirichlet Allocation,
transfer learning with tLDA, and estimating priors from data. Every chapter is
a complete analysis of one corpus, the SBIR/STTR awards database, and each one
goes deeper on one part of the analysis than the last.

**Read it online:** <https://tommyjones.github.io/tidylda-guide/>

The guide is a first draft, under revision.

## Running the code

Clone the repository and open `tidylda-guide.Rproj`, so that relative paths
resolve from the repository root. Install the packages:

```r
install.packages(c("remotes", "tidyverse", "tidytext", "tok"))
remotes::install_github("TommyJones/tidylda")
```

Each chapter's code is in `scripts/` as a standalone script, generated from the
chapter by `scripts/purl-chapters.R`.

## Data

`data/sbir-sample.rds` (5,000 awards, 2019-2023) is in the repository. The full
snapshot, `data/sbir.rds` (1983-2023), is attached to this repository's
[`data` release](https://github.com/TommyJones/tidylda-guide/releases/tag/data)
and is downloaded on first use by `load_sbir(sample = FALSE)` in
`R/helpers.R`. Both were built from the public
[sbir.gov](https://www.sbir.gov/data-resources) awards file by
`scripts/00-prepare-data.R`.

## Building the book

The book is a [Quarto](https://quarto.org) book. Render it with
`quarto render`, or one chapter with `quarto render chapters/<file>.qmd`.
Pushing to `main` publishes the book to GitHub Pages through
`.github/workflows/publish.yml`.

Two layers keep renders fast:

- **Freezing.** Results are frozen in `_freeze/`, which is committed. A
  full-book render re-runs only chapters whose source changed, and CI never
  runs R at all. After changing a chapter, commit its `_freeze/` folder.
- **Chunk caching.** Within a chapter, knitr caches each chunk in
  `chapters/<file>_cache/` (local, not committed). An edit to prose re-runs
  nothing. An edit to a chunk re-runs that chunk and the chunks that use
  objects it creates (`autodep`). `.Rprofile` adds to each chunk's cache key
  the random seed it starts from, the files in `R/` and `data/`, and the
  installed tidylda build, so changing any of those re-runs what they affect.

The cache cannot see anything else outside the chapter, such as an update to
another package or a file in `results/`. After one of those, render with
`quarto render chapters/<file>.qmd --cache-refresh`.

## License

The text is licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
The code is licensed under the MIT license. See `LICENSE.md`.
