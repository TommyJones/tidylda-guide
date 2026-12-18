# Topic Modeling with tidylda

A practitioner's guide to topic modeling in R with
[tidylda](https://github.com/TommyJones/tidylda): Latent Dirichlet Allocation,
transfer learning with tLDA, and estimating priors from data. Every chapter is
a complete analysis of one corpus, the SBIR/STTR awards database, and each one
goes deeper on one part of the analysis than the last.

**Read it online:** <https://tommyjones.github.io/tidylda-guide/>

The guide is a work in progress. Chapters marked "Not written yet" are planned.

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
`quarto render`. Computations are frozen (`_freeze/`, committed), so a chapter
re-runs only when its source changes. Pushing to `main` publishes the book to
GitHub Pages through `.github/workflows/publish.yml`.

## License

The text is licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
The code is licensed under the MIT license. See `LICENSE.md`.
