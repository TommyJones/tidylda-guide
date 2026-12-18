# Build the guide's SBIR data from the raw award file published by sbir.gov.
#
# Writes two files:
#   data/sbir.rds         every award from 1983 to 2023 (not in git; attached
#                         to the repository's "data" GitHub Release)
#   data/sbir-sample.rds  5,000 awards from 2019 to 2023 (in git), used by the
#                         early chapters
#
# The raw file changes as sbir.gov adds awards, so the guide is pinned to the
# snapshot this script produced. You only need to run it to rebuild that
# snapshot. Readers should use load_sbir() in R/helpers.R instead.
#
# Usage: Rscript scripts/00-prepare-data.R [path/to/award_data.csv]
# With no path, the file is downloaded from sbir.gov (about 370 MB).

library(tidyverse)

raw_url <- "https://data.www.sbir.gov/awarddatapublic/award_data.csv"

args <- commandArgs(trailingOnly = TRUE)

raw_path <- if (length(args) > 0) args[1] else {
  path <- file.path(tempdir(), "award_data.csv")
  options(timeout = 3600)
  download.file(raw_url, path, mode = "wb")
  path
}

raw <- read_csv(raw_path, show_col_types = FALSE, guess_max = 1e5)

# The raw text carries artifacts of the spreadsheets and web forms it passed
# through: Excel's encoded carriage returns, HTML tags and entities,
# and UTF-8 punctuation that was decoded as Windows-1252 somewhere upstream.
clean_text <- function(x) {
  x |>
    str_replace_all(fixed("_x000D_"), " ") |>
    str_replace_all("</?[a-zA-Z][a-zA-Z0-9]*[^<>]{0,100}>", " ") |>
    str_replace_all(c("&amp;" = "&", "&[lr]squo;" = "'", "&quot;" = "\"")) |>
    str_replace_all("&[a-zA-Z]+;", " ") |>
    # Entities whose "&" was already lost upstream, such as "nbsp;", sometimes
    # glued to the word before. Short names, which could end a real word,
    # are only removed when they stand alone.
    str_replace_all("[lr]squo;", "'") |>
    str_replace_all("(nbsp|quot|[lr]dquo|[nm]dash|trade|micro|plusmn);", " ") |>
    str_replace_all("(?<![A-Za-z])(amp|gt|lt|deg|reg|copy|mu);", " ") |>
    str_replace_all("&#(\\d+);", \(m) vapply(as.integer(str_sub(m, 3, -2)), intToUtf8, "")) |>
    str_replace_all(c(
      "\u00e2\u20ac\u2122" = "'",
      "\u00e2\u20ac\u02dc" = "'",
      "\u00e2\u20ac\u0153" = "\"",
      "\u00e2\u20ac\u009d" = "\"",
      "\u00e2\u20ac\u201c" = "-",
      "\u00e2\u20ac\u201d" = "-",
      "\u00e2\u20ac" = " "
    )) |>
    str_squish()
}

names(raw) <- names(raw) |>
  tolower() |>
  str_replace_all("[^a-z0-9]+", "_")

sbir <- raw |>
  transmute(
    award_id = row_number(),
    company,
    award_title = clean_text(award_title),
    abstract = clean_text(abstract),
    agency,
    branch,
    phase,
    program,
    award_year = as.integer(award_year),
    award_amount = as.numeric(award_amount),
    state
  ) |>
  # 2024 holds only a handful of awards in this snapshot
  filter(
    award_year <= 2023,
    !is.na(abstract),
    nchar(abstract) >= 250
  ) |>
  mutate(award_id = sprintf("sbir%06d", award_id))

write_rds(sbir, "data/sbir.rds", compress = "xz")

set.seed(2026)

sbir_sample <- sbir |>
  filter(award_year >= 2019) |>
  slice_sample(n = 5000) |>
  arrange(award_id)

write_rds(sbir_sample, "data/sbir-sample.rds", compress = "xz")

cat(
  "sbir.rds:", nrow(sbir), "awards\n",
  "sbir-sample.rds:", nrow(sbir_sample), "awards\n"
)
