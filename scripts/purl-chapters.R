# Extract each chapter's code into a standalone script in scripts/.
# The chapters are the source of truth; run this after editing one.
# Usage, from the repository root: Rscript scripts/purl-chapters.R

chapters <- list.files("chapters", pattern = "\\.qmd$", full.names = TRUE)

for (chapter in chapters) {
  code <- knitr::purl(chapter, output = tempfile(), documentation = 0, quiet = TRUE)
  lines <- readLines(code)

  # Chapters still being planned have no code
  if (!any(nzchar(trimws(lines)))) next

  title <- sub("^# (.*?)( \\{#.*\\})?$", "\\1", grep("^# ", readLines(chapter), value = TRUE)[1])
  name <- sub("^(\\d+)-", "ch\\1-", tools::file_path_sans_ext(basename(chapter)))

  writeLines(
    c(
      paste("# Chapter", as.integer(sub("ch(\\d+).*", "\\1", name)), "-", title),
      paste0("# Generated from ", chapter, " by scripts/purl-chapters.R. Do not edit by hand."),
      "# Run from the root of the guide's repository.",
      "",
      lines
    ),
    file.path("scripts", paste0(name, ".R"))
  )
}
