# Run from the package root after R CMD INSTALL.
# Builds the site into docs/ (incl. llms.txt and
# one .md per page) and adds docs/llms-full.txt.

# pkgdown renders every *.md in the root and
# cannot exclude one; CLAUDE.md is private.
hidden <- "CLAUDE.md.hidden"
stopifnot(file.rename("CLAUDE.md", hidden))
tryCatch(
  pkgdown::build_site(install = FALSE),
  finally = file.rename(hidden, "CLAUDE.md")
)

md_files <- c(
  "docs/index.md",
  "docs/articles/CheatSheet.md",
  "docs/articles/FAQ.md",
  "docs/articles/WhatChanged.md",
  "docs/articles/DifferencesToR.md",
  "docs/reference/translate.md",
  "docs/reference/make_package.md",
  setdiff(
    list.files("docs/articles", "\\.md$",
               full.names = TRUE),
    c("docs/articles/index.md",
      "docs/articles/CheatSheet.md",
      "docs/articles/FAQ.md",
      "docs/articles/WhatChanged.md",
      "docs/articles/DifferencesToR.md")
  )
)
md_files <- md_files[file.exists(md_files)]

header <- c(
  "# ast2ast: full documentation for LLMs",
  "",
  "> Current version on CRAN. Install with",
  "> install.packages(\"ast2ast\").",
  "> Versions <= 0.3.2 used a different API",
  "> (types_of_args, return_type, reference);",
  "> see 'What changed since 0.3'.",
  ""
)
body <- unlist(lapply(md_files, function(f) {
  c("", paste0("<!-- source: ", f, " -->"),
    readLines(f, warn = FALSE))
}))
writeLines(c(header, body), "docs/llms-full.txt")
