
# scripts/helpers.R   shared helpers: save_result() and kr()
# Works in Colab (uses `proj`) and in RStudio / Posit Cloud (uses the project folder).
library(tidyverse)
# Each result is its own small file in data/processed/key_results/ (key.txt holds the value).
# One file per key means two members can push at the same time without a git conflict.
res_dir <- if (exists("proj", mode = "character")) file.path(proj, "data/processed/key_results") else "data/processed/key_results"
save_result <- function(key, value) {
  dir.create(res_dir, showWarnings = FALSE, recursive = TRUE)
  writeLines(as.character(value), file.path(res_dir, paste0(key, ".txt")))
}
kr <- function(key) {
  f <- file.path(res_dir, paste0(key, ".txt"))
  if (!file.exists(f)) return(paste0("(not yet saved: ", key, ")"))
  readLines(f, n = 1, warn = FALSE)
}

