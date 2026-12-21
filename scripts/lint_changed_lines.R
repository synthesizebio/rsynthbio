# Lint only the lines a branch adds or changes, compared with a base ref.
#
# Most existing files predate .lintr and still have long lines and other
# lints. Failing on those would block every PR, so CI fails only on lints in
# lines the PR itself touches. Existing code is cleaned up in separate PRs.
#
# Usage: Rscript scripts/lint_changed_lines.R [base-ref]   (default origin/main)

args <- commandArgs(trailingOnly = TRUE)
base <- if (length(args) > 0) args[[1]] else "origin/main"

# system2() runs through the shell, so callers must shQuote() pathspecs.
# A failed git command (for example a missing base ref) must stop the check:
# otherwise an empty file list would report "no lints" and pass.
git <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) {
    stop("git ", paste(c(...), collapse = " "), " failed", call. = FALSE)
  }
  out
}

files <- git(
  "diff", "--name-only", "--diff-filter=AMR", paste0(base, "...HEAD"),
  "--", shQuote(c("R/*.R", "tests/*.R", "vignettes/*.Rmd", "inst/*.R"))
)
files <- files[file.exists(files)]

changed_lines <- function(file) {
  hunks <- grep(
    "^@@", git("diff", "-U0", paste0(base, "...HEAD"), "--", shQuote(file)),
    value = TRUE
  )
  ranges <- regmatches(hunks, regexpr("\\+[0-9]+(,[0-9]+)?", hunks))
  unlist(lapply(sub("^\\+", "", ranges), function(range) {
    parts <- as.integer(strsplit(range, ",", fixed = TRUE)[[1]])
    count <- if (length(parts) == 2) parts[[2]] else 1L
    if (count == 0) integer(0) else seq(parts[[1]], length.out = count)
  }))
}

found <- list()
for (file in files) {
  lines <- changed_lines(file)
  if (length(lines) == 0) next
  lints <- lintr::lint(file)
  keep <- vapply(lints, function(l) l$line_number %in% lines, logical(1))
  found <- c(found, lints[keep])
}

if (length(found) == 0) {
  message("No lints in changed lines (", length(files), " files checked).")
} else {
  class(found) <- "lints"
  print(found)
  message(length(found), " lints in changed lines.")
  quit(status = 1)
}
