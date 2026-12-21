# Lint only the lines a branch adds or changes, compared with a base ref.
#
# Most existing files predate .lintr and still have long lines and other
# lints. Failing on those would block every PR, so CI fails only on lints in
# lines the PR itself touches. Existing code is cleaned up in separate PRs.
#
# Usage: Rscript scripts/lint_changed_lines.R [base-ref]   (default origin/main)

source("scripts/git-helpers.R")

base <- resolve_base_ref("origin/main")

# One rename-aware diff gives both the files and their changed lines. A
# renamed file keeps only its edited lines as changed, and quotepath=false
# keeps non-ASCII paths readable instead of quoted octal escapes.
diff <- git_or_stop(c(
  "-c", "core.quotepath=false", "diff", "-U0", "--find-renames",
  "--diff-filter=AMR", paste0(base, "...HEAD"),
  "--", shQuote(c("R/*.R", "tests/*.R", "vignettes/*.Rmd", "inst/*.R"))
))

changed <- list()
file <- NULL
for (line in diff) {
  if (startsWith(line, "+++ ")) {
    # Git ends the header with a tab when the path contains a space.
    path <- sub("\t$", "", sub("^\\+\\+\\+ ", "", line))
    file <- if (path == "/dev/null") NULL else sub("^b/", "", path)
    if (!is.null(file)) changed[[file]] <- integer(0)
  } else if (startsWith(line, "@@") && !is.null(file)) {
    # "@@ -a,b +c,d @@": the new file's lines c to c + d - 1 changed.
    range <- regmatches(line, regexpr("\\+[0-9]+(,[0-9]+)?", line))
    parts <- as.integer(strsplit(substring(range, 2), ",", fixed = TRUE)[[1]])
    count <- if (length(parts) == 2) parts[[2]] else 1L
    if (count > 0) {
      new_lines <- seq(parts[[1]], length.out = count)
      changed[[file]] <- c(changed[[file]], new_lines)
    }
  }
}

files <- as.character(names(changed))
missing <- files[!file.exists(files)]
if (length(missing) > 0) {
  stop("Changed files not found: ", paste(missing, collapse = ", "),
    call. = FALSE)
}

found <- list()
for (file in files) {
  lines <- changed[[file]]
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
