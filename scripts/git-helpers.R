# Git helpers shared by the CI scripts in scripts/. Source this file from the
# repository root, as CI and AGENTS.md run the scripts.
#
# system2() runs through the shell, so callers must shQuote() refs and paths.

# Run git; return its output and whether it succeeded.
git_run <- function(args, stderr = FALSE) {
  out <- suppressWarnings(
    system2("git", args, stdout = TRUE, stderr = stderr)
  )
  status <- attr(out, "status")
  list(ok = is.null(status) || status == 0, out = out)
}

# Run git and stop if it fails. A failed command (for example a missing base
# ref) must stop the check: otherwise empty output would read as "all clear".
git_or_stop <- function(args) {
  result <- git_run(args, stderr = "")
  if (!result$ok) {
    stop("git ", paste(args, collapse = " "), " failed", call. = FALSE)
  }
  result$out
}

# The ref to compare with: the script's first argument, else the PR's base
# branch on GitHub Actions (GITHUB_BASE_REF), else `default`.
resolve_base_ref <- function(default = NA_character_) {
  args <- commandArgs(trailingOnly = TRUE)
  github_base <- Sys.getenv("GITHUB_BASE_REF")
  if (length(args) > 0) {
    args[[1]]
  } else if (nzchar(github_base)) {
    paste0("origin/", github_base)
  } else {
    default
  }
}
