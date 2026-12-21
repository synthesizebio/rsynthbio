# Fail when an exported function's help page has no return value or examples.
#
# AGENTS.md requires @param, @return and @examples on every export. R CMD
# check already fails on undocumented arguments, and the CI job checks man/
# is up to date, so this covers @return and @examples. Exports that predate the rule
# are listed in scripts/exports-without-docs.txt; remove a name from that list
# once its help page is complete, and never add new ones: on a PR the list is
# compared with the base branch and any added name fails the check.
# Exported constants (help pages with \docType{data}) have no return value
# or examples to add.

namespace <- readLines("NAMESPACE")
exports <- sub(
  "^export\\((.*)\\)$", "\\1", grep("^export\\(", namespace, value = TRUE)
)
exports <- gsub("^\"|\"$", "", exports)

allowlist <- "scripts/exports-without-docs.txt"
read_names <- function(lines) {
  trimws(lines[!grepl("^#", lines) & nzchar(trimws(lines))])
}
allowed <- read_names(readLines(allowlist))

problems <- character()

# The allowlist may only shrink. In a PR, compare it with the base branch's
# copy so a PR cannot exempt its own new export. GITHUB_BASE_REF is set by
# GitHub Actions on pull_request events; pass a ref as an argument locally.
args <- commandArgs(trailingOnly = TRUE)
base_ref <- Sys.getenv("GITHUB_BASE_REF")
base <- if (length(args) > 0) {
  args[[1]]
} else if (nzchar(base_ref)) {
  paste0("origin/", base_ref)
} else {
  NA_character_
}
git_ok <- function(args) {
  out <- suppressWarnings(
    system2("git", args, stdout = TRUE, stderr = FALSE)
  )
  status <- attr(out, "status")
  list(ok = is.null(status) || status == 0, out = out)
}
if (!is.na(base)) {
  if (!git_ok(c("rev-parse", "--verify", "--quiet", shQuote(base)))$ok) {
    stop("Base ref ", base, " not found; fetch it first", call. = FALSE)
  }
  # Before this file existed on the base branch there is nothing to compare.
  at_base <- git_ok(c("show", shQuote(paste0(base, ":", allowlist))))
  base_names <- if (at_base$ok) read_names(at_base$out) else allowed
  added <- setdiff(allowed, base_names)
  if (length(added) > 0) {
    problems <- c(problems, sprintf(
      "%s: added to %s; document it instead", added, allowlist
    ))
  }
}

rd_files <- list.files("man", pattern = "\\.Rd$", full.names = TRUE)
rd <- lapply(rd_files, tools::parse_Rd)
aliases <- lapply(rd, function(x) {
  unlist(lapply(x[vapply(x, attr, "", "Rd_tag") == "\\alias"], as.character))
})
has_section <- function(x, tag) any(vapply(x, attr, "", "Rd_tag") == tag)

for (name in setdiff(exports, allowed)) {
  index <- which(vapply(aliases, function(a) name %in% a, logical(1)))
  if (length(index) == 0) {
    problems <- c(problems, sprintf("%s: no help page", name))
    next
  }
  page <- rd[[index[[1]]]]
  doc_type <- page[vapply(page, attr, "", "Rd_tag") == "\\docType"]
  if (length(doc_type) && as.character(doc_type[[1]]) == "data") next
  missing <- c(
    if (!has_section(page, "\\value")) "@return",
    if (!has_section(page, "\\examples")) "@examples"
  )
  if (length(missing) > 0) {
    problems <- c(problems, sprintf(
      "%s (%s): missing %s", name, basename(rd_files[[index[[1]]]]),
      paste(missing, collapse = ", ")
    ))
  }
}

stale <- intersect(allowed, setdiff(allowed, exports))
if (length(stale) > 0) {
  problems <- c(problems, sprintf(
    "%s: listed in %s but not exported", stale, allowlist
  ))
}

if (length(problems) == 0) {
  message("All ", length(exports), " exports are documented.")
} else {
  writeLines(problems)
  quit(status = 1)
}
