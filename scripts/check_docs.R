# Fail when an exported function's help page has no return value or examples.
#
# AGENTS.md requires @param, @return and @examples on every export. R CMD
# check already fails on undocumented arguments, and the CI job checks man/
# is up to date, so this covers @return and @examples. Exports that predate
# the rule are listed in scripts/exports-without-docs.txt. Remove a name once
# its help page is complete, and never add new ones.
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

stale <- setdiff(allowed, exports)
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
