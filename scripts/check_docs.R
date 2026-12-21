# Fail when an exported function's help page has no return value or examples.
#
# AGENTS.md requires @param, @return and @examples on every export. roxygen
# already errors on missing @param, and the CI job checks man/ is up to
# date, so this covers @return and @examples. Exports that predate the rule
# are listed in scripts/exports-without-docs.txt; remove a name from that list
# once its help page is complete, and never add new ones. Exported constants
# (help pages with \docType{data}) have no return value or examples to add.

namespace <- readLines("NAMESPACE")
exports <- sub(
  "^export\\((.*)\\)$", "\\1", grep("^export\\(", namespace, value = TRUE)
)
exports <- gsub("^\"|\"$", "", exports)

allowed <- readLines("scripts/exports-without-docs.txt")
allowed <- trimws(allowed[!grepl("^#", allowed) & nzchar(trimws(allowed))])

rd_files <- list.files("man", pattern = "\\.Rd$", full.names = TRUE)
rd <- lapply(rd_files, tools::parse_Rd)
aliases <- lapply(rd, function(x) {
  unlist(lapply(x[vapply(x, attr, "", "Rd_tag") == "\\alias"], as.character))
})
has_section <- function(x, tag) any(vapply(x, attr, "", "Rd_tag") == tag)

problems <- character()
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
    "%s: listed in scripts/exports-without-docs.txt but not exported", stale
  ))
}

if (length(problems) == 0) {
  message("All ", length(exports), " exports are documented.")
} else {
  writeLines(problems)
  quit(status = 1)
}
