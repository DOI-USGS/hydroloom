# Milestone done-check (dev/done_check_plan.md; .kiro/context/orchestrator.md).
# Usage from the checkout root: Rscript dev/done_check.R M3
# Prints one line per mechanical Done-when item; exits 1 on any fail. The
# non-mechanical items (reader rounds dispositioned, Summary written, R CMD
# check) stay with the orchestrator.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !grepl("^M[0-9]+[a-z]?$", args[1])) {
  stop("usage: Rscript dev/done_check.R M<n>", call. = FALSE)
}
milestone <- args[1]

results <- list()
note <- function(item, ok, detail = "") {
  results[[length(results) + 1]] <<- list(item = item, ok = ok, detail = detail)
}

# 1. Conformance and vocabulary tests, which carry the validator, the manifest
#    schema, D-rule coverage, file sizes, the parity table, and every case.
res <- as.data.frame(devtools::test(filter = "conformance|vocab", reporter = "silent"))
bad <- res[res$failed > 0 | res$error, ]
note("conformance and vocabulary tests green",
  nrow(bad) == 0,
  if (nrow(bad)) paste(unique(bad$file), collapse = ", ") else
    sprintf("%d tests, %d skipped", nrow(res), sum(res$skipped)))

# 2. No disposition cell left empty in the milestone's Log: the `## Log`
#    section of M<n>.md, and from M6d on the per-unit entry files under
#    M<n>/log/ that `pixi run record` writes (the .findings.md copies beside
#    them hold no disposition column).
record <- file.path("dev", "milestones", paste0(milestone, ".md"))
entries <- list.files(file.path("dev", "milestones", milestone, "log"),
  pattern = "\\.md$", full.names = TRUE)
entries <- entries[!grepl("\\.findings\\.md$", entries)]
if (file.exists(record) || length(entries)) {
  empty <- character()
  if (file.exists(record)) {
    lines <- readLines(record, warn = FALSE)
    log_start <- grep("^## Log", lines)
    if (length(log_start)) {
      at <- grep("\\|\\s*—\\s*\\|\\s*$", lines[log_start[1]:length(lines)])
      if (length(at)) empty <- c(empty, paste0(basename(record), ":", log_start[1] - 1 + at))
    }
  }
  for (f in entries) {
    at <- grep("\\|\\s*—\\s*\\|\\s*$", readLines(f, warn = FALSE, encoding = "UTF-8"))
    empty <- c(empty, if (length(at)) paste0(basename(f), ":", at))
  }
  note("no empty disposition cell in the Log", length(empty) == 0,
    if (length(empty)) sprintf("%d cells at %s", length(empty),
      paste(head(empty, 10), collapse = " ")) else "")
} else {
  note("milestone record exists", FALSE, record)
}

# 3. No BACKLOG row under the milestone being closed. A lettered record
#    (M6a.md, one per function group) reads its own section (## M6d) if
#    present; the unlettered section (## M6) holds rows that block the end of
#    the milestone as a whole, read when M6 itself closes, with every lettered
#    section under it.
backlog <- readLines(file.path("dev", "plan", "BACKLOG.md"), warn = FALSE)
heads <- grep("^## ", backlog)
sections <- milestone
if (!grepl("[a-z]$", milestone)) {
  lettered <- grep(sprintf("^## %s[a-z]$", milestone), backlog[heads], value = TRUE)
  sections <- c(milestone, sub("^## ", "", lettered))
}
for (section in sections) {
  this <- which(backlog[heads] == paste("##", section))
  if (length(this)) {
    from <- heads[this] + 1
    to <- if (this < length(heads)) heads[this + 1] - 1 else length(backlog)
    rows <- backlog[from:to]
    rows <- rows[grepl("^\\|", rows) & !grepl("^\\| Item \\||^\\| ---", rows) &
      !grepl("^\\| none \\|", rows)]
    note(sprintf("no BACKLOG row under %s", section), length(rows) == 0,
      if (length(rows)) sprintf("%d rows", length(rows)) else "")
  } else {
    note(sprintf("no BACKLOG row under %s", section), TRUE, "no section")
  }
}

for (r in results) {
  cat(sprintf("%-5s %s%s\n", if (r$ok) "pass" else "FAIL", r$item,
    if (nzchar(r$detail)) paste0(" (", r$detail, ")") else ""))
}
quit(status = if (all(vapply(results, function(r) r$ok, TRUE))) 0 else 1)
