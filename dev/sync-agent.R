# Writes skills/dataexplorer/SKILL.md from the package's instructions (inst/agent/instructions.md).
# Run from the package root:
#   Rscript dev/sync-agent.R           write the file
#   Rscript dev/sync-agent.R --check   exit 1, with a diff, when the committed file differs
args <- commandArgs(trailingOnly = TRUE)
check <- "--check" %in% args
target <- file.path("skills", "dataexplorer", "SKILL.md")

pkgload::load_all(".", quiet = TRUE)
text <- DataExplorer:::.agent_skill_text()

write_unix <- function(lines, path) {
	con <- file(path, "wb")
	on.exit(close(con))
	writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
}

if (!check) {
	dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
	write_unix(text, target)
	cat("Wrote", target, "\n")
	quit(status = 0)
}

if (!file.exists(target)) {
	cat(target, "is missing. Run `Rscript dev/sync-agent.R` and commit it.\n")
	quit(status = 1)
}
generated <- tempfile(fileext = ".md")
write_unix(text, generated)
same <- identical(readBin(generated, "raw", file.size(generated)), readBin(target, "raw", file.size(target)))
if (same) {
	cat(target, "is up to date.\n")
	quit(status = 0)
}
cat(target, "differs from inst/agent/instructions.md. Run `Rscript dev/sync-agent.R` and commit it.\n")
diff <- Sys.which("diff")
if (nzchar(diff)) {
	system2(diff, c("-u", shQuote(target), shQuote(generated)))
} else {
	old <- readLines(target, warn = FALSE)
	new <- readLines(generated, warn = FALSE)
	n <- min(length(old), length(new))
	i <- which(old[seq_len(n)] != new[seq_len(n)])
	i <- if (length(i)) i[1L] else n + 1L
	cat("First difference at line ", i, ":\n  committed: ", old[i], "\n  generated: ", new[i], "\n", sep = "")
}
quit(status = 1)
