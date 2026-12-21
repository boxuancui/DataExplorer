# Writes skills/dataexplorer/SKILL.md from the package's instructions (inst/agent/instructions.md).
# --check also validates the Claude Code plugin files: both parse as JSON, the plugin version equals
# DESCRIPTION's, and the marketplace entry has the plugin's name.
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

check_plugin <- function() {
	if (!requireNamespace("jsonlite", quietly = TRUE)) {
		cat("The jsonlite package is needed to check the plugin files.\n")
		return(FALSE)
	}
	files <- c(plugin = file.path(".claude-plugin", "plugin.json"), marketplace = file.path(".claude-plugin", "marketplace.json"))
	json <- list()
	ok <- TRUE
	for (key in names(files)) {
		path <- files[[key]]
		if (!file.exists(path)) {
			cat(path, "is missing.\n")
			ok <- FALSE
			next
		}
		parsed <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) {
			cat(path, "is not valid JSON:", conditionMessage(e), "\n")
			NULL
		})
		if (is.null(parsed)) ok <- FALSE else json[[key]] <- parsed
	}
	if (!ok) return(FALSE)
	version <- unname(read.dcf("DESCRIPTION", fields = "Version")[1L, 1L])
	if (!identical(json$plugin$version, version)) {
		cat(files[["plugin"]], " has version ", format(json$plugin$version), " but DESCRIPTION has ", version,
			". Set the plugin's version to ", version, ".\n", sep = "")
		ok <- FALSE
	}
	entries <- vapply(json$marketplace$plugins, function(p) as.character(p$name)[1L], character(1))
	if (!(length(entries) == 1L && identical(entries, json$plugin$name))) {
		cat(files[["marketplace"]], " lists plugin(s) ", paste(shQuote(entries), collapse = ", "), " but ",
			files[["plugin"]], " is named '", json$plugin$name, "'. Give the marketplace one entry with the plugin's name.\n", sep = "")
		ok <- FALSE
	}
	if (ok) cat("The plugin files are valid and match DESCRIPTION.\n")
	ok
}

if (!check) {
	dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
	write_unix(text, target)
	cat("Wrote", target, "\n")
	quit(status = 0)
}

if (!file.exists(target)) {
	cat(target, "is missing. Run `Rscript dev/sync-agent.R` and commit it.\n")
	check_plugin()
	quit(status = 1)
}
generated <- tempfile(fileext = ".md")
write_unix(text, generated)
same <- identical(readBin(generated, "raw", file.size(generated)), readBin(target, "raw", file.size(target)))
plugin_ok <- check_plugin()
if (same) {
	cat(target, "is up to date.\n")
	quit(status = if (plugin_ok) 0 else 1)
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
