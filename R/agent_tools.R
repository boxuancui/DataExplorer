#' Tools for AI agents
#'
#' Wraps \code{\link{agent_report}} and \code{\link{agent_section}} as \pkg{ellmer} tools, so an AI agent can profile
#' data by calling them. An \pkg{ellmer} chat can register them, and \pkg{mcptools} can serve them to any MCP client
#' (Claude Code, Claude Desktop, Positron Assistant and others). No model runs inside DataExplorer: the tools read
#' the data and return text.
#'
#' The tools, in this order:
#' \describe{
#'   \item{profile_data}{\code{profile_data(data, response = NULL, goal = NULL, values = TRUE)} returns the text of
#'   \code{agent_report()}: ranked findings with their evidence and the call that draws each chart.}
#'   \item{profile_section}{\code{profile_section(data, section, response = NULL)} returns the full numbers of one
#'   section, as \code{agent_section()} gives them, printed as a table.}
#' }
#' \code{data} is a path to a CSV, TSV (or TXT) or Parquet file, or, with \code{envir}, the name of a data frame in
#' it. CSV and TSV files are read with \code{data.table::fread()}, Parquet with \code{nanoparquet::read_parquet()}.
#'
#' Paths are confined to \code{root}: a path outside it, including one that reaches it through a symbolic link, is
#' refused, and so is a URL. \code{root} is fixed when \code{agent_tools()} is called, and a relative path is read
#' against it, not against the working directory. A tool's errors are plain messages, which the agent reads.
#'
#' @param envir an environment to look data frames up in by name (for an R session the agent shares, e.g.,
#'   \code{globalenv()}), or \code{NULL} (the default) to accept paths only. An object of that name that is not a
#'   data frame is an error; it is never read as a path.
#' @param root the folder that paths may lie in. Defaults to \code{getOption("DataExplorer.agent_root")}, and to the
#'   working directory when that is not set.
#' @return a list of two \code{ellmer::tool()} objects, \code{profile_data} and \code{profile_section}.
#' @section Requirements:
#' The \pkg{ellmer} package (version 0.3.0 or later), which is not installed with DataExplorer. Reading Parquet needs
#' the \pkg{nanoparquet} package, and serving the tools over MCP the \pkg{mcptools} package (0.2.0 or later).
#' @export
#' @seealso \link{agent_report} and \link{agent_section}, whose text the tools return.
#' @examples
#' \dontrun{
#' # An ellmer chat that can profile data
#' chat <- ellmer::chat_anthropic()
#' chat$register_tools(DataExplorer::agent_tools())
#' chat$chat("Profile sales.csv and tell me what to look at first.")
#'
#' # An MCP server, from a shell (the working folder is the root):
#' #   Rscript -e "mcptools::mcp_server(tools = DataExplorer::agent_tools(), session_tools = FALSE)"
#' }
agent_tools <- function(envir = NULL, root = getOption("DataExplorer.agent_root", getwd())) {
	if (!.has_package("ellmer")) {
		stop("agent_tools() needs the ellmer package: install.packages(\"ellmer\")", call. = FALSE)
	}
	if (!(is.null(envir) || is.environment(envir))) stop("`envir` must be an environment or NULL.", call. = FALSE)
	if (!(is.character(root) && length(root) == 1L && !is.na(root) && dir.exists(root))) {
		stop("`root` must be an existing folder.", call. = FALSE)
	}
	root <- normalizePath(root, winslash = "/", mustWork = TRUE)

	profile_data <- function(data, response = NULL, goal = NULL, values = TRUE) {
		d <- .agent_data(data, envir, root)
		response <- .agent_arg(response)
		goal <- .agent_arg(goal)
		if (is.null(values) || is.na(values)) values <- TRUE
		report <- agent_report(d$data, response = response, goal = goal, values = values, data_expr = d$data_expr)
		paste(format(report), collapse = "\n")
	}
	profile_section <- function(data, section, response = NULL) {
		d <- .agent_data(data, envir, root)
		response <- .agent_arg(response)
		numbers <- agent_section(d$data, section, response = response, data_expr = d$data_expr)
		if (NROW(numbers) == 0L) return(paste0("No numbers for section ", section, "."))
		paste(utils::capture.output(print(numbers, row.names = FALSE)), collapse = "\n")
	}

	list(
		ellmer::tool(
			profile_data,
			name = "profile_data",
			description = paste(
				"Profile a dataset and get ranked findings in plain text: what is wrong or notable (missing values,",
				"skew, outliers, constant or identifier-like columns, strong correlations, likely targets and so on),",
				"each with its numbers and the DataExplorer R call that draws its chart. Call this first, before",
				"profile_section, and read the findings in the order given."
			),
			arguments = list(
				data = ellmer::type_string(paste(
					"The data: a path to a CSV, TSV or Parquet file under the server's working folder (relative",
					"paths are read from that folder), or, in an R chat, the name of a data frame."
				)),
				response = ellmer::type_string(paste(
					"Optional name of the column to predict, explain or forecast. Leave out when there is no such",
					"column; with a response and no goal, the goal is predict."
				), required = FALSE),
				goal = ellmer::type_enum(c("explore", "predict", "cluster", "forecast"), paste(
					"Optional purpose of the analysis. explore: a general look at the data. predict: model the",
					"response, adding class balance, leakage and best predictors. cluster: group the rows, adding",
					"scale differences, correlated groups and identifiers to leave out. forecast: predict over time,",
					"adding the time column, its gaps and the response's trend and seasonality. Leave out to get",
					"the general findings, plus the columns that look like outcomes."
				), required = FALSE),
				values = ellmer::type_boolean(paste(
					"Optional, true by default. Set to false to leave out every value taken from the data (level",
					"names, minimums, maximums, dates, outlier values), keeping column names, counts and statistics."
				), required = FALSE)
			)
		),
		ellmer::tool(
			profile_section,
			name = "profile_section",
			description = paste(
				"Get the full numbers behind one section of the profile, as a table, when the findings of",
				"profile_data are not enough, e.g., every column's missing share or every pair's correlation.",
				"Call profile_data first: it says which sections have more, and the goal sections (predict, cluster,",
				"forecast) have numbers only when profile_data was given that goal or a response."
			),
			arguments = list(
				data = ellmer::type_string(paste(
					"The same data as given to profile_data: a path to a CSV, TSV or Parquet file under the",
					"server's working folder, or, in an R chat, the name of a data frame."
				)),
				section = ellmer::type_enum(.agent_sections, "The section whose numbers to return."),
				response = ellmer::type_string(
					"Optional name of the response column, the same as given to profile_data.", required = FALSE
				)
			)
		)
	)
}

#' An optional text argument of a tool
#'
#' Models send an empty string for an argument they leave out.
#' @param x the argument.
#' @return \code{NULL} or a string.
#' @noRd
.agent_arg <- function(x) if (is.null(x) || length(x) == 0L || is.na(x[[1L]]) || !nzchar(x[[1L]])) NULL else x[[1L]]

#' Find the data a tool was asked about
#'
#' A data frame in \code{envir} of that name, else a CSV, TSV or Parquet file inside \code{root}.
#' @param data the argument given to the tool.
#' @param envir an environment or \code{NULL}.
#' @param root the normalised folder paths must lie in.
#' @return a list of the data and its expression.
#' @noRd
.agent_data <- function(data, envir, root) {
	if (!(is.character(data) && length(data) == 1L && !is.na(data) && nzchar(data))) {
		stop("`data` must be a file path or the name of a data frame.", call. = FALSE)
	}
	if (!is.null(envir)) {
		object <- get0(data, envir = envir, inherits = FALSE)
		if (!is.null(object)) {
			if (!is.data.frame(object)) stop(data, " is not a data frame.", call. = FALSE)
			return(list(data = object, data_expr = deparse1(as.name(data), backtick = TRUE)))
		}
	}
	if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://", data)) stop("URLs are not supported; download the file first.", call. = FALSE)
	full <- if (grepl("^(/|~|[A-Za-z]:|\\\\\\\\)", data)) data else file.path(root, data)
	path <- .agent_path(full)
	if (!startsWith(path, paste0(sub("/$", "", root), "/"))) {
		stop(
			"Path is outside the allowed folder ", root, ". Set options(DataExplorer.agent_root = ...) to widen it.",
			call. = FALSE
		)
	}
	if (!file.exists(path)) stop("File not found: ", data, call. = FALSE)
	ext <- tolower(tools::file_ext(path))
	quoted <- encodeString(path, quote = "\"")
	if (ext %in% c("csv", "tsv", "txt")) {
		list(data = data.table::fread(path), data_expr = paste0("data.table::fread(", quoted, ")"))
	} else if (ext == "parquet") {
		if (!.has_package("nanoparquet")) {
			stop("Reading Parquet needs the nanoparquet package: install.packages(\"nanoparquet\")", call. = FALSE)
		}
		list(data = nanoparquet::read_parquet(path), data_expr = paste0("nanoparquet::read_parquet(", quoted, ")"))
	} else {
		stop("Unsupported file type: .", ext, ". Use CSV, TSV or Parquet.", call. = FALSE)
	}
}

#' Whether a package can be loaded
#' @param pkg a package name.
#' @noRd
.has_package <- function(pkg) requireNamespace(pkg, quietly = TRUE)

#' Normalise a path, whether or not it exists
#'
#' Symbolic links are resolved for what exists. A path that does not exist has its "." and ".." collapsed and its
#' folder resolved, so that where it points can be judged before saying whether it exists.
#' @param path an absolute path.
#' @return a path with forward slashes.
#' @noRd
.agent_path <- function(path) {
	if (file.exists(path)) return(normalizePath(path, winslash = "/", mustWork = TRUE))
	path <- normalizePath(path, winslash = "/", mustWork = FALSE)
	parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
	out <- character()
	for (part in parts[-1L]) {
		if (part == "..") out <- out[-length(out)] else if (!(part %in% c("", "."))) out <- c(out, part)
	}
	collapsed <- paste0(parts[1L], "/", paste(out, collapse = "/"))
	if (length(out) < 2L) return(collapsed)
	file.path(normalizePath(dirname(collapsed), winslash = "/", mustWork = FALSE), basename(collapsed))
}
