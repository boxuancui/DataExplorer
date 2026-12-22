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
#'   \item{profile_section}{\code{profile_section(data, section, response = NULL, goal = NULL, values = TRUE, n = 50)}
#'   returns the full numbers of one section, or of several separated by commas (such as \code{"predict, baseline"}),
#'   as \code{agent_section()} gives them, printed as tables: for several, each under a line
#'   \code{== <section> ==}. Column labels come under the structure table, each cut at 500
#'   characters. At most \code{n} rows of the correlation and pca tables come back, strongest first
#'   (see \code{agent_section}), with a line under a cut table saying so. \code{profile_data} ends with a Full numbers
#'   line naming the sections to get.}
#' }
#' \code{data} is a path to a CSV, TSV (or TXT) or Parquet file, or, with \code{envir}, the name of a data frame in
#' it. CSV and TSV files are read with \code{data.table::fread()}, Parquet with \code{nanoparquet::read_parquet()}.
#'
#' Paths are confined to \code{root}: a path outside it, including one that reaches it through a symbolic link, is
#' refused, and so is a URL. A network path, so that its host is not contacted, is treated more strictly: a path
#' starting with two slashes or backslashes is refused before it is looked up, unless \code{root} is itself a network
#' path and the path lies under it as written. \code{root} is fixed when \code{agent_tools()} is called, and a relative
#' path is read against it, not against the working directory. A tool's errors are plain messages, which the agent
#' reads.
#'
#' The tools change none of your files, and both say so in their annotations (\code{ellmer::tool_annotations()}):
#' read-only, not destructive, idempotent and not open-world, each with a title. An MCP client can use these hints to
#' decide whether to ask before a call; what it does with them is up to the client.
#'
#' @param envir an environment to look data frames up in by name (for an R session the agent shares, e.g.,
#'   \code{globalenv()}), or \code{NULL} (the default) to accept paths only. An object of that name that is not a
#'   data frame is an error; it is never read as a path.
#' @param root the folder that paths may lie in. Defaults to \code{getOption("DataExplorer.agent_root")}, and to the
#'   working directory when that is not set.
#' @return a list of two \code{ellmer::tool()} objects, \code{profile_data} and \code{profile_section}.
#' @section Requirements:
#' The \pkg{ellmer} package (version 0.3.0 or later), which is not installed with DataExplorer. Reading Parquet needs
#' the \pkg{nanoparquet} package, and serving the tools over MCP the \pkg{mcptools} package
#' (1.0.0 or later, the first to pass the annotations on).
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
	profile_section <- function(data, section, response = NULL, goal = NULL, values = TRUE, n = .agent_full_rows) {
		if (!(is.character(section) && length(section) >= 1L && !anyNA(section))) {
			stop("`section` must be one or more section names, separated by commas.", call. = FALSE)
		}
		sections <- trimws(unlist(strsplit(section, ",", fixed = TRUE)))
		sections <- sections[nzchar(sections)]
		d <- .agent_data(data, envir, root)
		response <- .agent_arg(response)
		goal <- .agent_arg(goal)
		if (is.null(values) || is.na(values)) values <- TRUE
		if (is.null(n) || (length(n) == 1L && is.na(n))) n <- .agent_full_rows
		report <- agent_report(d$data, response = response, goal = goal, values = values, data_expr = d$data_expr)
		numbers <- agent_section(report, sections, n = n)
		if (length(sections) == 1L) numbers <- stats::setNames(list(numbers), sections)
		## Every row: print() stops at getOption("max.print") entries
		op <- options(max.print = .Machine$integer.max)
		on.exit(options(op), add = TRUE)
		table <- function(s) {
			if (NROW(numbers[[s]]) == 0L) return(paste0("No numbers for section ", s, "."))
			total <- NROW(report$sections[[s]])
			## A label wider than the console would get a line of its own in the table, and could pass for a line of the text
			labels <- if (s == "structure") report$header$labels
			if (length(labels)) numbers[[s]]$label <- NULL
			c(
				utils::capture.output(print(numbers[[s]], row.names = FALSE)),
				if (length(labels)) c("", .labels_header, .label_lines(labels, .agent_thresholds$label_tool_chars)),
				if (nrow(numbers[[s]]) < total) {
					paste0(
						"Showing the strongest ", .count(nrow(numbers[[s]])), " of ", .count(total),
						" rows; pass a larger n for more."
					)
				}
			)
		}
		if (length(sections) == 1L) return(paste(table(sections), collapse = "\n"))
		out <- lapply(seq_along(sections), function(i) c(if (i > 1L) "", paste0("== ", sections[i], " =="), table(sections[i])))
		paste(unlist(out), collapse = "\n")
	}
	goal_type <- function() {
		ellmer::type_enum(c("explore", "predict", "cluster", "forecast"), paste(
			"Optional purpose of the analysis. explore: a general look at the data. predict: model the",
			"response, adding class balance, leakage and best predictors. cluster: group the rows, adding",
			"scale differences, correlated groups and identifiers to leave out. forecast: predict over time,",
			"adding the time column, its gaps and the response's trend and seasonality. Leave out to get",
			"the general findings, plus the columns that look like outcomes."
		), required = FALSE)
	}
	values_type <- function() {
		ellmer::type_boolean(paste(
			"Optional, true by default. Set to false to leave out every value taken from the data (level",
			"names, minimums, maximums, dates, outlier values), keeping column names and labels, counts and statistics."
		), required = FALSE)
	}

	list(
		ellmer::tool(
			profile_data,
			name = "profile_data",
			annotations = .read_only_annotations("Profile a dataset"),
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
				goal = goal_type(),
				values = values_type()
			)
		),
		ellmer::tool(
			profile_section,
			name = "profile_section",
			annotations = .read_only_annotations("Get the full numbers of a profile"),
			description = paste(
				"Get the full numbers behind the profile, as tables: the numbers the findings summarise, such as each",
				"column's importance and the baseline's cleaning recipe. profile_data ends with a Full numbers line",
				"naming the sections to get; pass those sections (comma-separated) with the same response, goal and",
				"values. Call it after profile_data, before suggesting next steps."
			),
			arguments = list(
				data = ellmer::type_string(paste(
					"The same data as given to profile_data: a path to a CSV, TSV or Parquet file under the",
					"server's working folder, or, in an R chat, the name of a data frame."
				)),
				section = ellmer::type_string(paste0(
					"The sections whose numbers to return: one, or several separated by commas, from ",
					paste(.agent_sections, collapse = ", "), "."
				)),
				response = ellmer::type_string(
					"Optional name of the response column, the same as given to profile_data.", required = FALSE
				),
				goal = goal_type(),
				values = values_type(),
				n = ellmer::type_integer(paste(
					"Optional, 50 by default. Most rows to return for the correlation and pca sections, strongest first;",
					"the other sections always come whole."
				), required = FALSE)
			)
		)
	)
}

#' The annotations of a tool that only reads
#'
#' True of a tool that changes none of the user's files, refuses URLs and reads only inside its root or \code{envir}.
#' @param title the name a client shows for the tool.
#' @noRd
.read_only_annotations <- function(title) {
	ellmer::tool_annotations(
		title = title, read_only_hint = TRUE, destructive_hint = FALSE, idempotent_hint = TRUE, open_world_hint = FALSE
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
	inside <- function(x, self = FALSE) startsWith(x, paste0(sub("/$", "", root), "/")) || (self && x == root)
	outside <- function() {
		stop(
			"Path is outside the allowed folder ", root, ". Set options(DataExplorer.agent_root = ...) to widen it.",
			call. = FALSE
		)
	}
	# A Windows device path, which can name a host too (\??\UNC\host\share)
	if (grepl("^[/\\\\]\\?\\?[/\\\\]", data)) outside()
	# Looking up a network path contacts the host it names, so one is judged by its text alone, before anything
	# touches the file system: it goes on only when root is a network path too, lies over it, and it has no "..".
	if (grepl("^[/\\\\]{2}", data)) {
		slashed <- function(x) gsub("\\", "/", x, fixed = TRUE)
		network_root <- sub("/+$", "", slashed(root))
		data <- slashed(data)
		if (!(startsWith(network_root, "//") && startsWith(data, paste0(network_root, "/")) &&
			!".." %in% strsplit(data, "/", fixed = TRUE)[[1]])) {
			outside()
		}
	}
	full <- if (grepl("^(/|~|[A-Za-z]:)", data)) data else file.path(root, data)
	# Judge where the path points by its deepest existing ancestor, as the operating system resolves it, so that
	# nothing is learnt about what lies outside root and ".." over a missing folder cannot reach a link.
	ancestor <- full
	while (!file.exists(ancestor) && dirname(ancestor) != ancestor) ancestor <- dirname(ancestor)
	if (!inside(normalizePath(ancestor, winslash = "/", mustWork = TRUE), self = TRUE)) outside()
	if (!file.exists(full)) stop("File not found: ", data, call. = FALSE)
	path <- normalizePath(full, winslash = "/", mustWork = TRUE)
	if (!inside(path)) outside()
	ext <- tolower(tools::file_ext(path))
	quoted <- encodeString(path, quote = "\"")
	if (ext %in% c("csv", "tsv", "txt")) {
		list(data = data.table::fread(file = path), data_expr = paste0("data.table::fread(file = ", quoted, ")"))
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
