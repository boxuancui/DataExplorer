#' Sections of the agent report
#'
#' The sections findings belong to, in the order ties are broken. The first eight follow the report's sections;
#' the last five are about likely targets and goals.
#' @noRd
.agent_sections <- c(
	"overview", "structure", "missing", "distribution", "categories", "correlation", "pca", "response",
	"targets", "predict", "baseline", "cluster", "forecast"
)

#' Report sections behind each agent section
#'
#' Plan section ids (see \code{.plan_sections}) and the agent section they map to. Plan sections not named here
#' (headings, and sections broken down by a configured \code{by} or \code{with}) have no agent section.
#' @noRd
.plan_to_agent <- c(
	introduce = "overview",
	plot_intro = "overview",
	data_structure = "structure",
	missing_profile = "missing",
	plot_histogram = "distribution",
	plot_density = "distribution",
	plot_normal_qq = "distribution",
	plot_frequency_bar = "categories",
	correlation_analysis = "correlation",
	principal_component_analysis = "pca",
	plot_response_histogram = "response",
	plot_response_density = "response",
	plot_response_bar = "response",
	plot_response_qq = "response",
	plot_response_boxplot = "response",
	plot_response_scatterplot = "response"
)

#' Goals of the agent report
#' @noRd
.agent_goals <- c("explore", "predict", "cluster", "forecast")

#' Weight of each section for each goal
#'
#' A finding's rank score is its score times the weight of its section for the report's goal, so a goal brings
#' its sections forward. Weights not set here are 1.
#' @noRd
.agent_goal_weight <- local({
	w <- sapply(.agent_goals, function(goal) {
		stats::setNames(as.list(rep(1, length(.agent_sections))), .agent_sections)
	}, simplify = FALSE)
	w$predict[c("predict", "baseline", "response", "missing")] <- list(1.5, 1.4, 1.3, 1.1)
	w$cluster[c("cluster", "correlation", "pca", "distribution")] <- list(1.5, 1.3, 1.3, 1.1)
	w$forecast[c("forecast", "baseline", "distribution")] <- list(1.5, 1.4, 1.1)
	w
})

#' Weight of a section for a goal
#' @param goal one of \code{.agent_goals}.
#' @param section one of \code{.agent_sections}.
#' @return the weight.
#' @noRd
.goal_weight <- function(goal, section) .agent_goal_weight[[goal]][[section]]

#' Create a finding
#'
#' @param section one of \code{.agent_sections}.
#' @param rule the rule's id.
#' @param score importance, in [0, 1].
#' @param statement one sentence.
#' @param evidence a named list of numbers (or short strings) behind the statement.
#' @param columns names of the columns the finding is about.
#' @param call one line of R drawing the finding's chart (see \code{.finding_call}), or \code{NA}.
#' @return a data.table with one row and columns \code{section, rule, score, statement, evidence, columns, call};
#' \code{evidence} and \code{columns} are list columns.
#' @noRd
.finding <- function(section, rule, score, statement, evidence = list(), columns = character(), call = NA_character_) {
	if (!(length(section) == 1L && section %in% .agent_sections)) stop("`section` must be one of .agent_sections.")
	if (!(is.numeric(score) && length(score) == 1L && !is.na(score) && score >= 0 && score <= 1)) {
		stop("`score` must be a number in [0, 1].")
	}
	if (!is.list(evidence) || (length(evidence) && (is.null(names(evidence)) || any(!nzchar(names(evidence)))))) {
		stop("`evidence` must be a named list.")
	}
	## A call cut to its first columns (see .finding_call) says so
	drawn <- attr(call, "columns_drawn")
	if (!is.null(drawn)) evidence$call_draws <- paste0(drawn[1L], " of ", drawn[2L], " columns")
	data.table(
		section = section, rule = rule, score = as.numeric(score), statement = statement,
		evidence = list(evidence), columns = list(as.character(columns)), call = as.character(call)
	)
}

#' No findings
#' @return a data.table with the columns of \code{.finding} and no rows.
#' @noRd
.no_findings <- function() .finding("overview", "", 0, "")[0L]

#' Findings of one rule, one per row of a table
#' @param t the table; rows are the findings' columns.
#' @param make a function of a row's index giving that row's finding.
#' @return a data.table of findings.
#' @noRd
.per_row <- function(t, make) {
	if (is.null(t) || !nrow(t)) return(.no_findings())
	rbindlist(lapply(seq_len(nrow(t)), make))
}

#' Nothing a rule could check
#'
#' What a rule gives, instead of \code{.no_findings}, when the data has nothing for it to compute: its section is then not
#' listed as checked on its account (#317).
#' @param reason why, as the reason the section is skipped when none of its rules found or checked anything.
#' @return a data.table as \code{.no_findings}, with the attribute \code{not_checked}.
#' @noRd
.not_checked <- function(reason) {
	f <- .no_findings()
	setattr(f, "not_checked", reason)
	f
}

#' Did a helper find nothing to check?
#' @noRd
.is_not_checked <- function(x) !is.null(attr(x, "not_checked", exact = TRUE))

#' Were columns given with names that are not valid UTF-8, or that R cannot translate?
#'
#' No code can give such a name, so the report's calls select by position (#307, #357).
#' @param ctx the report's context.
#' @param columns names of columns in the report.
#' @return \code{TRUE} when one of them has another name in the data.
#' @noRd
.renamed <- function(ctx, columns) {
	given <- attr(ctx$dt, "given_names", exact = TRUE)
	!is.null(given) && isTRUE(any(given[match(columns, names(ctx$dt))] != .exact_names(ctx$dt, columns)))
}

#' Columns whose names are not valid UTF-8, those that only lack a mark aside (see \code{.lacks_mark})
#' @param ctx the report's context.
#' @return their names in the report.
#' @noRd
.invalid_names <- function(ctx) {
	given <- attr(ctx$dt, "given_names", exact = TRUE)
	Filter(function(col) .renamed(ctx, col), names(ctx$dt)[!validUTF8(as.character(given))])
}

#' Write a selection of columns
#' @param ctx the report's context.
#' @param columns the columns.
#' @return e.g. \code{as.data.frame(x)["a"]}.
#' @noRd
.select_expr <- function(ctx, columns) {
	index <- if (.renamed(ctx, columns)) deparse1(as.numeric(match(columns, names(ctx$dt)))) else .code_text(.exact_names(ctx$dt, columns))
	paste0("as.data.frame(", ctx$data_expr, ")[", index, "]")
}

#' Read columns with value labels by their plain values in a call
#'
#' When haven is loaded, base R's functions follow its classes: \code{na.omit} drops SPSS's user-defined missing values,
#' which the report counts as values. When it is not, some functions stop (#313).
#' @param ctx the report's context.
#' @param data an expression of the call, as a string.
#' @param columns the columns it holds.
#' @return \code{data}, with a conversion around it only when one of the columns has such a class.
#' @noRd
.plain_expr <- function(ctx, data, columns = names(ctx$dt)) {
	labelled <- attr(ctx$dt, "labelled", exact = TRUE)
	labelled <- labelled[names(labelled) %in% columns]
	if (!length(labelled)) return(data)
	## A vector is one column
	if (isFALSE(ctx$select)) return(paste0("unclass(", data, ")"))
	## Every haven_labelled is a vctrs_vctr
	class <- if (all(labelled == "haven_labelled")) "haven_labelled" else "vctrs_vctr"
	paste0("rapply(", data, ", unclass, ", deparse1(class), ", how = \"replace\")")
}

#' Read integer64 columns as doubles in a call
#'
#' Functions outside this package take the bits of these columns for small doubles (#336). \code{as.integer64} changes
#' nothing: naming bit64 loads it, and only then does \code{as.double} know these columns.
#' @inheritParams .plain_expr
#' @return \code{data}, with a conversion around it only when one of the columns is integer64.
#' @noRd
.double_expr <- function(ctx, data, columns = names(ctx$dt)) {
	if (!any(names(attr(ctx$dt, "integer64", exact = TRUE)) %in% columns)) return(data)
	paste0("rapply(", data, ", function(x) as.double(bit64::as.integer64(x)), \"integer64\", how = \"replace\")")
}

#' Write a column's name as a variable in a call
#' @param name the name, as it is in the data.
#' @return the name, in backticks when it needs them, or \code{NA} when R cannot read it back: no \code{\\u} escape may
#' stand between backticks.
#' @noRd
.name_expr <- function(name) {
	if (!identical(.code_text(name), deparse1(name))) return(NA_character_)
	code <- deparse1(as.name(name), backtick = TRUE)
	read <- tryCatch(parse(text = code, keep.source = FALSE)[[1L]], error = function(e) NULL)
	if (is.name(read)) code else NA_character_
}

#' Write a finding's call
#'
#' One line of R drawing the finding's chart, written against the report's data expression.
#' \code{as.data.frame(x)[cols]} selects columns: \code{x[, "a"]} drops to a vector for data frames and
#' \code{x["a"]} is a key join for data.tables.
#' @param fun name of an exported DataExplorer function.
#' @param ctx the report's context (see \code{.agent_context}): its \code{data_expr}, and \code{select}, which is
#' \code{FALSE} when the data's columns cannot be selected by name from \code{as.data.frame} (a vector or a table,
#' whose columns \code{as.data.frame} names otherwise): the call then draws the whole data.
#' @param columns columns to draw, or \code{NULL} for the whole data. The call draws the first
#' \code{.agent_thresholds$call_columns} of them, so no call is longer than a line: \code{.finding} then says so in
#' the evidence.
#' @param args a named list of further arguments, each deparsed.
#' @param drop columns to leave out of the whole data instead (\code{columns} is then ignored), or \code{NULL}.
#' @return a string; when \code{columns} was cut, with the attribute \code{columns_drawn}: the columns drawn and
#' the columns given.
#' @noRd
.finding_call <- function(fun, ctx, columns = NULL, args = list(), drop = NULL) {
	expr <- ctx$data_expr
	max_columns <- .agent_thresholds$call_columns
	drawn <- NULL
	if (isFALSE(ctx$select)) {
		data <- expr
	} else if (!is.null(drop)) {
		data <- if (.renamed(ctx, drop)) {
			paste0("as.data.frame(", expr, ")[-", deparse1(as.numeric(match(drop, names(ctx$dt)))), "]")
		} else {
			paste0("as.data.frame(", expr, ")[setdiff(names(as.data.frame(", expr, ")), ", .code_text(.exact_names(ctx$dt, drop)), ")]")
		}
	} else if (is.null(columns)) {
		data <- expr
	} else {
		if (length(columns) > max_columns) {
			drawn <- c(max_columns, length(columns))
			columns <- columns[seq_len(max_columns)]
		}
		data <- .select_expr(ctx, columns)
		## The position in the selection, as a name made unique among all the columns may differ there
		if (!is.null(args$by)) {
			args$by <- if (.renamed(ctx, columns)) as.numeric(match(args$by, columns)) else .exact_names(ctx$dt, args$by)
		}
	}
	args <- vapply(names(args), function(nm) paste0(nm, " = ", .code_text(args[[nm]])), "", USE.NAMES = FALSE)
	call <- paste0("DataExplorer::", fun, "(", paste(c(data, args), collapse = ", "), ")")
	if (!is.null(drawn)) attr(call, "columns_drawn") <- as.integer(drawn)
	call
}

#' Create the report's context
#'
#' What rules read: the data, its columns, the arguments of the report, plus statistics computed
#' once however many rules ask for them.
#' @param dt input data.table, plottable (see \code{.plottable}).
#' @param meta output of \code{.col_meta(dt)}.
#' @param response name of the response column, or \code{NULL}.
#' @param goal one of \code{.agent_goals}.
#' @param values may findings quote values from the data?
#' @param data_expr the data expression calls are written against.
#' @param select can calls select columns of the data by name? See \code{.finding_call}.
#' @param goal_assumed was the goal assumed (not given)? Likely targets are looked for only when it was, and there
#' is no response.
#' @param sample the rows of \code{dt} that pairwise and model statistics read (see \code{.sample_rows}), or
#' \code{NULL} for all of them.
#' @param call_args the other arguments of an \code{agent_section} call that builds the same report, as code.
#' @param tool see \code{.build_report}.
#' @return an environment with those fields (\code{dt} is all the data, \code{sample} the sampled rows and
#' \code{sample_meta} their column facts) and these
#' functions:
#' \itemize{
#'   \item{\code{memo(key, fun)}: \code{fun()}, computed once per key.}
#'   \item{\code{stats(name)}: the statistics \code{.stats_<name>} computes (intro, missing, shape, time, levels,
#'   association, missing_pattern, correlation or prcomp; association and missing_pattern use the response as
#'   target), or the reason they are skipped. Counts and per-column facts a sample could change (intro, missing,
#'   time and levels) read all the data; the others read the sample (see \code{.sample_meta}), and the shape table
#'   then gives the full data's counts (\code{n}, \code{n_missing}, \code{n_unique}) beside the sample's moments.}
#'   \item{\code{skip(section, reason)}: a rule's way to say its section turned out to be skipped, after the plan
#'   kept it; \code{skipped()} gives those reasons, named by section.}
#' }
#' @noRd
.agent_context <- function(dt, meta, response, goal, values, data_expr, select = TRUE, goal_assumed = FALSE,
                           sample = NULL, call_args = character(), tool = FALSE) {
	ctx <- new.env(parent = emptyenv())
	ctx$dt <- dt
	ctx$sample <- if (is.null(sample)) dt else sample
	smeta <- .sample_meta(meta, ctx$sample, nrow(dt))
	ctx$meta <- meta
	ctx$sample_meta <- smeta
	ctx$response <- response
	ctx$goal <- goal
	ctx$values <- values
	ctx$data_expr <- data_expr
	ctx$select <- select
	ctx$goal_assumed <- goal_assumed
	ctx$call_args <- call_args
	ctx$tool <- tool
	cache <- new.env(parent = emptyenv())
	skipped <- new.env(parent = emptyenv())
	ctx$skip <- function(section, reason) assign(section, reason, envir = skipped)
	ctx$skipped <- function() unlist(as.list(skipped))[intersect(.agent_sections, ls(skipped))]
	ctx$memo <- function(key, fun) {
		if (!exists(key, envir = cache, inherits = FALSE)) assign(key, fun(), envir = cache)
		get(key, envir = cache, inherits = FALSE)
	}
	ctx$stats <- function(name) {
		ctx$memo(paste0("stats:", name), function() {
			sample <- ctx$sample
			s <- .stats_or_skip(switch(name,
				## Counts and per-column facts: all the data
				intro = .stats_intro(dt, meta),
				missing = .stats_missing(dt, meta),
				time = .stats_time(dt, meta),
				levels = .stats_levels(dt, meta),
				## Moments, pairs and models: the sample
				shape = .stats_shape(sample, smeta),
				association = .stats_association(.without_codes(ctx), smeta, response),
				missing_pattern = .stats_missing_pattern(sample, smeta, response, .without_codes(ctx)),
				## As the report's plots compute them: correlation of the numbers, pairwise complete (plot_correlation's
				## defaults for maxcat), principal components of the complete rows without the response (plot_prcomp's)
				correlation = suppressWarnings(.stats_correlation(.without_codes(ctx), smeta, "continuous", 20L, list(use = "pairwise.complete.obs"))),
				prcomp = .agent_prcomp(ctx),
				stop("Unknown statistics: ", name)
			))
			if (!is.null(s$skipped)) return(s$skipped)
			if (name == "shape" && nrow(sample) < nrow(dt)) {
				t <- copy(s$tables$numeric)
				i <- match(t$feature, meta$name)
				set(t, j = "n", value = nrow(dt) - meta$n_missing[i])
				set(t, j = "n_missing", value = meta$n_missing[i])
				set(t, j = "n_unique", value = meta$n_unique[i])
				s$tables$numeric <- t
			}
			s
		})
	}
	ctx
}

#' A table of the report's statistics
#' @param ctx the report's context.
#' @param stat name of the statistics (see \code{.agent_context}).
#' @param table name of the table.
#' @return the table as a data.table, or \code{NULL} when the statistics are skipped.
#' @noRd
.agent_table <- function(ctx, stat, table) {
	if (!ncol(ctx$dt)) return(NULL)
	s <- ctx$stats(stat)
	if (is.character(s)) NULL else s$tables[[table]]
}

#' Columns the principal components leave out
#' @param ctx the report's context.
#' @return the response and, to cluster by, those of \code{.cluster_left_out}.
#' @noRd
.pca_left_out <- function(ctx) {
	intersect(names(ctx$dt), c(ctx$response, if (.when_cluster(ctx)) .cluster_left_out(ctx)))
}

#' The report's principal components
#'
#' Those of the complete rows of the sample, as \code{plot_prcomp} computes them. A category is one 0/1 column per level, so
#' a few of them can make more columns than can be told apart, or computed in seconds (#317): the section is then skipped.
#'
#' \code{dummify} names the column of a level "<column>_<level>" and makes that a plain R name, so two of them can be the same
#' (columns "a-b" and "a.b") and none says which column it is of. So the categories get names of their own first.
#' @param ctx the report's context.
#' @return the statistics of \code{.stats_prcomp}, with \code{features}: a data.table with a row per row of the rotation, the
#' \code{source} column and \code{level}, the level as \code{dummify} writes it (\code{NA} for a numeric column). The
#' rotation's \code{Feature} is "<column>_<level>", or the numeric column.
#' @noRd
.agent_prcomp <- function(ctx) {
	th <- .agent_thresholds
	out <- .pca_left_out(ctx)
	left <- as.list(ctx$dt)[setdiff(names(ctx$dt), out)]
	if (length(out) && all(vapply(left, function(x) .isDate(x) || all(.is_na(x)), TRUE))) {
		.stats_skip(paste0(
			"No column is left besides ", if (any(vapply(left, .isDate, TRUE))) "dates and ",
			if (identical(out, ctx$response)) "the response (" else "those to leave out (", .name_list(out),
			"), and components need two or more."
		))
	}
	data <- ctx$sample
	data <- stats::na.omit(if (length(out)) data[, setdiff(names(data), out), with = FALSE] else data)
	columns <- .drop_dates(data)
	levels <- .n_categories(columns)
	numeric <- vapply(columns, is.numeric, TRUE)
	numbers <- sum(numeric & levels > 1)
	categories <- levels[!numeric & levels > 1 & levels <= th$bar_maxcat]
	if (numbers + length(categories) == 1L) {
		.stats_skip(paste0(
			"Only one column ", if (length(out)) paste0("besides ", .name_list(out), " "),
			"has values that vary in the complete rows, and components need two or more."
		))
	}
	wide <- numbers + sum(categories)
	if (length(categories) && ((wide > th$pca_columns && numbers <= th$pca_columns) || (wide > nrow(data) && numbers <= nrow(data)))) {
		.stats_skip(paste0(
			"As one column per category the data has ", .count(wide), " columns, ",
			if (wide > nrow(data)) paste0("more than its ", .n_of(nrow(data), "complete row"))
			else paste0("more than the ", .count(th$pca_columns), " that components are computed for"), "."
		))
	}
	## dummify's message about columns with too many levels is for people; the agent report prints only itself.
	## variance_cap 2 keeps every component's rotation: rules choose the components they describe
	coded <- which(!numeric)
	stem <- "level"
	while (any(startsWith(names(columns), stem))) stem <- paste0(stem, "s")
	real <- copy(names(columns))
	if (length(coded)) setnames(columns, coded, paste0(stem, coded))
	s <- suppressMessages(.stats_prcomp(columns, th$bar_maxcat, list(scale. = TRUE), 2, wide = TRUE))
	rotation <- s$tables$rotation
	feature <- rotation$Feature
	source <- feature
	level <- rep(NA_character_, length(feature))
	of_level <- startsWith(feature, stem)
	end <- regexpr("_", feature[of_level], fixed = TRUE)
	source[of_level] <- real[as.integer(substr(feature[of_level], nchar(stem) + 1L, end - 1L))]
	level[of_level] <- substring(feature[of_level], end + 1L)
	set(rotation, j = "Feature", value = ifelse(of_level, paste0(source, "_", level), source))
	s$features <- data.table(source = source, level = level)
	s$rows <- nrow(data)
	s
}

#' Column facts of a sample
#'
#' The statistics read from a sample need its own missing counts (shares and overlaps of missing values are of its
#' rows), and a column without any value in the sample is all missing there. Kinds and distinct values stay the
#' full data's.
#' @param meta output of \code{.col_meta} for all the data.
#' @param sample the sampled rows.
#' @param n_rows the full data's rows.
#' @return \code{meta}, with the sample's \code{n_missing} and its all-missing columns when \code{sample} has fewer
#' rows than \code{n_rows}.
#' @noRd
.sample_meta <- function(meta, sample, n_rows) {
	if (nrow(sample) == n_rows) return(meta)
	n_missing <- vapply(sample, function(x) sum(.is_na(x)), 0L, USE.NAMES = FALSE)
	meta <- copy(meta)
	set(meta, j = "n_missing", value = n_missing)
	set(meta, j = "kind", value = ifelse(n_missing == nrow(sample), "all_missing", meta$kind))
	meta
}

#' Run an expression with a fixed seed
#'
#' Evaluate \code{expr} after \code{set.seed(seed)} with R's default generators (so the user's \code{RNGkind} does
#' not change the result), then put the user's random state back: their \code{.Random.seed}, or none when there was
#' none (with their generator kinds).
#' @param seed an integer seed.
#' @param expr the expression.
#' @return the value of \code{expr}.
#' @noRd
.with_seed <- function(seed, expr) {
	env <- globalenv()
	had_seed <- exists(".Random.seed", envir = env, inherits = FALSE)
	if (had_seed) old_seed <- get(".Random.seed", envir = env, inherits = FALSE) else old_kind <- RNGkind()
	on.exit({
		if (had_seed) {
			assign(".Random.seed", old_seed, envir = env)
		} else {
			## Setting the kinds seeds the generator; the seed it makes goes, as there was none
			suppressWarnings(do.call(RNGkind, as.list(old_kind)))
			if (exists(".Random.seed", envir = env, inherits = FALSE)) rm(".Random.seed", envir = env)
		}
	})
	set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
	expr
}

#' Sample rows
#'
#' Rows for the statistics that read a sample, drawn without replacement under a fixed seed and kept in their order.
#' @param dt a data.table.
#' @param max_rows most rows to keep.
#' @param seed the seed (see \code{.with_seed}).
#' @return a list with \code{dt}, the rows kept (\code{dt} itself when it has at most \code{max_rows} rows), and
#' \code{sampled}: \code{NULL}, or a list with \code{rows_used}, \code{rows_total} and \code{seed}.
#' @noRd
.sample_rows <- function(dt, max_rows, seed = 1L) {
	n <- nrow(dt)
	if (n <= max_rows) return(list(dt = dt, sampled = NULL))
	size <- as.integer(floor(max_rows))
	rows <- sort(.with_seed(seed, sample.int(n, size)))
	list(dt = dt[rows], sampled = list(rows_used = size, rows_total = n, seed = as.integer(seed)))
}

#' Which agent sections run, and why others are skipped
#'
#' An agent section runs when a plan section maps to it and is not skipped, or when no plan section can map to
#' it (the goal and target sections). Overview and structure always run. A section all of whose plan sections are
#' skipped is skipped with the first one's reason.
#' @param plan output of \code{.plan_sections}.
#' @return a list with \code{run}, the sections that run, and \code{skipped}, a data.table with \code{section} and
#' \code{reason}, both in \code{.agent_sections} order.
#' @noRd
.agent_section_status <- function(plan) {
	ids <- vapply(plan, function(s) s$id, "")
	mapped <- .plan_to_agent[ids]
	reasons <- lapply(plan, function(s) s$reason)
	run <- character()
	skipped <- data.table(section = character(), reason = character())
	for (section in .agent_sections) {
		if (section %in% c("overview", "structure") || !(section %in% .plan_to_agent)) {
			run <- c(run, section)
			next
		}
		here <- which(!is.na(mapped) & mapped == section)
		if (!length(here)) next
		if (all(!vapply(reasons[here], is.null, TRUE))) {
			skipped <- rbind(skipped, data.table(section = section, reason = reasons[[here[1L]]]))
		} else {
			run <- c(run, section)
		}
	}
	list(run = run, skipped = skipped)
}

#' Run sections that the plan skips for a reason that is not true of the agent report
#'
#' \code{create_report} computes correlations on the complete rows of all the columns, the agent report on those of each pair:
#' it can do so without any complete row. And the plan does not count the response among the features of the components, but
#' calls it no feature at all: \code{.agent_prcomp} says what is left.
#' @param status output of \code{.agent_section_status}.
#' @param meta,response as in \code{.agent_context}.
#' @return \code{status}, with these sections run.
#' @noRd
.keep_sections <- function(status, meta, response) {
	kinds <- meta$kind[!(meta$name %in% response)]
	keep <- c(
		if (sum(meta$kind == "continuous") >= 2L) "correlation",
		if (!is.null(response) && !any(kinds %in% c("continuous", "discrete"))) "pca"
	)
	keep <- intersect(keep, status$skipped$section)
	status$run <- intersect(.agent_sections, c(status$run, keep))
	status$skipped <- status$skipped[!(status$skipped$section %in% keep)]
	status
}

#' Say that no discrete column is within plot_bar's limit
#'
#' \code{create_report} then leaves its bar chart out without a word, so the plan has no section to give a reason
#' (#310).
#' @param status output of \code{.agent_section_status}.
#' @param dt,meta the data and its columns, as in \code{.agent_context}.
#' @return \code{status}, with the categories section skipped when that is why it does not run. Its rules that work with
#' many levels still do: \code{partial} then names it. The reason says in which columns \code{.spelling_variants} looks.
#' @noRd
.skip_many_levels <- function(status, dt, meta) {
	columns <- .cols(meta, "discrete")
	if (!length(columns) || "categories" %in% c(status$run, status$skipped$section)) return(status)
	maxcat <- .agent_thresholds$bar_maxcat
	if (any(.n_categories(dt[, columns, with = FALSE]) <= maxcat)) return(status)
	is_text <- vapply(columns, function(col) is.character(dt[[col]]) || is.factor(dt[[col]]), TRUE)
	looked <- setdiff(columns[is_text], meta$name[.id_like(dt, meta)])
	status <- .skip_sections(status, "categories", paste0(
		"Every discrete column has more than ", maxcat, " categories (", .name_list(columns), "): bar charts and checks of ",
		"common and rare levels are skipped. Levels that differ only in case or spacing were ",
		if (!length(looked)) {
			"not looked for, as columns that look like identifiers or are not text are left out."
		} else {
			paste0("looked for", if (length(looked) < length(columns)) paste0(" in ", .name_list(looked)), ".")
		}
	))
	status$partial <- "categories"
	status
}

#' Run the rules
#'
#' Run the rules of the sections that run, weigh their findings by goal, drop those another one repeats (see
#' \code{.drop_repeats}), cap each rule's (see \code{.cap_rule}) and sort them. A rule with a \code{when} runs only when that
#' function of the context gives \code{TRUE}: a section none of whose rules ran is neither checked nor skipped (the goal
#' sections of other goals).
#' @param ctx the report's context.
#' @param run sections that run.
#' @param partial sections of which only the rules with \code{many_levels} run (see \code{.skip_many_levels}).
#' @return a list with \code{findings} (sorted, without ids), \code{summary} (which of them sum up others, see
#' \code{.cap_rule}), \code{quiet}, the sections whose rules checked something and found nothing (without the
#' \code{partial} ones), \code{covered}, those of them whose findings others repeat, \code{skipped}, the reasons (named by
#' section) of sections whose statistics skipped or in which no rule had anything to check, and \code{with_numbers}, the
#' sections that ran rules and were not skipped by their statistics.
#' @noRd
.run_rules <- function(ctx, run, partial = character()) {
	found <- list(.no_findings())
	from <- integer()
	ran <- checked <- character()
	unchecked <- character()
	more <- list()
	for (k in seq_along(.agent_rules)) {
		rule <- .agent_rules[[k]]
		section <- rule$section
		if (!(section %in% run || (section %in% partial && isTRUE(rule$many_levels)))) next
		if (!is.null(rule$when) && !isTRUE(get(rule$when, mode = "function")(ctx))) next
		ran <- union(ran, section)
		f <- if (nrow(ctx$dt) || section == "overview") get(rule$fun, mode = "function")(ctx) else .not_checked("The data has no rows.")
		reason <- attr(f, "not_checked", exact = TRUE)
		if (is.null(reason)) {
			if (!isTRUE(rule$aside)) checked <- union(checked, section)
		} else if (!(section %in% names(unchecked))) {
			unchecked[section] <- reason
		}
		found[[length(found) + 1L]] <- f
		more[[rule$id]] <- attr(f, "more", exact = TRUE)
		from <- c(from, rep(k, nrow(f)))
	}
	findings <- rbindlist(found)
	before <- unique(findings$section)
	weight <- vapply(findings$section, function(s) .goal_weight(ctx$goal, s), 0, USE.NAMES = FALSE)
	## Nearly every finding on the response is computed with its lone values, and the baseline with its codes for missing, so
	## they come before all of them
	lone <- which(findings$rule == "lone_values" & findings$columns %in% ctx$response)
	coded <- which(findings$rule == "coded_missing" & findings$columns %in% ctx$response)
	weight[c(lone, coded)] <- max(unlist(.agent_goal_weight[[ctx$goal]]))
	findings$score <- findings$score * weight
	findings$statement[lone] <- .with_lone_use(findings$statement[lone], findings, ran, ctx)
	findings$statement[coded] <- .with_code_use(findings$statement[coded], findings, ctx)
	kept <- .drop_repeats(findings, ctx)
	findings <- kept$findings
	from <- from[kept$rows]
	findings <- lapply(unique(from), function(k) {
		.cap_rule(findings[from == k], .agent_rules[[k]], ctx, more[[.agent_rules[[k]]$id]])
	})
	findings <- if (length(findings)) rbindlist(findings) else .cap_rule(.no_findings(), NULL, ctx)
	## Ties: section order, then place (see .cap_rule), summaries last
	findings <- findings[order(-findings$score, match(findings$section, .agent_sections), findings$place)]
	summary <- findings$summary
	findings[, c("summary", "place") := NULL]
	stopped <- ctx$skipped()
	silent <- setdiff(ran, c(before, names(stopped), partial))
	nothing <- setdiff(silent, checked)
	## Such a rule alone (see .agent_rules) says nothing about its section
	unchecked[setdiff(nothing, names(unchecked))] <- "The data has nothing for its other checks."
	covered <- setdiff(before, findings$section)
	in_order <- function(x) intersect(.agent_sections, x)
	list(
		findings = findings, summary = summary, quiet = in_order(c(setdiff(silent, nothing), covered)), covered = in_order(covered),
		skipped = c(stopped, unchecked[nothing]), with_numbers = in_order(setdiff(ran, names(stopped)))
	)
}

#' Findings that say what another one says
#'
#' The one place for them (#317): when a finding of the rule \code{covering} stands for the same thing as one of
#' \code{covered}, only the first is reported. \code{same} says what must match: "columns" (the same column, or pair of
#' columns), "among" (the covered finding's column is one the covering finding's statement names) or "nothing" (both are about the whole
#' data). \code{adds} are the numbers of the covered finding to add to the evidence of the other when it lacks them, named
#' as they are there. \code{says} has, by covered rule, a function of the covered finding's evidence giving words that the
#' statement of the other lacks, or \code{NULL} when it has none. \code{only_when} names a function of the context, the covered finding's rule and its column:
#' the finding is covered only when that gives \code{TRUE}. With \code{keeps_rank} the covering finding takes the rank
#' score of the other when that is higher, so that a report cut short never lacks both. A rule that is covered itself comes
#' after the one covering it: a finding left out covers nothing.
#' @noRd
.agent_repeats <- list(
	list(covering = "leakage", covered = c("strong_correlation", "near_duplicate"), same = "columns"),
	list(covering = "top_predictors", covered = c("strong_correlation", "near_duplicate"), same = "columns"),
	list(covering = "response_strongest", covered = c("strong_correlation", "near_duplicate"), same = "columns",
	     says = list(near_duplicate = function(evidence) "they are almost perfectly correlated")),
	list(covering = "lone_values", covered = c("skewed", "heavy_tails", "outliers", "target_balance"), same = "columns",
	     only_when = ".only_lone", keeps_rank = TRUE),
	list(covering = "target_balance", covered = "skewed", same = "columns", adds = c("skewness", "unique_values")),
	list(covering = "baseline_dominant", covered = "baseline_importance", same = "columns"),
	list(covering = "pca_structure", covered = "pca_compact", same = "nothing"),
	list(covering = "ids_to_drop", covered = "id_like", same = "among", adds = c("unique_values", "rows")),
	list(covering = "time_column", covered = "date_range", same = "columns", adds = c("placeholder", "placeholder_rows"),
	     says = list(date_range = function(evidence) .placeholder_words(evidence))),
	list(covering = "irregular_time", covered = "date_gaps", same = "columns"),
	list(covering = "high_cardinality", covered = "rare_levels", same = "columns", adds = c("rare_levels", "rare_share", "rows_with_value", "digit_levels"),
	     says = list(rare_levels = function(evidence) {
	     	n_missing <- length(evidence$rows_with_value)
	     	of <- paste(" of", .rows_words(n_missing))
	     	advice <- function(pool) if (isTRUE(evidence$digit_levels)) .digits_advice else paste("group_category() can pool", pool)
	     	if (isTRUE(evidence$rare_levels == evidence$levels)) {
	     		return(paste0("all of them are rare (", .each_rare(n_missing), "): ", advice("the smallest")))
	     	}
	     	one <- evidence$rare_levels == 1L
	     	paste0(.count(evidence$rare_levels), " of them ", if (one) "is" else "are", " rare (",
	     	       if (one) paste0("under ", .pct(.agent_thresholds$rare_level), of) else .each_rare(n_missing), ") and ",
	     	       if (one) "holds " else "hold ", .pct(evidence$rare_share), of, ": ", advice(if (one) "it" else "them"))
	     }))
)

#' Drop the findings that another one repeats
#' @param findings the findings of all rules, with their rank scores.
#' @param ctx the report's context, for \code{only_when}.
#' @return a list with \code{findings}, those left, and \code{rows}, their rows in the argument. A covering finding without
#' a call takes that of the one it covers.
#' @noRd
.drop_repeats <- function(findings, ctx) {
	columns <- findings$columns
	evidence <- findings$evidence
	call <- findings$call
	statement <- findings$statement
	score <- findings$score
	gone <- logical(nrow(findings))
	for (repeats in .agent_repeats) {
		for (i in which(findings$rule == repeats$covering & !gone)) {
			named <- columns[[i]]
			if (repeats$same == "among") named <- named[!is.na(vapply(named, .named_at, 0L, statement[i]))]
			for (j in which(findings$rule %in% repeats$covered & !gone)) {
				same <- switch(repeats$same, columns = setequal(columns[[j]], named), among = all(columns[[j]] %in% named), nothing = TRUE)
				if (!same) next
				if (!is.null(repeats$only_when) && !get(repeats$only_when, mode = "function")(ctx, findings$rule[j], columns[[j]])) next
				gone[j] <- TRUE
				if (isTRUE(repeats$keeps_rank)) score[i] <- max(score[i], score[j])
				adds <- setdiff(intersect(repeats$adds, names(evidence[[j]])), names(evidence[[i]]))
				## Numbers of one of several columns would not say whose they are
				if (length(columns[[i]]) == length(columns[[j]])) evidence[[i]][adds] <- evidence[[j]][adds]
				if (is.na(call[i])) call[i] <- call[j]
				says <- repeats$says[[findings$rule[j]]]
				words <- if (!is.null(says)) says(evidence[[j]])
				if (!is.null(words)) statement[i] <- paste0(sub("[.]$", "", statement[i]), "; ", words, ".")
			}
		}
	}
	findings <- copy(findings)
	set(findings, j = "evidence", value = list(evidence))
	set(findings, j = "call", value = call)
	set(findings, j = "statement", value = statement)
	set(findings, j = "score", value = score)
	list(findings = findings[!gone], rows = which(!gone))
}

#' Skip sections
#'
#' Skip sections whatever the plan says, such as the predict and response sections for a response without values.
#' @param status output of \code{.agent_section_status}.
#' @param sections the sections to skip.
#' @param reason why.
#' @return \code{status}, without \code{sections} in \code{run} and with them in \code{skipped}, in section order.
#' @noRd
.skip_sections <- function(status, sections, reason) {
	status$run <- setdiff(status$run, sections)
	skipped <- status$skipped[!(status$skipped$section %in% sections)]
	skipped <- rbind(skipped, data.table(section = sections, reason = rep(reason, length(sections))))
	status$skipped <- skipped[order(match(skipped$section, .agent_sections))]
	status
}

#' Cap a rule's findings
#'
#' A rule with more findings than \code{.agent_thresholds$per_rule} keeps that many, by score and then place, and sums up the
#' rest in one finding with the lowest kept score.
#' @param f the rule's findings.
#' @param rule the rule (see \code{.agent_rules}): its \code{summary} phrase describes the rest.
#' @param ctx the report's context.
#' @param more a list of the columns of what else the rule found, for which it made no findings, as none is among the first
#' (see \code{.correlation_rule}).
#' @return the findings, with a logical column \code{summary} and an integer column \code{place}, which orders findings
#' with the same score: the position of their first column, 0 without one, and after all columns for one that is not in the
#' data. A rule with \code{in_order} has its findings in their order, so they share out their places in that order.
#' @noRd
.cap_rule <- function(f, rule, ctx, more = list()) {
	f$summary <- rep(FALSE, nrow(f))
	f$place <- vapply(f$columns, function(cols) if (length(cols)) match(cols[1L], names(ctx$dt)) else 0L, 0L)
	f$place[is.na(f$place)] <- ncol(ctx$dt) + 1L
	if (isTRUE(rule$in_order)) f$place <- sort(f$place)
	keep <- .agent_thresholds$per_rule
	if (nrow(f) + length(more) <= keep) return(f)
	f <- f[order(-f$score, f$place)]
	rest <- f[-seq_len(keep)]
	f <- f[seq_len(keep)]
	columns <- unique(unlist(c(rest$columns, more)))
	## The findings about the response name it beside their own column
	if (rule$section %in% c("response", "predict")) columns <- setdiff(columns, ctx$response)
	## Pairs share columns with each other and with the findings kept, so they are counted themselves
	counted <- if (isTRUE(rule$pairs)) "pair" else "column"
	k <- if (isTRUE(rule$pairs)) nrow(rest) + length(more) else length(columns)
	one <- k == 1L
	summary <- .finding(
		rule$section, f$rule[1L], 0,
		paste0(.n_of(k, paste("more", counted)), ": ", if (one && !is.null(rule$summary_one)) rule$summary_one else rule$summary,
		       "; ", .section_pointer(ctx, rule$section), " lists ", if (one) "it." else "them."),
		stats::setNames(list(k), paste0(counted, "s")), columns,
		call = if (is.null(rule$chart)) NA_character_ else .finding_call(rule$chart, ctx, columns)
	)
	## A rank score can be over 1
	summary$score <- min(f$score)
	summary$summary <- TRUE
	summary$place <- .Machine$integer.max
	rbind(f, summary)
}

#' Where the numbers of a section are
#' @param ctx the report's context.
#' @param section the section.
#' @return a call that gives them, or for a tool's output the tool to use.
#' @noRd
.section_pointer <- function(ctx, section) {
	if (isTRUE(ctx$tool)) return(paste0("profile_section with section ", deparse1(section), " and the same arguments"))
	paste0("DataExplorer::agent_section(", paste(c(ctx$data_expr, deparse1(section), ctx$call_args), collapse = ", "), ")")
}
