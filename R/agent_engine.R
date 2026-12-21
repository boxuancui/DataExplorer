#' Sections of the agent report
#'
#' The sections findings belong to, in the order ties are broken. The first eight follow the report's sections;
#' the last four are about likely targets and goals.
#' @noRd
.agent_sections <- c(
	"overview", "structure", "missing", "distribution", "categories", "correlation", "pca", "response",
	"targets", "predict", "cluster", "forecast"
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
	w$predict[c("predict", "response", "missing")] <- list(1.5, 1.3, 1.1)
	w$cluster[c("cluster", "correlation", "pca", "distribution")] <- list(1.5, 1.3, 1.3, 1.1)
	w$forecast[c("forecast", "distribution")] <- list(1.5, 1.1)
	w
})

#' Weight of a section for a goal
#' @param goal one of \code{.agent_goals}.
#' @param section one of \code{.agent_sections}.
#' @return the weight, 1 when none is set.
#' @noRd
.goal_weight <- function(goal, section) {
	w <- .agent_goal_weight[[goal]][[section]]
	if (is.null(w)) 1 else w
}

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
#' @import data.table
.finding <- function(section, rule, score, statement, evidence = list(), columns = character(), call = NA_character_) {
	if (!(length(section) == 1L && section %in% .agent_sections)) stop("`section` must be one of .agent_sections.")
	if (!(is.numeric(score) && length(score) == 1L && !is.na(score) && score >= 0 && score <= 1)) {
		stop("`score` must be a number in [0, 1].")
	}
	if (!is.list(evidence) || (length(evidence) && (is.null(names(evidence)) || any(!nzchar(names(evidence)))))) {
		stop("`evidence` must be a named list.")
	}
	data.table(
		section = section, rule = rule, score = as.numeric(score), statement = statement,
		evidence = list(evidence), columns = list(as.character(columns)), call = as.character(call)
	)
}

#' No findings
#' @return a data.table with the columns of \code{.finding} and no rows.
#' @noRd
.no_findings <- function() .finding("overview", "", 0, "")[0L]

#' Write a finding's call
#'
#' One line of R drawing the finding's chart, written against the report's data expression.
#' \code{as.data.frame(x)[cols]} selects columns: \code{x[, "a"]} drops to a vector for data frames and
#' \code{x["a"]} is a key join for data.tables.
#' @param fun name of an exported DataExplorer function.
#' @param ctx the report's context (see \code{.agent_context}): its \code{data_expr}, and \code{select}, which is
#' \code{FALSE} when the data's columns cannot be selected by name from \code{as.data.frame} (a vector or a table,
#' whose columns \code{as.data.frame} names otherwise): the call then draws the whole data.
#' @param columns columns to draw, or \code{NULL} for the whole data.
#' @param args a named list of further arguments, each deparsed.
#' @return a string.
#' @noRd
.finding_call <- function(fun, ctx, columns = NULL, args = list()) {
	data <- if (is.null(columns) || isFALSE(ctx$select)) ctx$data_expr else paste0("as.data.frame(", ctx$data_expr, ")[", deparse1(columns), "]")
	args <- vapply(names(args), function(nm) paste0(nm, " = ", deparse1(args[[nm]])), "", USE.NAMES = FALSE)
	paste0("DataExplorer::", fun, "(", paste(c(data, args), collapse = ", "), ")")
}

#' Create the report's context
#'
#' What rules read: the data, its columns, the arguments of the report and the plan, plus statistics computed
#' once however many rules ask for them.
#' @param dt input data.table, plottable (see \code{.plottable}).
#' @param meta output of \code{.col_meta(dt)}.
#' @param response name of the response column, or \code{NULL}.
#' @param goal one of \code{.agent_goals}.
#' @param values may findings quote values from the data?
#' @param data_expr the data expression calls are written against.
#' @param plan output of \code{.plan_sections}.
#' @param select can calls select columns of the data by name? See \code{.finding_call}.
#' @param goal_assumed was the goal assumed (not given)? Likely targets are looked for only when it was, and there
#' is no response.
#' @return an environment with those fields and two functions:
#' \itemize{
#'   \item{\code{memo(key, fun)}: \code{fun()}, computed once per key.}
#'   \item{\code{stats(name)}: the statistics \code{.stats_<name>} computes (intro, missing, shape, time, levels,
#'   association, missing_pattern, correlation or prcomp; association and missing_pattern use the response as
#'   target), or the reason they are skipped.}
#'   \item{\code{skip(section, reason)}: a rule's way to say its section turned out to be skipped, after the plan
#'   kept it; \code{skipped()} gives those reasons, named by section.}
#' }
#' @noRd
.agent_context <- function(dt, meta, response, goal, values, data_expr, plan, select = TRUE, goal_assumed = FALSE) {
	ctx <- new.env(parent = emptyenv())
	ctx$dt <- dt
	ctx$meta <- meta
	ctx$response <- response
	ctx$goal <- goal
	ctx$values <- values
	ctx$data_expr <- data_expr
	ctx$plan <- plan
	ctx$select <- select
	ctx$goal_assumed <- goal_assumed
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
			s <- .stats_or_skip(switch(name,
				intro = .stats_intro(dt, meta),
				missing = .stats_missing(dt, meta),
				shape = .stats_shape(dt, meta),
				time = .stats_time(dt, meta),
				levels = .stats_levels(dt, meta),
				association = .stats_association(dt, meta, response),
				missing_pattern = .stats_missing_pattern(dt, meta, response),
				## As the report's plots compute them: correlation of the numbers, pairwise complete (plot_correlation's
				## defaults for maxcat), principal components of the complete rows without the response (plot_prcomp's)
				correlation = suppressWarnings(.stats_correlation(dt, meta, "continuous", 20L, list(use = "pairwise.complete.obs"))),
				prcomp = .stats_prcomp(
					stats::na.omit(if (is.null(response)) dt else dt[, setdiff(names(dt), response), with = FALSE]),
					## variance_cap 2 keeps every component's rotation: rules choose the components they describe
					50L, list(scale. = TRUE), 2
				),
				stop("Unknown statistics: ", name)
			), name)
			if (is.null(s$skipped)) s else s$skipped
		})
	}
	ctx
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
#' @import data.table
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

#' Run the rules
#'
#' Run the rules of the sections that run, cap each rule's findings (see \code{.cap_rule}), weigh them by goal and
#' sort them. A rule with a \code{when} runs only when that function of the context gives \code{TRUE}: a section
#' none of whose rules ran is neither checked nor skipped (the goal sections of other goals).
#' @param ctx the report's context.
#' @param run sections that run.
#' @return a list with \code{findings} (sorted, without ids), \code{quiet}, the sections that ran rules and
#' found nothing, \code{skipped}, the reasons (named by section) of sections whose statistics skipped, and
#' \code{ran}, the sections that ran rules.
#' @noRd
#' @import data.table
.run_rules <- function(ctx, run) {
	found <- list()
	ran <- character()
	for (rule in .agent_rules) {
		if (!(rule$section %in% run)) next
		if (!is.null(rule$when) && !isTRUE(get(rule$when, mode = "function")(ctx))) next
		ran <- union(ran, rule$section)
		f <- .cap_rule(get(rule$fun, mode = "function")(ctx), rule, ctx)
		if (nrow(f)) found[[length(found) + 1L]] <- f
	}
	findings <- if (length(found)) rbindlist(found) else .cap_rule(.no_findings(), NULL, ctx)
	weight <- vapply(findings$section, function(s) .goal_weight(ctx$goal, s), 0, USE.NAMES = FALSE)
	findings$score <- findings$score * weight
	## Ties: section order, then the first column's position (findings without columns first, summaries last)
	position <- vapply(findings$columns, function(cols) if (length(cols)) match(cols[1L], names(ctx$dt)) else 0L, 0L)
	position[findings$summary] <- .Machine$integer.max
	findings <- findings[order(-findings$score, match(findings$section, .agent_sections), position)]
	findings$summary <- NULL
	skipped <- ctx$skipped()
	quiet <- intersect(.agent_sections, setdiff(ran, c(findings$section, names(skipped))))
	list(findings = findings, quiet = quiet, skipped = skipped, ran = intersect(.agent_sections, ran))
}

#' Skip sections
#'
#' Skip sections whatever the plan says, such as the predict and response sections for a response without values.
#' @param status output of \code{.agent_section_status}.
#' @param sections the sections to skip.
#' @param reason why.
#' @return \code{status}, without \code{sections} in \code{run} and with them in \code{skipped}, in section order.
#' @noRd
#' @import data.table
.skip_sections <- function(status, sections, reason) {
	status$run <- setdiff(status$run, sections)
	skipped <- status$skipped[!(status$skipped$section %in% sections)]
	skipped <- rbind(skipped, data.table(section = sections, reason = rep(reason, length(sections))))
	status$skipped <- skipped[order(match(skipped$section, .agent_sections))]
	status
}

#' Cap a rule's findings
#'
#' A rule with more findings than \code{.agent_thresholds$per_rule} keeps that many, by score and then column
#' position, and sums up the rest in one finding with the lowest kept score.
#' @param f the rule's findings.
#' @param rule the rule (see \code{.agent_rules}): its \code{summary} phrase describes the rest.
#' @param ctx the report's context.
#' @return the findings, with a logical column \code{summary}.
#' @noRd
#' @import data.table
.cap_rule <- function(f, rule, ctx) {
	f$summary <- rep(FALSE, nrow(f))
	keep <- .agent_thresholds$per_rule
	if (nrow(f) <= keep) return(f)
	position <- vapply(f$columns, function(cols) if (length(cols)) match(cols[1L], names(ctx$dt)) else 0L, 0L)
	f <- f[order(-f$score, position)]
	rest <- f[-seq_len(keep)]
	f <- f[seq_len(keep)]
	columns <- unlist(rest$columns)
	summary <- .finding(
		rule$section, rule$id, min(f$score),
		paste0(.count(length(columns)), " more columns: ", rule$summary, "; agent_section(report, \"", rule$section,
		       "\") lists them."),
		list(columns = length(columns)), columns
	)
	summary$summary <- TRUE
	rbind(f, summary)
}

#' Format a count
#' @param n a number.
#' @return the number in full, without big marks.
#' @noRd
.count <- function(n) format(n, scientific = FALSE, trim = TRUE)

#' Format a share as a percentage
#' @param x a share in [0, 1].
#' @return e.g. "33.3\%".
#' @noRd
.pct <- function(x) paste0(signif(100 * x, 3), "%")

#' List column names
#' @param x column names.
#' @param max how many to name; the rest are counted.
#' @return e.g. "a, b, c, d, e and 3 more".
#' @noRd
.name_list <- function(x, max = .agent_thresholds$per_rule) {
	if (length(x) <= max) return(paste(x, collapse = ", "))
	paste0(paste(x[seq_len(max)], collapse = ", "), " and ", .count(length(x) - max), " more")
}

#' Format evidence
#'
#' Integers are given in full; other numbers are rounded to 3 significant digits, so the text is stable across
#' platforms. A vector is joined by commas.
#' @param evidence a named list.
#' @return a string, e.g. "rows=153; share=0.333".
#' @noRd
.format_evidence <- function(evidence) {
	value <- function(x) {
		if (is.double(x)) x <- signif(x, 3)
		if (is.numeric(x)) x <- format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
		paste(as.character(x), collapse = ", ")
	}
	paste(paste0(names(evidence), "=", vapply(evidence, value, "", USE.NAMES = FALSE)), collapse = "; ")
}
