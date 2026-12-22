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

#' Were columns given with names that are not valid UTF-8?
#'
#' The report's names (see \code{.valid_names}) are then not those of the data, so its calls select by position (#307).
#' @param ctx the report's context.
#' @param columns names of columns in the report.
#' @return \code{TRUE} when one of them has another name in the data.
#' @noRd
.renamed <- function(ctx, columns) {
	given <- attr(ctx$dt, "given_names", exact = TRUE)
	!is.null(given) && isTRUE(any(given[match(columns, names(ctx$dt))] != columns))
}

#' Write a selection of columns
#' @param ctx the report's context.
#' @param columns the columns.
#' @return e.g. \code{as.data.frame(x)["a"]}.
#' @noRd
.select_expr <- function(ctx, columns) {
	index <- if (.renamed(ctx, columns)) as.numeric(match(columns, names(ctx$dt))) else columns
	paste0("as.data.frame(", ctx$data_expr, ")[", deparse1(index), "]")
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

#' Write a column's name as a variable in a call
#' @param name the name.
#' @return the name, in backticks when it needs them, or \code{NA} when R cannot read it back: no \code{\\u} escape may
#' stand between backticks.
#' @noRd
.name_expr <- function(name) {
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
			paste0("as.data.frame(", expr, ")[-", match(drop, names(ctx$dt)), "]")
		} else {
			paste0("as.data.frame(", expr, ")[setdiff(names(as.data.frame(", expr, ")), ", deparse1(drop), ")]")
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
		if (!is.null(args$by) && .renamed(ctx, columns)) args$by <- as.numeric(match(args$by, columns))
	}
	args <- vapply(names(args), function(nm) paste0(nm, " = ", deparse1(args[[nm]])), "", USE.NAMES = FALSE)
	call <- paste0("DataExplorer::", fun, "(", paste(c(data, args), collapse = ", "), ")")
	if (!is.null(drawn)) attr(call, "columns_drawn") <- as.integer(drawn)
	call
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
#' @param sample the rows of \code{dt} that pairwise and model statistics read (see \code{.sample_rows}), or
#' \code{NULL} for all of them.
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
.agent_context <- function(dt, meta, response, goal, values, data_expr, plan, select = TRUE, goal_assumed = FALSE,
                           sample = NULL) {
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
			sample <- ctx$sample
			s <- .stats_or_skip(switch(name,
				## Counts and per-column facts: all the data
				intro = .stats_intro(dt, meta),
				missing = .stats_missing(dt, meta),
				time = .stats_time(dt, meta),
				levels = .stats_levels(dt, meta),
				## Moments, pairs and models: the sample
				shape = .stats_shape(sample, smeta),
				association = .stats_association(sample, smeta, response),
				missing_pattern = .stats_missing_pattern(sample, smeta, response),
				## As the report's plots compute them: correlation of the numbers, pairwise complete (plot_correlation's
				## defaults for maxcat), principal components of the complete rows without the response (plot_prcomp's)
				correlation = suppressWarnings(.stats_correlation(sample, smeta, "continuous", 20L, list(use = "pairwise.complete.obs"))),
				## dummify's message about columns with too many levels is for people; the agent report prints only itself
				prcomp = suppressMessages(.stats_prcomp(
					stats::na.omit(if (is.null(response)) sample else sample[, setdiff(names(sample), response), with = FALSE]),
					## variance_cap 2 keeps every component's rotation: rules choose the components they describe
					50L, list(scale. = TRUE), 2
				)),
				stop("Unknown statistics: ", name)
			), name)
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
#' @import data.table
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
#' Run the rules of the sections that run, cap each rule's findings (see \code{.cap_rule}), weigh them by goal and
#' sort them. A rule with a \code{when} runs only when that function of the context gives \code{TRUE}: a section
#' none of whose rules ran is neither checked nor skipped (the goal sections of other goals).
#' @param ctx the report's context.
#' @param run sections that run.
#' @param partial sections of which only the rules with \code{many_levels} run (see \code{.skip_many_levels}).
#' @return a list with \code{findings} (sorted, without ids), \code{quiet}, the sections that ran rules and
#' found nothing (without the \code{partial} ones), \code{skipped}, the reasons (named by section) of sections whose
#' statistics skipped, and
#' \code{ran}, the sections that ran rules.
#' @noRd
#' @import data.table
.run_rules <- function(ctx, run, partial = character()) {
	found <- list()
	ran <- character()
	for (rule in .agent_rules) {
		if (!(rule$section %in% run || (rule$section %in% partial && isTRUE(rule$many_levels)))) next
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
	quiet <- intersect(.agent_sections, setdiff(ran, c(findings$section, names(skipped), partial)))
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
	columns <- unique(unlist(rest$columns))
	## The findings about the response name it beside their own column
	if (rule$section %in% c("response", "predict")) columns <- setdiff(columns, ctx$response)
	## Pairs share columns with each other and with the findings kept, so they are counted themselves
	counted <- if (isTRUE(rule$pairs)) "pair" else "column"
	k <- if (isTRUE(rule$pairs)) nrow(rest) else length(columns)
	one <- k == 1L
	summary <- .finding(
		rule$section, f$rule[1L], min(f$score),
		paste0(.count(k), " more ", counted, if (one) ": " else "s: ",
		       if (one && !is.null(rule$summary_one)) rule$summary_one else rule$summary, "; agent_section(report, \"",
		       rule$section, "\") lists ", if (one) "it." else "them."),
		stats::setNames(list(k), paste0(counted, "s")), columns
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

#' Write numbers in full
#' @param x numbers.
#' @param digits the significant digits, or \code{NULL} for the default.
#' @return strings without an exponent, unless a number is over 20 digits long: 160 zeros cannot be read.
#' @noRd
.in_digits <- function(x, digits = NULL) {
	format(x, digits = digits, scientific = any(is.finite(x) & abs(x) >= 1e20), trim = TRUE, drop0trailing = TRUE)
}

#' Format evidence
#'
#' Integers are given in full; other numbers are rounded to 3 significant digits, so the text is stable across
#' platforms. A vector is joined by commas: its first \code{.agent_thresholds$evidence_values} values, then how many
#' more, such as "... (290 more)". A number with an attribute \code{digits} keeps that many digits.
#' @param evidence a named list.
#' @return a string, e.g. "rows=153; share=0.333".
#' @noRd
.format_evidence <- function(evidence) {
	max_values <- .agent_thresholds$evidence_values
	value <- function(x) {
		more <- length(x) - max_values
		if (more > 0L) x <- x[seq_len(max_values)]
		digits <- attr(x, "digits")
		if (is.double(x)) x <- signif(as.numeric(x), if (is.null(digits)) 3 else digits)
		if (is.numeric(x)) x <- .in_digits(x, digits)
		x <- as.character(x)
		if (more > 0L) x <- c(x, paste0("... (", .count(more), " more)"))
		paste(x, collapse = ", ")
	}
	paste(paste0(names(evidence), "=", vapply(evidence, value, "", USE.NAMES = FALSE)), collapse = "; ")
}
