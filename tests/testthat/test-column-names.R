## Plots must not depend on what a column is called (#304): each chart of a renamed column is compared with the
## chart of the same data under its neutral name.
name_data <- function() {
	data.table(
		a = c(2.5, -1, 0.3, 4, 1.2, -0.7, 3.1, 0.9, 2.2, -2, 1.7, 0.1),
		b = c(1, 5, 2, 8, 3, 9, 4, 7, 6, 12, 10, 11),
		k = rep(c("A", "B", "C", "D"), 3),
		j = rep(c("p", "q", "r"), each = 4),
		grp = rep(c("u", "v"), 6),
		num = c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8),
		day = as.Date("2025-01-01") + c(0, 40, 80, 120, 160, 200, 10, 50, 90, 130, 170, 210)
	)
}

## What a reader sees: the marks of every layer, the facet strips and the axis, legend and category labels.
## Marks are sorted, since row order is not part of a chart.
chart <- function(plot) {
	built <- ggplot2::ggplot_build(plot)
	marks <- lapply(built$data, function(layer) {
		layer <- layer[intersect(c("x", "y", "ymin", "ymax", "middle", "PANEL", "fill", "colour", "label"), names(layer))]
		layer <- lapply(layer, function(v) if (is.numeric(v)) round(as.numeric(v), 6) else as.character(v))
		lapply(layer, `[`, do.call(order, unname(layer)))
	})
	strips <- built$layout$layout
	strips <- strips[setdiff(names(strips), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))]
	labels <- ggplot2::get_labs(plot)
	list(
		marks = marks,
		strips = lapply(unname(as.list(strips)), as.character),
		categories = lapply(built$layout$panel_params, function(p) list(p$x$get_labels(), p$y$get_labels())),
		titles = labels[intersect(c("x", "y", "fill", "colour"), names(labels))]
	)
}

## plot_qq() cannot fit a line to a group of one, which these small data have
quiet_small_groups <- function(expr) {
	withCallingHandlers(expr, warning = function(w) {
		if (grepl("Groups with fewer than two data points", conditionMessage(w))) invokeRestart("muffleWarning")
	})
}

## The charts of `plot_fun` on `data`, given the column names by their neutral ones
draw <- function(plot_fun, data, arg) {
	set.seed(1)
	quiet_small_groups(lapply(plot_fun(data, arg), chart))
}

## A chart as it should read when the columns `old` are called `new`
renamed_chart <- function(x, old, new) {
	if (is.list(x)) return(lapply(x, renamed_chart, old, new))
	if (!is.character(x)) return(x)
	out <- x
	for (i in seq_along(old)) {
		## plot_bar() title-cases the `with` name on its axis
		out[x == tools::toTitleCase(old[i])] <- tools::toTitleCase(new[i])
	}
	for (i in seq_along(old)) {
		out[x == old[i]] <- new[i]
		## Correlation labels the dummy columns of a category `name_level`
		dummy <- !is.na(x) & startsWith(x, paste0(old[i], "_"))
		out[dummy] <- paste0(new[i], substring(x[dummy], nchar(old[i]) + 1L))
	}
	out
}

internal_names <- c("variable", "value", "frequency", "measure", "facet_value", "by_f", "group", "feature_names",
										"data", "sampled_rows", "x", "discrete_id", "variable.1", "PANEL", "PANEL.1")

## Every column takes every name, all columns being renamed at once, so that several clashes meet in each round
expect_same_charts <- function(plot_fun, cols, names = internal_names) {
	## Drawing on a device is not what is compared, and takes most of the time
	local_mocked_bindings(capture.output = function(...) invisible(), .package = "DataExplorer")
	data <- name_data()[, cols, with = FALSE]
	expected <- draw(plot_fun, data, setNames(as.list(cols), cols))
	for (round in seq_along(names)) {
		new <- names[(round + seq_along(cols) - 2L) %% length(names) + 1L]
		renamed <- setnames(copy(data), new)
		before <- copy(renamed)
		info <- paste(cols, "called", new, collapse = ", ")
		messages <- capture_messages(actual <- draw(plot_fun, renamed, setNames(as.list(new), cols)))
		expect_false(any(grepl("Duplicate column names", messages)), info = info)
		expect_equal(actual, renamed_chart(expected, cols, new), info = info)
		expect_identical(renamed, before, info = info)
	}
}

test_that("a `by` called `variable` or `value` gives the same scatterplot and bar chart", {
	for (name in c("variable", "value")) {
		for (fun in list(plot_scatterplot, plot_bar)) {
			cols <- if (identical(fun, plot_bar)) c("k", "j", "grp") else c("a", "b", "grp")
			data <- name_data()[, cols, with = FALSE]
			expected <- draw(function(d, a) fun(d, by = a), data, "grp")
			actual <- draw(function(d, a) fun(d, by = a), setnames(copy(data), "grp", name), name)
			expect_equal(actual, renamed_chart(expected, "grp", name), info = name)
		}
	}
})

test_that("plot_scatterplot draws the same chart whatever the columns are called", {
	skip_on_cran()
	expect_same_charts(function(d, a) plot_scatterplot(d, by = a$grp, sampled_rows = 8L), c("a", "b", "grp"))
	for (by in c("num", "day")) {
		expect_same_charts(function(d, a) plot_scatterplot(d, by = a[[by]]), c("a", "b", by))
	}
})

test_that("plot_bar draws the same chart whatever the columns are called", {
	skip_on_cran()
	expect_same_charts(function(d, a) plot_bar(d), c("k", "j", "grp"))
	expect_same_charts(function(d, a) plot_bar(d, by = a$grp), c("k", "j", "grp"))
	expect_same_charts(function(d, a) plot_bar(d, by = a$grp, by_position = "dodge", order_bar = FALSE),
										 c("k", "j", "grp"))
	expect_same_charts(function(d, a) plot_bar(d, by = a$day), c("k", "j", "day"))
	expect_same_charts(function(d, a) plot_bar(d, with = a$num), c("k", "j", "num"))
	expect_same_charts(function(d, a) plot_bar(d, with = a$num, by = a$grp), c("k", "j", "num", "grp"))
})

test_that("distribution plots draw the same chart whatever the columns are called", {
	skip_on_cran()
	expect_same_charts(function(d, a) plot_boxplot(d, by = a$grp), c("a", "b", "grp"))
	expect_same_charts(function(d, a) plot_boxplot(d, by = a$num), c("a", "b", "num"))
	expect_same_charts(function(d, a) plot_histogram(d), c("a", "b", "day"))
	expect_same_charts(function(d, a) plot_histogram(d, by = a$grp), c("a", "b", "day", "grp"))
	expect_same_charts(function(d, a) plot_density(d, by = a$num), c("a", "b", "num"))
	expect_same_charts(function(d, a) plot_qq(d, sampled_rows = 8L), c("a", "b"))
	expect_same_charts(function(d, a) plot_qq(d, by = a$grp), c("a", "b", "grp"))
})

test_that("the other plots draw the same chart whatever the columns are called", {
	skip_on_cran()
	expect_same_charts(function(d, a) list(plot_correlation(d)), c("a", "b", "grp"))
	expect_same_charts(function(d, a) list(plot_missing(d)), c("a", "b", "grp"))
	expect_same_charts(function(d, a) list(plot_intro(d)), c("a", "b", "grp"))
	## plot_prcomp orders features by name, so compare what each component is made of rather than positions
	local_mocked_bindings(capture.output = function(...) invisible(), .package = "DataExplorer")
	loadings <- function(d) lapply(plot_prcomp(d)[-1L], function(p) sort(round(abs(p$data$value), 6)))
	data <- name_data()[, c("a", "b", "num", "grp"), with = FALSE]
	expected <- loadings(data)
	for (round in seq_along(internal_names)) {
		new <- internal_names[(round + 0:3 - 1L) %% length(internal_names) + 1L]
		expect_equal(loadings(setnames(copy(data), new)), expected, info = paste(new, collapse = ", "))
	}
})

test_that("geom arguments reach the column the user names, `value` and `variable` included", {
	skip_on_cran()
	data <- name_data()[, c("a", "b", "grp"), with = FALSE]
	colours <- function(d, by, column) {
		p <- plot_scatterplot(d, by = by, geom_point_args = list("mapping" = aes(color = .data[[column]])))
		ggplot2::ggplot_build(p[[1]])$data[[1]]$colour
	}
	expected <- colours(data, "grp", "grp")
	for (name in c("variable", "value")) {
		expect_identical(colours(setnames(copy(data), "grp", name), name, name), expected, info = name)
	}
	## Without a clash the melted columns keep their names
	expect_length(unique(colours(data, "grp", "variable")), 2L)
	expect_gt(length(unique(colours(data, "grp", "value"))), 12L)
})

test_that("data with both `variable` and `value` is plotted", {
	skip_on_cran()
	data <- name_data()[, c("a", "b", "k", "grp"), with = FALSE]
	named <- setnames(copy(data), c("k", "grp"), c("variable", "value"))
	bar <- plot_bar(named, by = "value")[[1]]
	expect_identical(chart(bar)$marks, chart(plot_bar(data, by = "grp")[[1]])$marks)
	named <- setnames(copy(data), c("a", "grp"), c("value", "variable"))
	scatter <- suppressMessages(plot_scatterplot(named, by = "variable"))[[1]]
	expect_identical(chart(scatter)$strips, list(c("value", "b")))
})

test_that("create_report() runs with a response called `variable` or `value`", {
	skip_on_cran()
	skip_if_not_installed("rmarkdown")
	skip_if_not(rmarkdown::pandoc_available())
	for (name in c("variable", "value")) {
		data <- setnames(name_data()[, c("a", "b", "k", "grp"), with = FALSE], "grp", name)
		out <- withr::local_tempdir()
		messages <- capture_messages(suppressWarnings(
			create_report(data, y = name, output_dir = out, quiet = TRUE)
		))
		expect_false(any(grepl("Duplicate column names", messages)), info = name)
		expect_true(file.exists(file.path(out, "report.html")), info = name)
	}
})

test_that("the scatterplot's y title is left to the mapping unless a column had to be renamed", {
	p <- plot_scatterplot(name_data()[, c("a", "b", "grp"), with = FALSE], by = "grp")[[1]]
	expect_null(p$labels$y)
	expect_identical(ggplot2::get_labs(p + aes(y = log(value)))$y, "log(value)")
	renamed <- setnames(name_data()[, c("a", "b", "grp"), with = FALSE], "grp", "value")
	expect_identical(ggplot2::get_labs(plot_scatterplot(renamed, by = "value")[[1]])$y, "value")
})
