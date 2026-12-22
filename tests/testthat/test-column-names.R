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

## Draw `plot_fun` on the data with column `old` called `new`, and compare it with the chart under the old name
expect_same_chart <- function(plot_fun, cols, old, new) {
	data <- name_data()[, cols, with = FALSE]
	renamed <- setnames(copy(data), old, new)
	before <- copy(renamed)
	arg <- setNames(as.list(cols), cols)
	draw <- function(d, a) {
		set.seed(1)
		suppressWarnings(plot_fun(d, a))
	}
	expected <- lapply(draw(data, arg), chart)
	arg[[old]] <- new
	messages <- capture_messages(actual <- lapply(draw(renamed, arg), chart))
	expect_false(any(grepl("Duplicate column names", messages)), info = new)
	## The user's own name is the only difference a reader may see
	rename <- function(x) {
		if (is.list(x)) return(lapply(x, rename))
		if (is.character(x)) {
			## plot_bar() title-cases the `with` name on its axis
			titled <- x == tools::toTitleCase(old) & x != old
			x[x == old] <- new
			x[titled] <- tools::toTitleCase(new)
			## Correlation labels the dummy columns of a category `name_level`
			x <- sub(paste0("^", old, "_"), paste0(new, "_"), x)
		}
		x
	}
	expect_equal(actual, rename(expected), info = paste(old, "called", new))
	expect_identical(renamed, before, info = new)
}

internal_names <- c("variable", "value", "frequency", "measure", "facet_value", "by_f", "group", "feature_names",
										"data", "sampled_rows", "x", "discrete_id", "variable.1")

expect_same_charts <- function(plot_fun, cols, old, new = internal_names) {
	for (name in new) expect_same_chart(plot_fun, cols, old, name)
}

test_that("plot_scatterplot draws the same chart whatever the columns are called", {
	for (by in c("grp", "num", "day")) {
		expect_same_charts(function(d, a) plot_scatterplot(d, by = a[[by]]), c("a", "b", by), by)
	}
	expect_same_charts(function(d, a) plot_scatterplot(d, by = a$grp, sampled_rows = 8L), c("a", "b", "grp"), "grp")
	expect_same_charts(function(d, a) plot_scatterplot(d, by = a$grp, sampled_rows = 8L), c("a", "b", "grp"), "a")
})

test_that("plot_bar draws the same chart whatever the columns are called", {
	expect_same_charts(function(d, a) plot_bar(d), c("k", "j", "grp"), "k")
	expect_same_charts(function(d, a) plot_bar(d, by = a$grp), c("k", "j", "grp"), "grp")
	expect_same_charts(function(d, a) plot_bar(d, by = a$grp), c("k", "j", "grp"), "k")
	expect_same_charts(function(d, a) plot_bar(d, by = a$grp, by_position = "dodge", order_bar = FALSE),
										 c("k", "j", "grp"), "grp")
	expect_same_charts(function(d, a) plot_bar(d, by = a$day), c("k", "j", "day"), "day")
	expect_same_charts(function(d, a) plot_bar(d, with = a$num), c("k", "j", "num"), "num")
	expect_same_charts(function(d, a) plot_bar(d, with = a$num), c("k", "j", "num"), "k")
	expect_same_charts(function(d, a) plot_bar(d, with = a$num, by = a$grp), c("k", "j", "num", "grp"), "grp")
	expect_same_charts(function(d, a) plot_bar(d, with = a$num, by = a$grp), c("k", "j", "num", "grp"), "j")
})

test_that("distribution plots draw the same chart whatever the columns are called", {
	expect_same_charts(function(d, a) plot_boxplot(d, by = a$grp), c("a", "b", "grp"), "grp")
	expect_same_charts(function(d, a) plot_boxplot(d, by = a$grp), c("a", "b", "grp"), "a")
	expect_same_charts(function(d, a) plot_boxplot(d, by = a$num), c("a", "b", "num"), "num")
	expect_same_charts(function(d, a) plot_histogram(d), c("a", "b", "day"), "a")
	expect_same_charts(function(d, a) plot_histogram(d, by = a$grp), c("a", "b", "day", "grp"), "a")
	expect_same_charts(function(d, a) plot_histogram(d, by = a$grp), c("a", "b", "day", "grp"), "day")
	expect_same_charts(function(d, a) plot_density(d, by = a$num), c("a", "b", "num"), "a")
	expect_same_charts(function(d, a) plot_qq(d, sampled_rows = 8L), c("a", "b"), "a")
	expect_same_charts(function(d, a) plot_qq(d, by = a$grp), c("a", "b", "grp"), "a")
	expect_same_charts(function(d, a) plot_qq(d, by = a$grp), c("a", "b", "grp"), "grp")
})

test_that("the other plots draw the same chart whatever the columns are called", {
	expect_same_charts(function(d, a) list(plot_correlation(d)), c("a", "b", "grp"), "grp")
	expect_same_charts(function(d, a) list(plot_missing(d)), c("a", "b", "grp"), "a")
	expect_same_charts(function(d, a) list(plot_intro(d)), c("a", "b", "grp"), "a")
	## plot_prcomp orders features by name, so compare what each component is made of rather than positions
	loadings <- function(d) lapply(plot_prcomp(d)[-1L], function(p) sort(round(abs(p$data$value), 6)))
	data <- name_data()[, c("a", "b", "num", "grp"), with = FALSE]
	for (name in internal_names) {
		expect_equal(loadings(setnames(copy(data), "grp", name)), loadings(data), info = name)
	}
})

test_that("geom arguments reach the column the user names, `value` and `variable` included", {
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
	data <- name_data()[, c("a", "b", "k", "grp"), with = FALSE]
	named <- setnames(copy(data), c("k", "grp"), c("variable", "value"))
	bar <- plot_bar(named, by = "value")[[1]]
	expect_identical(chart(bar)$marks, chart(plot_bar(data, by = "grp")[[1]])$marks)
	named <- setnames(copy(data), c("a", "grp"), c("value", "variable"))
	scatter <- suppressMessages(plot_scatterplot(named, by = "variable"))[[1]]
	expect_identical(chart(scatter)$strips, list(c("value", "b")))
})

test_that("create_report() runs with a response called `variable` or `value`", {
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
