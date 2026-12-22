#' Visualize data structure
#'
#' Visualize data structures in D3 network graph
#' @param data input data
#' @param type type of network diagram. Defaults to \link[networkD3]{diagonalNetwork}.
#' @param max_level integer threshold of nested level to be visualized. Minimum 1 nested level and defaults to all.
#' @param print_network logical indicating if network graph should be plotted. Defaults to \code{TRUE}.
#' @param \dots other arguments to be passed to plotting functions. See \link[networkD3]{diagonalNetwork} and \link[networkD3]{radialNetwork}.
#' @keywords plot_str
#' @return input data structure in nested list. Could be transformed to json format with most JSON packages.
#' @import data.table
#' @importFrom networkD3 diagonalNetwork radialNetwork
#' @importFrom utils capture.output str
#' @export
#' @seealso \link[utils]{str}
#' @examples
#' ## Visualize structure of iris dataset
#' plot_str(iris)
#'
#' ## Visualize object with radial network
#' plot_str(rep(list(rep(list(mtcars), 6)), 4), type = "r")
#'
#' ## Generate complicated data object
#' obj <- list(
#'   "a" = list(iris, airquality, list(mtcars = mtcars, USArrests = USArrests)),
#'   "b" = list(list(ts(1:10, frequency = 4))),
#'   "c" = lm(rnorm(5) ~ seq(5)),
#'   "d" = lapply(1:5, function(x) return(as.function(function(y) y + 1)))
#' )
#' ## Visualize data object with diagnal network
#' plot_str(obj, type = "d")
#' ## Visualize only top 2 nested levels
#' plot_str(obj, type = "d", max_level = 2)

plot_str <- function(data, type = c("diagonal", "radial"), max_level = NULL, print_network = TRUE, ...) {
  .check_not_null(data)
  ## Declare variable first to pass R CMD check
  i <- idx <- parent <- NULL
  ## Capture str output, with the characters the parser splits on hidden in names (#230)
  str_output_raw <- capture.output(str(.hide_name_chars(data), vec.len = 0, give.attr = FALSE, give.length = FALSE, list.len = 2e9L))
  str_output <- unlist(lapply(str_output_raw, function(x) {gsub("\ \\.{2}\\@", "\\$\\@", x)}))
  n <- length(str_output)
  ## Split to calculate nested levels
  base_split <- tstrsplit(str_output[2:n], "\\$")
  nest_level <- (nchar(base_split[[1]]) - nchar(gsub("\ \\.{2}", "", base_split[[1]]))) / 3 + 1
  ## Detect S4 objects
  diff_nl <- diff(nest_level)
  s4_start_index <- which(diff_nl > 1L) + 1L
  if (length(s4_start_index) > 0) {
    s4_end_index <- which(diff_nl == -2L)
    s4_index_range <- unique(unlist(lapply(
      s4_start_index,
      function (i) {seq.int(i, s4_end_index[which.min(abs(s4_end_index - i))])}
    )))
    nest_level[s4_index_range] <- nest_level[s4_index_range] - 1L
  }
  ## Handle max_level if exists
  if (is.null(max_level)) {
    max_level <- max(nest_level)
  } else if (max_level <= 0 | max_level > max(nest_level)) {
    stop(paste0("max_level should be between 1 and ", max(nest_level)))
  } else {
    max_level <- max_level
  }
  ## Split to retrieve level components: the name runs to the first colon (names have theirs hidden), and the
  ## type from there to str's next separator; a value may hold "$" and ":" too (#230)
  component <- sub("^[^$]*\\$", "", str_output[2:n])
  name_end <- regexpr(":", component, fixed = TRUE)
  comp_name <- substr(component, 1L, name_end - 1L)
  comp_type <- .str_type(substring(component, name_end + 1L))
  ## Make sure the root of each component has a unique name, with the hidden characters back in it
  comp_root <- gsub(" ", "", comp_name)
  comp_root[which(comp_root == "")] <- make.names(comp_root[which(comp_root == "")], unique = TRUE)
  for (ch in names(.name_placeholders)) comp_root <- gsub(.name_placeholders[[ch]], ch, comp_root, fixed = TRUE)
  comp_root <- make.unique(comp_root)
  ## Combine component name with type
  comp_output <- paste0(comp_root, " (", trimws(gsub("NULL|\\.{3}|\\.{2}", "", comp_type)), ")")
  ## Transform data to table format
  ## Reference: http://stackoverflow.com/q/41157332/2158269
  str_dt <- data.table(idx = seq_along(nest_level), nest_level, parent = comp_output)[nest_level <= max_level]
  str_dt <- str_dt[str_dt[, list(i = idx, nest_level = nest_level - 1, child = parent)], on = list(nest_level, idx < i), mult = "last"]
  drop_columns(str_dt[is.na(parent), parent := paste0("root (", str_output[1], ")")], c("idx", "nest_level"))
  ## Create recursive function to transform the table to nested list
  ## Reference: http://stackoverflow.com/a/23839564/2158269
  str_to_list <- function(str_dt, root_name = as.character(str_dt[["parent"]][1])) {
    str_list <- list(name = root_name)
    children <- str_dt[parent == root_name][["child"]]
    if (length(children) > 0) {
      str_list[["children"]] <- lapply(children, str_to_list, str_dt = str_dt)
    }
    str_list
  }
  ## Transform table to list
  str_list <- str_to_list(str_dt)
  ## Plot if print_network is TRUE
  if (print_network) {
    type <- match.arg(type)
    if (type == "diagonal") print(diagonalNetwork(str_list, ...))
    if (type == "radial") print(radialNetwork(str_list, ...))
  }
  ## Set return object in invisible mode
  invisible(str_list)
}

#' Type text of a str line
#'
#' The text after a component's name up to str's next separator, a colon (as in \code{Factor w/ 2 levels "a","b":}
#' or \code{'data.frame':}). Colons inside quoted values or square brackets are not separators (#230).
#' @param x text after the name's colon.
#' @return the type text.
#' @noRd
.str_type <- function(x) {
	masked <- x
	inside <- gregexpr('"[^"]*"|\\[[^]]*\\]', masked)
	regmatches(masked, inside) <- lapply(regmatches(masked, inside), function(s) strrep("_", nchar(s)))
	end <- regexpr(":", masked, fixed = TRUE)
	ifelse(end > 0L, substr(x, 1L, end - 1L), x)
}

## Stand-ins for the characters the plot_str parser splits on, while names pass through str: control characters,
## which str prints as they are in every locale and which names do not contain. str puts a name after "$ ", pads it
## with spaces and ends it with ":" (#230).
.name_placeholders <- c(":" = "\001", "$" = "\002", " " = "\003")

#' Hide parser characters in names
#'
#' Replace ":", "$" and spaces in the names of a list, and of the lists nested in it, with
#' \code{.name_placeholders}, so the parser in plot_str splits a str line only where str does (#230). Lists are
#' read without their class, so no method (such as POSIXlt's \code{[[}) runs; a list is returned as it is unless a
#' name changed. Columns with value labels are given as their plain values (see \code{.plain_values}), and names and
#' levels of factors as valid UTF-8 (see \code{.valid_text}).
#' @param x any object.
#' @return \code{x}, with those characters in its names replaced.
#' @noRd
.hide_name_chars <- function(x) {
	if (!is.list(x) || isS4(x)) return(x)
	y <- unclass(x)
	changed <- FALSE
	for (i in seq_along(y)) {
		el <- y[[i]]
		## str would print the values and value labels of such a column (#313), and it prints a level of a factor (#307)
		plain <- .plain_values(el)
		if (is.factor(plain)) plain <- .valid_text(plain)
		if (!identical(class(plain), class(el)) || !identical(levels(plain), levels(el))) {
			y[[i]] <- plain
			changed <- TRUE
		}
		if (is.list(el) && !isS4(el)) {
			hidden <- .hide_name_chars(el)
			if (!identical(hidden, el)) {
				y[i] <- list(hidden)
				changed <- TRUE
			}
		}
	}
	nm <- names(y)
	if (length(nm) && !all(.is_valid_text(nm))) {
		nm <- .valid_text(nm)
		names(y) <- nm
		changed <- TRUE
	}
	if (any(grepl("[:$ ]", nm))) {
		for (ch in names(.name_placeholders)) nm <- gsub(ch, .name_placeholders[[ch]], nm, fixed = TRUE)
		names(y) <- nm
		changed <- TRUE
	}
	if (!changed) return(x)
	oldClass(y) <- oldClass(x)
	y
}
