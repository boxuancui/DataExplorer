#' Configure report template
#'
#' This function configures the content of the to-be-generated data profiling report.
#' @param add_introduce add \link{introduce}? Default is \code{TRUE}.
#' @param add_plot_intro add \link{plot_intro}? Default is \code{TRUE}.
#' @param add_plot_str add \link{plot_str}? Default is \code{TRUE}.
#' @param add_plot_missing add \link{plot_missing}? Default is \code{TRUE}.
#' @param add_plot_histogram add \link{plot_histogram}? Default is \code{TRUE}.
#' @param add_plot_density add \link{plot_density}? Default is \code{FALSE}.
#' @param add_plot_qq add \link{plot_qq}? Default is \code{TRUE}.
#' @param add_plot_bar add \link{plot_bar}? Default is \code{TRUE}.
#' @param add_plot_correlation add \link{plot_correlation}? Default is \code{TRUE}.
#' @param add_plot_prcomp add \link{plot_prcomp}? Default is \code{TRUE}.
#' @param add_plot_boxplot add \link{plot_boxplot}? Default is \code{TRUE}.
#' @param add_plot_scatterplot add \link{plot_scatterplot}? Default is \code{TRUE}.
#' @param introduce_args arguments to be passed to \link{introduce}. Default is \code{list()}.
#' @param plot_intro_args arguments to be passed to \link{plot_intro}. Default is \code{list()}.
#' @param plot_str_args arguments to be passed to \link{plot_str}. Default is \code{list(type = "diagonal", fontSize = 35, width = 1000, margin = list(left = 350, right = 250))}.
#' @param plot_missing_args arguments to be passed to \link{plot_missing}. Default is \code{list()}.
#' @param plot_histogram_args arguments to be passed to \link{plot_histogram}. Default is \code{list()}.
#' @param plot_density_args arguments to be passed to \link{plot_density}. Default is \code{list()}.
#' @param plot_qq_args arguments to be passed to \link{plot_qq}. Default is \code{list(sampled_rows = 1000L)}.
#' @param plot_bar_args arguments to be passed to \link{plot_bar}. Default is \code{list()}.
#' @param plot_correlation_args arguments to be passed to \link{plot_correlation}. Default is \code{list("cor_args" = list("use" = "pairwise.complete.obs"))}.
#' @param plot_prcomp_args arguments to be passed to \link{plot_prcomp}. Default is \code{list()}.
#' @param plot_boxplot_args arguments to be passed to \link{plot_boxplot}. Default is \code{list()}.
#' @param plot_scatterplot_args arguments to be passed to \link{plot_scatterplot}. Default is \code{list(sampled_rows = 1000L)}.
#' @param global_ggtheme global setting for \link[ggplot2]{theme}. Default is \code{quote(theme_gray())}.
#' @param global_theme_config global setting for \link[ggplot2]{theme}. Default is \code{list()}.
#' @keywords configure_report
#' @details Arguments given in \code{*_args} are added to that function's defaults, replacing defaults of the same name:
#' \code{plot_str_args = list(fontSize = 20)} keeps \code{type = "diagonal"}. Nested lists, such as \code{cor_args} in
#' \code{plot_correlation_args} and \code{margin} in \code{plot_str_args}, are merged the same way:
#' \code{plot_str_args = list(margin = list(left = 100))} keeps \code{right = 250}. To drop a default, set it to \code{NULL}.
#' @note Individual settings will overwrite global settings. For example: if \code{plot_intro_args} has \code{ggtheme} set to \code{theme_light()} while \code{global_ggtheme} is set to \code{theme_gray()}, \code{theme_light()} will be used.
#' @note When setting global themes using \code{global_ggtheme}, please pass an unevaluated call to the theme function, e.g., \code{quote(theme_light())}.
#' @return A named list with the arguments of each function to include in the report, for the \code{config} argument of \link{create_report}.
#' @export
#' @seealso \link{create_report}
#' @examples
#' ## Get default configuration
#' configure_report()
#' 
#' ## Set global theme
#' configure_report(global_ggtheme = quote(theme_light(base_size = 20L)))

configure_report <- function(
  add_introduce = TRUE,
  add_plot_intro = TRUE,
  add_plot_str = TRUE,
  add_plot_missing = TRUE,
  add_plot_histogram = TRUE,
  add_plot_density = FALSE,
  add_plot_qq = TRUE, 
  add_plot_bar = TRUE,
  add_plot_correlation = TRUE,
  add_plot_prcomp = TRUE,
  add_plot_boxplot = TRUE,
  add_plot_scatterplot = TRUE,
  introduce_args = list(),
  plot_intro_args = list(),
  plot_str_args = list(type = "diagonal", fontSize = 35, width = 1000, margin = list(left = 350, right = 250)),
  plot_missing_args = list(),
  plot_histogram_args = list(),
  plot_density_args = list(),
  plot_qq_args = list(sampled_rows = 1000L),
  plot_bar_args = list(),
  plot_correlation_args = list("cor_args" = list("use" = "pairwise.complete.obs")),
  plot_prcomp_args = list(),
  plot_boxplot_args = list(),
  plot_scatterplot_args = list(sampled_rows = 1000L),
  global_ggtheme = quote(theme_gray()),
  global_theme_config = list()
) {
  ## Arguments as evaluated where the function was called, and their defaults
  defaults <- formals(sys.function())
  args <- mget(names(defaults), envir = environment())
  sections <- sub("add_", "", grep("^add_", names(defaults), value = TRUE), fixed = TRUE)
  ## Sections without a ggplot2 theme
  no_theme <- c("introduce", "plot_str")
  config <- lapply(setNames(nm = sections), function(section) {
    if (!isTRUE(as.logical(args[[paste0("add_", section)]]))) return(NULL)
    key <- paste0(section, "_args")
    values <- args[[key]]
    ## Given arguments are added to the defaults (#224)
    values <- utils::modifyList(eval(defaults[[key]]), if (is.null(values)) list() else values)
    if (section %in% no_theme) return(values)
    ## Each section's own theme settings win over the global ones
    theme <- list(
      ggtheme = if ("ggtheme" %in% names(values)) values[["ggtheme"]] else global_ggtheme,
      theme_config = if ("theme_config" %in% names(values)) values[["theme_config"]] else global_theme_config
    )
    c(theme, values[setdiff(names(values), names(theme))])
  })
  Filter(Negate(is.null), config)
}
