#' Visualize principal component analysis
#'
#' Visualize output of \link[stats]{prcomp}.
#' @param data input data
#' @param variance_cap maximum cumulative explained variance allowed for all principal components. Default is 80\%.
#' @param maxcat maximum categories allowed for each discrete feature. The default is 50.
#' @param prcomp_args a list of other arguments to \link[stats]{prcomp}
#' @param geom_label_args a list of other arguments to \link[ggplot2]{geom_label}
#' @param title plot title starting from page 2.
#' @param ggtheme complete ggplot2 themes. The default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param nrow number of rows per page
#' @param ncol number of columns per page
#' @param parallel deprecated and ignored; plots are built serially. Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @return invisibly return the named list of ggplot objects
#' @keywords plot_prcomp
#' @details When cumulative explained variance exceeds \code{variance_cap}, remaining principal components will be ignored. Set \code{variance_cap} to 1 for all principal components.
#' @details Discrete features containing more categories than \code{maxcat} specifies will be ignored.
#' @details Date and date-time features are left out.
#' @note Discrete features will be \link{dummify}-ed first before passing to \link[stats]{prcomp}.
#' @note Missing values may create issues in \link[stats]{prcomp}. Consider \link[stats]{na.omit} your input data first.
#' @note The sign of a component says nothing. Its loading farthest from 0 is always shown as positive, so the same data in
#' another order of the rows gives the same chart; the signs of \link[stats]{prcomp} can be the opposite.
#' @note Features with zero variance are dropped.
#' @note Infinite values stop the analysis, and the error names their columns: replace them with \code{NA} first.
#' So do values from about 1e155 on, whose variance is infinite, and values under about 1e-160, whose variance is 0:
#' rescale them first.
#' @import data.table
#' @import ggplot2
#' @importFrom scales percent
#' @importFrom stats prcomp
#' @importFrom htmltools tagList
#' @export
#' @examples
#' plot_prcomp(na.omit(airquality), nrow = 2L, ncol = 2L)

plot_prcomp <- function(data,
                        variance_cap = 0.8,
                        maxcat = 50L,
                        prcomp_args = list("scale." = TRUE),
                        geom_label_args = list(),
                        title = NULL,
                        ggtheme = theme_gray(),
                        theme_config = list(), nrow = 3L, ncol = 3L,
                        parallel = FALSE, plotly = FALSE) {
  .check_parallel(parallel)
  ## Declare variable first to pass R CMD check
  pc <- pct <- cum_pct <- Feature <- value <- NULL
  ## Set data to data.table
  data <- .as_dt(data, plottable = TRUE, vector_name = "dt")$dt
  ## Analyze principal components (dates are left out there)
  stats <- .with_notes(.stats_prcomp(data, maxcat, prcomp_args, variance_cap, call = sys.call()), sys.call())
  pc_var <- stats$tables$variance
  rotation_dt <- stats$tables$rotation
  ## Components kept under variance_cap (the ones in rotation_dt)
  pc_var2 <- pc_var[pc_var$kept, !"kept"]
  ## Create explained variance plot
  varexp_plot <- ggplot(pc_var2, aes(x = reorder(pc, pct), y = pct)) +
    geom_bar(stat = "identity") +
    scale_y_continuous(labels = percent) +
    coord_flip() +
    labs(x = "Principal Components", y = "% Variance Explained")
  geom_label_args_list <- list("mapping" = aes(label = percent(cum_pct)))
  varexp_plot <- varexp_plot +
    do.call("geom_label", c(geom_label_args_list, geom_label_args))
  ## Format rotation data
  melt_rotation_dt <- melt.data.table(rotation_dt, id.vars = "Feature")
  ## Create list of ggplot objects
  pages <- .paginate(paste0("PC", seq_len(ncol(rotation_dt) - 1L)), nrow, ncol, function(features) {
    ggplot(.page_rows(melt_rotation_dt, features), aes(x = Feature, y = value)) +
      geom_bar(stat = "identity") +
      coord_flip() +
      ylab("Relative Importance")
  })
  ## Plot objects
  page_0 <- .present_single(
    plot = varexp_plot,
    title = "% Variance Explained By Principal Components\n(Note: Labels indicate cumulative % explained variance)",
    ggtheme = ggtheme,
    theme_config = theme_config,
    plotly = plotly
  )
  pc_pages <- .present_pages(
    plots = pages$plots,
    layout = pages$layout,
    title = title,
    ggtheme = ggtheme,
    theme_config = theme_config,
    plotly = plotly,
    facet_wrap_args = list(
      "facet" = ~ variable,
      "nrow" = nrow,
      "ncol" = ncol,
      "scales" = "free_x"
    )
  )
  ## In knitr, plotly objects are returned together for rendering
  if (plotly && isTRUE(getOption("knitr.in.progress"))) return(tagList(page_0, pc_pages))
  invisible(c(list("page_0" = page_0), pc_pages))
}
