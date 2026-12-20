#' Default DataExplorer plotting function
#'
#' S3 method for plotting various DataExplorer objects.
#' Deprecated: the \code{plot_*} functions draw their plots themselves; this function will be removed in a future release.
#' @param plot_obj plot object
#' @param title plot title
#' @param ggtheme complete ggplot2 themes
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}
#' @param plotly if \code{TRUE}, convert ggplot to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @param \dots other arguments to be passed
#' @return invisibly return the named list of ggplot objects
#' @keywords internal
#' @details To change default font family and size, you may pass \code{base_size} and \code{base_family} to \code{ggtheme} options, e.g., \code{ggtheme = theme_gray(base_size = 15, base_family = "serif")}
#' @details \code{theme_config} argument expects all inputs to be wrapped in a list object, e.g., to change the text color: \code{theme_config = list("text" = element_text(color = "blue"))}
#' @export
#' @seealso \link{plotDataExplorer.grid} \link{plotDataExplorer.single} \link{plotDataExplorer.multiple}
#' @examples
#' library(ggplot2)
#' # Update theme of any plot objects
#' plot_missing(airquality, ggtheme = theme_light())
#' plot_missing(airquality, ggtheme = theme_minimal(base_size = 20))
#'
#' # Customized theme components
#' plot_bar(
#'   data = diamonds,
#'   theme_config = list(
#'   "plot.background" = element_rect(fill = "yellow"),
#'   "aspect.ratio" = 1
#'   )
#' )
plotDataExplorer <- function(plot_obj, title, ggtheme, theme_config, plotly = FALSE, ...) {
  .Deprecated("plot_* functions")
  UseMethod("plotDataExplorer")
}

#' Plot objects with gridExtra
#'
#' Plot multiple DataExplorer objects using grid.arrange.
#' Deprecated: this function will be removed in a future release.
#' @param plot_obj list of ggplot objects
#' @param title plot title
#' @param ggtheme complete ggplot2 themes
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}
#' @param plotly if \code{TRUE}, convert ggplot to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @param page_layout a list of page indices with associated plot indices
#' @param nrow number of rows per page
#' @param ncol number of columns per page
#' @param \dots other arguments to be passed
#' @return invisibly return the named list of ggplot objects
#' @keywords internal
#' @method plotDataExplorer grid
#' @import ggplot2
#' @import gridExtra
#' @export
#' @seealso \link{plotDataExplorer} \link{plotDataExplorer.single} \link{plotDataExplorer.multiple}
plotDataExplorer.grid <- function(plot_obj, title, ggtheme, theme_config, plotly = FALSE, page_layout, nrow, ncol, ...) {
  ## The generic has already warned when it dispatched here
  if (!exists(".Generic", inherits = FALSE)) .Deprecated("plot_* functions")
  .present_grid(plot_obj, title, ggtheme, theme_config, plotly, page_layout, nrow, ncol)
}

#' Arrange plots in a grid
#'
#' Theme each plot and arrange them on pages with \link[gridExtra]{grid.arrange} (or plotly subplots).
#' @param plot_obj list of ggplot objects.
#' @param title plot title.
#' @param ggtheme complete ggplot2 themes.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param plotly convert to interactive plotly objects?
#' @param page_layout a list of page indices with associated plot indices.
#' @param nrow number of rows per page.
#' @param ncol number of columns per page.
#' @return invisibly return the list of themed ggplot objects, or a \code{tagList} of plotly objects for plotly in knitr.
#' @noRd
#' @import ggplot2
#' @import gridExtra
.present_grid <- function(plot_obj, title, ggtheme, theme_config, plotly = FALSE, page_layout, nrow, ncol) {
  plot_list <- lapply(plot_obj, function(p) {
    p +
      eval(ggtheme) +
      do.call(theme, theme_config)
  })
  
  if (plotly) {
    .check_plotly()
    if (length(page_layout) > 1) {
      pl_list <- lapply(names(page_layout), function(pg_name) {
        index <- page_layout[[pg_name]]
        plist <- lapply(plot_list[index], function(p) suppressWarnings(plotly::ggplotly(p)))
        plotly::subplot(plist, nrows = nrow, ncols = ncol, margin = 0.05, titleY = TRUE, titleX = TRUE)
      })
    } else {
      plist <- lapply(plot_list, function(p) suppressWarnings(plotly::ggplotly(p)))
      pl_list <- list(plotly::subplot(plist, nrows = nrow, ncols = ncol, margin = 0.05, titleY = TRUE, titleX = TRUE))
    }
    if (isTRUE(getOption("knitr.in.progress"))) {
      return(do.call(htmltools::tagList, pl_list))
    }
    invisible(lapply(pl_list, print))
  } else {
    if (length(page_layout) > 1) {
      invisible(lapply(names(page_layout), function(pg_name) {
        index <- page_layout[[pg_name]]
        suppressMessages(do.call(grid.arrange, c(plot_list[index], ncol = ncol, nrow = nrow, top = title, bottom = pg_name)))
      }))
    } else {
      suppressMessages(do.call(grid.arrange, c(plot_list, ncol = ncol, nrow = nrow, top = title)))
    }
  }
  
  invisible(plot_list)
}

#' Plot single object
#'
#' Plot single DataExplorer object.
#' Deprecated: this function will be removed in a future release.
#' @param plot_obj single ggplot object
#' @param title plot title
#' @param ggtheme complete ggplot2 themes
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}
#' @param plotly if \code{TRUE}, convert ggplot to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @param \dots other arguments to be passed
#' @return invisibly return the ggplot object
#' @keywords internal
#' @method plotDataExplorer single
#' @import ggplot2
#' @export
#' @seealso \link{plotDataExplorer} \link{plotDataExplorer.grid} \link{plotDataExplorer.multiple}
plotDataExplorer.single <- function(plot_obj, title, ggtheme, theme_config, plotly = FALSE, ...) {
  ## The generic has already warned when it dispatched here
  if (!exists(".Generic", inherits = FALSE)) .Deprecated("plot_* functions")
  .present_single(plot_obj, title, ggtheme, theme_config, plotly)
}

#' Plot multiple objects
#'
#' Plot multiple DataExplorer objects with the defined layout.
#' Deprecated: this function will be removed in a future release.
#' @param plot_obj list of ggplot objects separated by page
#' @param page_layout a list of page indices with associated plot indices
#' @param facet_wrap_args a list of other arguments to \link[ggplot2]{facet_wrap}
#' @param title plot title
#' @param ggtheme complete ggplot2 themes
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}
#' @param plotly if \code{TRUE}, convert ggplot to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @param \dots other arguments to be passed
#' @return invisibly return the named list of ggplot objects
#' @keywords internal
#' @method plotDataExplorer multiple
#' @import ggplot2
#' @importFrom stats setNames
#' @export
#' @seealso \link{plotDataExplorer} \link{plotDataExplorer.grid} \link{plotDataExplorer.single}
plotDataExplorer.multiple <- function(plot_obj, title, ggtheme, theme_config, plotly = FALSE, page_layout, facet_wrap_args = list(), ...) {
  ## The generic has already warned when it dispatched here
  if (!exists(".Generic", inherits = FALSE)) .Deprecated("plot_* functions")
  .present_pages(plot_obj, page_layout, facet_wrap_args, title, ggtheme, theme_config, plotly)
}
