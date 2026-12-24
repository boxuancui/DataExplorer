#' Dummify discrete features to binary columns
#'
#' Data dummification is also known as one hot encoding or feature binarization. It turns each category to a distinct column with binary (numeric) values.
#' @param data input data
#' @param maxcat maximum categories allowed for each discrete feature. Default is 50.
#' @param select names of selected features to be dummified. Default is \code{NULL}.
#' @keywords dummify
#' @details Continuous features will be ignored if added in \code{select}.
#' @details \code{select} features will be ignored if categories exceed \code{maxcat}.
#' @note This is different from \link[stats]{model.matrix}, where the latter aims to create a full rank matrix for regression-like use cases. If your intention is to create a design matrix, use \link[stats]{model.matrix} instead.
#' @return dummified dataset (discrete features only) preserving original features. However, column order might be different. The output class will match the class of input data, except that a dummified vector (one column named \code{data}) is a matrix with a column per category, e.g., \code{data_a}.
#' @import data.table
#' @export
#' @examples
#' ## Dummify iris dataset
#' str(dummify(iris))
#'
#' ## Dummify diamonds dataset ignoring features with more than 5 categories
#' data("diamonds", package = "ggplot2")
#' str(dummify(diamonds, maxcat = 5))
#' str(dummify(diamonds, select = c("cut", "color")))

dummify <- function(data, maxcat = 50L, select = NULL) {
  input <- .as_dt(data)
  data <- input$dt
  select <- .given_names(data, select)
  ## Split data
  meta <- .col_meta(data)
  continuous <- .select_cols(data, meta, "continuous")
  discrete <- .select_cols(data, meta, c("discrete", "date", "datetime"))
  ## Check select in continuous features
  if (any(select %in% names(continuous))) {
    cont_ind <- which(names(continuous) %in% select)
    warning("Ignored the following continuous features in `select`:\n", paste0("\t* ", .valid_text(names(continuous)[cont_ind]), "\n"))
    ## Remove continuous names from select
    if (setequal(select, names(continuous)[cont_ind])) {
      select <- NULL
    } else {
      select <- setdiff(select, names(continuous)[cont_ind])
    }
  }
  
  if (ncol(discrete) > 0) {
    ## Count valid features
    n_cat <- .n_categories(discrete)
    ind <- n_cat[which(n_cat > maxcat)]
    if (!is.null(select)) {
      ## Remove maxcat names from select
      true_discrete_names <- setdiff(select, names(ind))
    } else {
      ## Remove maxcat names from discrete
      true_discrete_names <- setdiff(names(discrete), names(ind))
    }
    n_true_discrete <- length(true_discrete_names)
    ignored_discrete_names <- setdiff(names(discrete), true_discrete_names)
    
    if (all(ncol(discrete), length(ind), !n_true_discrete)) {
      warning("Ignored all discrete features since `maxcat` set to ", maxcat, " categories!")
      final_data <- data
    } else {
      if (n_true_discrete) {
        if (length(ind) & all(select %in% ignored_discrete_names)) {
          message(length(ind), " features with more than ", maxcat, " categories ignored!\n", paste0(.valid_text(names(ind)), ": ", as.numeric(ind), " categories\n"))
        }
        ## The dummy names are made here, not inside dcast, where a feature called `x` would be read as `x`
        ## The name and the values are read as UTF-8 each on its own (#307): one may be valid and the other not
        valid <- setNames(.valid_names(names(data)), names(data))
        dummies <- lapply(setNames(nm = true_discrete_names), function(x) {
          if (!(x %in% names(discrete))) stop("object '", x, "' not found", call. = FALSE)
          make.names(paste0(valid[[x]], "_", .valid_text(as.character(.plain_values(discrete[[x]])))))
        })
        ## Set key for discrete features, under a name that no feature and no dummy column has (#304)
        taken <- c(names(discrete), unlist(lapply(dummies, unique), use.names = FALSE))
        id <- .unused_names(taken, "discrete_id")[[1L]]
        set(discrete, j = id, value = seq_len(nrow(discrete)))
        ## Join ignored and valid discrete features based on key
        discrete_pivot <- Reduce(
          function(x, y) {merge(x, y, by = id)},
          c(
            ## Get ignored discrete features
            list(discrete[, c(id, ignored_discrete_names), with = FALSE]),
            ## Pivot valid discrete features
            lapply(true_discrete_names, function(x) {
              long <- data.table(discrete[[id]], dummies[[x]])
              setnames(long, c(id, "dummy"))
              dcast.data.table(long, paste(id, "~ dummy"), length, value.var = id)
            })
          )
        )
        drop_columns(discrete_pivot, id)
        if (ncol(continuous) == 0) {
          final_data <- discrete_pivot
        } else {
          final_data <- cbind(continuous, discrete_pivot)
        }
      }
    }
  } else {
    warning("No discrete features found! Nothing is dummified!")
    final_data <- continuous
  }
  
  ## Set data class back to original
  input$restore(final_data)
}
