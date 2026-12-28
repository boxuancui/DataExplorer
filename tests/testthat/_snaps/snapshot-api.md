# the exported API is unchanged

    Code
      for (f in fs) cat(f, " ", paste(trimws(deparse(args(get(f, ns)))), collapse = " "),
      "\n", sep = "")
    Output
      agent_baseline function (data, response, goal = c("predict", "forecast"), time = NULL, seed = 1L, max_rows = 1e+05, values = TRUE) NULL
      agent_report function (data, response = NULL, goal = NULL, values = TRUE, max_findings = 30L, max_rows = 5e+05, data_expr = NULL) NULL
      agent_section function (x, section, ..., n = Inf) NULL
      agent_skill function (dir = NULL) NULL
      agent_tools function (envir = NULL, root = getOption("DataExplorer.agent_root", getwd())) NULL
      configure_report function (add_introduce = TRUE, add_plot_intro = TRUE, add_plot_str = TRUE, add_plot_missing = TRUE, add_plot_histogram = TRUE, add_plot_density = FALSE, add_plot_qq = TRUE, add_plot_bar = TRUE, add_plot_correlation = TRUE, add_plot_prcomp = TRUE, add_plot_boxplot = TRUE, add_plot_scatterplot = TRUE, introduce_args = list(), plot_intro_args = list(), plot_str_args = list(type = "diagonal", fontSize = 35, width = 1000, margin = list(left = 350, right = 250)), plot_missing_args = list(), plot_histogram_args = list(), plot_density_args = list(), plot_qq_args = list(sampled_rows = 1000L), plot_bar_args = list(), plot_correlation_args = list(cor_args = list(use = "pairwise.complete.obs")), plot_prcomp_args = list(), plot_boxplot_args = list(), plot_scatterplot_args = list(sampled_rows = 1000L), global_ggtheme = quote(theme_gray()), global_theme_config = list()) NULL
      create_report function (data, output_format = html_document(toc = TRUE, toc_depth = 6, theme = "yeti"), output_file = "report.html", output_dir = getwd(), y = NULL, plotly = FALSE, config = configure_report(), report_title = "Data Profiling Report", ...) NULL
      drop_columns function (data, ind) NULL
      dummify function (data, maxcat = 50L, select = NULL) NULL
      group_category function (data, feature, threshold, measure, update = FALSE, category_name = "OTHER", exclude = NULL) NULL
      introduce function (data) NULL
      plotDataExplorer function (plot_obj, title, ggtheme, theme_config, plotly = FALSE, ...) NULL
      plot_bar function (data, with = NULL, by = NULL, by_position = "fill", maxcat = 50, order_bar = TRUE, binary_as_factor = TRUE, title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 3L, ncol = 3L, parallel = FALSE, plotly = FALSE) NULL
      plot_boxplot function (data, by, binary_as_factor = TRUE, geom_boxplot_args = list(), geom_jitter_args = list(), scale_y = "continuous", title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 3L, ncol = 4L, parallel = FALSE, plotly = FALSE) NULL
      plot_correlation function (data, type = c("all", "discrete", "continuous"), maxcat = 20L, cor_args = list(), geom_text_args = list(), title = NULL, ggtheme = theme_gray(), theme_config = list(legend.position = "bottom", axis.text.x = element_text(angle = 90)), plotly = FALSE) NULL
      plot_density function (data, by = NULL, binary_as_factor = TRUE, geom_density_args = list(), scale_x = "continuous", title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 4L, ncol = 4L, parallel = FALSE, plotly = FALSE) NULL
      plot_histogram function (data, by = NULL, binary_as_factor = TRUE, geom_histogram_args = list(bins = 30L), scale_x = "continuous", title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 4L, ncol = 4L, parallel = FALSE, plotly = FALSE) NULL
      plot_intro function (data, geom_label_args = list(), title = NULL, ggtheme = theme_gray(), theme_config = list(), plotly = FALSE) NULL
      plot_missing function (data, group = list(Good = 0.05, OK = 0.4, Bad = 0.8, Remove = 1), group_color = list(Good = "#1B9E77", OK = "#E6AB02", Bad = "#D95F02", Remove = "#E41A1C"), missing_only = FALSE, geom_label_args = list(), title = NULL, ggtheme = theme_gray(), theme_config = list(legend.position = c("bottom")), plotly = FALSE) NULL
      plot_prcomp function (data, variance_cap = 0.8, maxcat = 50L, prcomp_args = list(scale. = TRUE), geom_label_args = list(), title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 3L, ncol = 3L, parallel = FALSE, plotly = FALSE) NULL
      plot_qq function (data, by = NULL, sampled_rows = nrow(data), geom_qq_args = list(), geom_qq_line_args = list(), title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 3L, ncol = 3L, parallel = FALSE, plotly = FALSE) NULL
      plot_scatterplot function (data, by, sampled_rows = nrow(data), geom_point_args = list(), geom_jitter_args = list(), scale_x = NULL, scale_y = NULL, title = NULL, ggtheme = theme_gray(), theme_config = list(), nrow = 3L, ncol = 3L, parallel = FALSE, plotly = FALSE) NULL
      plot_str function (data, type = c("diagonal", "radial"), max_level = NULL, print_network = TRUE, ...) NULL
      profile_missing function (data) NULL
      set_missing function (data, value, exclude = NULL) NULL
      split_columns function (data, binary_as_factor = FALSE) NULL
      update_columns function (data, ind, what) NULL

