# report 1: y = Species

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Histogram (by Species)", "figure: plot_response_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "#### QQ Plot (by Species)", "figure: plot_response_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png", "### Bivariate Distribution", "#### Boxplot (by Species)", "figure: plot_response_boxplot-1.png", "#### Scatterplot (by Species)", "figure: plot_response_scatterplot-1.png"]
    }

# report 2: y = Sepal.Length

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Histogram (by Sepal.Length)", "figure: plot_response_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "#### QQ Plot (by Sepal.Length)", "figure: plot_response_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png", "### Bivariate Distribution", "#### Boxplot (by Sepal.Length)", "figure: plot_response_boxplot-1.png", "#### Scatterplot (by Sepal.Length)", "figure: plot_response_scatterplot-1.png"]
    }

# report 3: introduce and plot_prcomp only

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "### Principal Component Analysis", "figure: principal_component_analysis-2.png"]
    }

# report 4: y = Species, plot_bar with Sepal.Length, plot_prcomp

    {
      "type": "character",
      "attributes": {},
      "value": ["### Univariate Distribution", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### Bar Chart (with Sepal.Length)", "figure: plot_with_bar-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png"]
    }

# report 5: 0 complete rows

    {
      "type": "character",
      "attributes": {},
      "value": ["### Correlation Analysis", "### Principal Component Analysis"]
    }

# report 6: airquality with plotly

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "### Missing Data Profile", "### Univariate Distribution", "#### Histogram", "#### Histogram (by Ozone)"]
    }

# report 7: default iris

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png"]
    }

# report with `with` and `by` but no y renders (#223)

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### Bar Chart (with Sepal.Length)", "figure: plot_with_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "#### QQ Plot (by Species)", "figure: plot_by_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png", "### Bivariate Distribution", "#### Boxplot (by Species)", "figure: plot_by_boxplot-1.png", "#### Scatterplot (by Species)", "figure: plot_by_scatterplot-1.png"]
    }

# report with a numeric y whose other numbers are binary renders (#223)

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "#### QQ Plot (by y)", "figure: plot_response_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png", "### Bivariate Distribution", "#### Scatterplot (by y)", "figure: plot_response_scatterplot-1.png"]
    }

# report with a categorical y above `maxcat` renders (#223)

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Histogram (by id)", "figure: plot_response_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### Bar Chart (by id)", "figure: plot_response_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "#### QQ Plot (by id)", "figure: plot_response_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png", "### Bivariate Distribution", "#### Boxplot (by id)", "figure: plot_response_boxplot-1.png", "#### Scatterplot (by id)", "figure: plot_response_scatterplot-1.png"]
    }

# reports with discrete features above `maxcat` render (#223)

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png"]
    }

---

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "### Correlation Analysis", "### Principal Component Analysis"]
    }

---

    {
      "type": "character",
      "attributes": {},
      "value": ["### Basic Statistics", "#### Raw Counts", "#### Percentages", "figure: plot_intro-1.png", "### Data Structure", "### Missing Data Profile", "figure: missing_profile-1.png", "### Univariate Distribution", "#### Histogram", "figure: plot_histogram-1.png", "#### Histogram (by g)", "figure: plot_response_histogram-1.png", "#### Bar Chart (with frequency)", "figure: plot_frequency_bar-1.png", "#### QQ Plot", "figure: plot_normal_qq-1.png", "#### QQ Plot (by g)", "figure: plot_response_qq-1.png", "### Correlation Analysis", "figure: correlation_analysis-1.png", "### Principal Component Analysis", "figure: principal_component_analysis-2.png", "### Bivariate Distribution", "#### Boxplot (by g)", "figure: plot_response_boxplot-1.png", "#### Scatterplot (by g)", "figure: plot_response_scatterplot-1.png"]
    }

