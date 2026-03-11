#1. Customer Loyalty Analysis and Predictive Modelling for Turtle Games

#2. Library Imports.
# Purpose:
# Initialise a clean analytical environment and load the core R libraries required
# for data wrangling, exploratory data analysis (EDA), and visualisation.
#
# tidyverse   : Provides a consistent and efficient framework for data ingestion,
#               transformation, and visualisation (e.g. dplyr, ggplot2).
# skimr       : Enables fast, informative summaries to assess data quality,
#               distributions, and potential modelling suitability.
# DataExplorer: Supports high-level exploratory analysis to identify patterns,
#               missing values, and anomalies relevant to customer behaviour.
#
# Clearing the workspace ensures reproducibility and prevents objects from previous
# sessions influencing the analysis.

rm(list = ls())

library(tidyverse)
library(skimr)
library(DataExplorer)

#3. Reusable Functions.

# 3.1 Reusable: view + explore a dataframe (head, summary, skim).
# Purpose:
# Provide a standardised and reusable method to perform an initial sense-check
# of any dataset used in the analysis.
#
# This function supports exploratory data analysis by:
# - Viewing the first observations to understand structure and variable types
# - Generating summary statistics to assess ranges, central tendency, and missing values
# - Producing skim-level diagnostics to highlight distributions and potential data issues
#
# Using a reusable function ensures consistency across datasets and improves
# reproducibility when exploring customer behaviour and loyalty point accumulation.

explore_df <- function(df, view = FALSE, head_n = 6, skim = TRUE) {
  if (view && interactive()) View(df)
  print(head(df, n = head_n))
  print(summary(df))
  if (skim) print(skimr::skim(df))
  invisible(df)
}


# 3.2 Reusable: convert chosen columns to factors.
# Purpose:
# Convert selected variables to factors while safely handling cases where
# specified columns may not exist in the dataset.
#
# This function ensures categorical variables are correctly encoded for:
# - Group-based exploratory analysis (e.g. education, gender)
# - Summary tables and visualisations
# - Compatibility with statistical modelling assumptions
#
# Using a defensive approach (intersecting with existing columns) improves
# robustness and reproducibility across different data subsets.

to_factors <- function(df, cols) {
  # ignore missing columns safely.
  cols <- intersect(cols, names(df))          
  df %>% mutate(across(all_of(cols), as.factor))
}

# 3.3 Reusable numeric summary (location, spread, extremes) - robust.
# Purpose:
# Generate a robust set of descriptive statistics for a numeric variable to
# assess central tendency, spread, and extreme values.
#
# This function supports early data validation and exploratory analysis by:
# - Quantifying distributions relevant to loyalty point accumulation
# - Identifying potential skewness, dispersion, and outliers
# - Assessing whether numeric variables are suitable for downstream modelling
#
# Built-in guardrails ensure the function fails clearly if non-numeric or
# entirely missing data are supplied, improving analytical reliability.

numeric_summary <- function(df, var, prefix = NULL) {
  var_quo  <- rlang::enquo(var)
  var_name <- rlang::as_name(var_quo)
  if (is.null(prefix)) prefix <- var_name
  
  # pull once -> avoids tidy-eval issues with var/sd/IQR.
  x <- dplyr::pull(df, !!var_quo)
  
  # guardrails (clear failure).
  if (all(is.na(x))) stop("numeric_summary(): '", var_name, "' contains only NA values.")
  if (!is.numeric(x)) stop("numeric_summary(): '", var_name, "' is not numeric.")
  
  tibble::tibble(
    n = sum(!is.na(x)),
    !!paste0(prefix, "_min")   := min(x, na.rm = TRUE),
    !!paste0(prefix, "_q1")    := as.numeric(stats::quantile(x, 0.25, na.rm = TRUE)),
    !!paste0(prefix, "_med")   := stats::median(x, na.rm = TRUE),
    !!paste0(prefix, "_mean")  := base::mean(x, na.rm = TRUE),
    !!paste0(prefix, "_q3")    := as.numeric(stats::quantile(x, 0.75, na.rm = TRUE)),
    !!paste0(prefix, "_max")   := max(x, na.rm = TRUE),
    !!paste0(prefix, "_range") := max(x, na.rm = TRUE) - min(x, na.rm = TRUE),
    !!paste0(prefix, "_iqr")   := stats::IQR(x, na.rm = TRUE),
    !!paste0(prefix, "_var")   := stats::var(x, na.rm = TRUE),
    !!paste0(prefix, "_sd")    := stats::sd(x, na.rm = TRUE)
  )
}

# 3.4 Reusable correlation matrix for selected numeric columns.
# Purpose:
# Compute a correlation matrix for selected numeric variables to quantify
# the strength and direction of linear relationships.
#
# This function supports exploratory analysis by:
# - Identifying relationships between customer attributes and loyalty points
# - Highlighting potential predictors for regression modelling
# - Flagging possible multicollinearity risks prior to model construction
#
# Using complete observations ensures correlations are based on valid,
# comparable data points.

cor_matrix <- function(df, cols, use = "complete.obs", method = "pearson") {
  df %>%
    select(all_of(cols)) %>%
    cor(use = use, method = method)
}

# 3.5 Reusable: add quantile groups (ntile) + optional banding (cut) in one function.
# Purpose:
# Create derived customer segments using quantile-based groupings and/or
# custom banding rules within a single, flexible function.
#
# This function enables segmentation analysis by:
# - Grouping customers into relative tiers (e.g. low to high spenders)
# - Creating interpretable bands (e.g. age groups) aligned with business logic
# - Supporting comparative analysis of loyalty point accumulation across segments
#
# Input validation ensures grouping specifications are correctly defined,
# improving robustness and analytical transparency.

add_groups <- function(df,
                       ntile_specs = list(),   
                       band_specs  = list()    
) {
  # Add ntile-based group columns.
  for (spec in ntile_specs) {
    stopifnot(all(c("var", "n", "name") %in% names(spec)))
    stopifnot(spec$var %in% names(df))
    df <- df %>%
      mutate(!!spec$name := ntile(.data[[spec$var]], spec$n))
  }
  
  # Add cut/banding-based group columns.
  for (spec in band_specs) {
    stopifnot(all(c("var", "breaks", "name") %in% names(spec)))
    stopifnot(spec$var %in% names(df))
    labels <- if ("labels" %in% names(spec)) spec$labels else NULL
    
    df <- df %>%
      mutate(!!spec$name := cut(
        .data[[spec$var]],
        breaks = spec$breaks,
        labels = labels,
        include.lowest = TRUE
      ))
  }
  
  df
}

# 3.6 Reusable: summary table of a numeric target by a grouping variable.
# Purpose:
# Produce concise summary tables that compare a numeric outcome across
# customer segments or categorical groupings.
#
# This function supports exploratory and business-focused analysis by:
# - Quantifying how loyalty points differ between customer groups
# - Enabling comparisons using both mean and median to account for skewness
# - Allowing flexible ordering to highlight high- and low-performing segments
#
# Including group sizes alongside summary statistics provides important
# context for interpreting differences in customer behaviour.

group_summary_table <- function(df,
                                group_var,
                                target_var,
                                avg_name = "avg",
                                med_name = "med",
                                arrange = c("none", "group", "avg_desc", "med_desc")) {
  arrange <- match.arg(arrange)
  
  out <- df %>%
    group_by({{ group_var }}) %>%
    summarise(
      n = n(),
      !!avg_name := mean({{ target_var }}, na.rm = TRUE),
      !!med_name := median({{ target_var }}, na.rm = TRUE),
      .groups = "drop"
    )
  
  if (arrange == "group") {
    out <- out %>% arrange({{ group_var }})
  } else if (arrange == "avg_desc") {
    out <- out %>% arrange(desc(.data[[avg_name]]))
  } else if (arrange == "med_desc") {
    out <- out %>% arrange(desc(.data[[med_name]]))
  }
  
  out
}

# 3.7 Reusable: flag IQR outliers on any numeric column + return counts + top outliers.
# Purpose:
# Identify and summarise extreme values in a numeric variable using the
# interquartile range (IQR) method.
#
# This function supports data quality assessment and modelling readiness by:
# - Flagging unusually high values in loyalty point accumulation
# - Quantifying how prevalent outliers are within the customer base
# - Isolating top outliers for closer inspection or further investigation
#
# Returning both counts and detailed records ensures transparency when
# deciding whether outliers represent valuable customers or data anomalies.

iqr_outlier_report <- function(df,
                               var,
                               k = 1.5,
                               flag_name = "outlier_flag",
                               top_n = 10,
                               keep_cols = NULL) {
  # Compute IQR upper bound.
  x <- dplyr::pull(df, {{ var }})
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  upper <- q3 + k * iqr
  
  # Flag outliers.
  df_flagged <- df %>%
    mutate(!!flag_name := ({{ var }}) > upper)
  
  # Count outliers
  counts <- df_flagged %>% count(.data[[flag_name]])
  
  # Top outliers.
  top <- df_flagged %>%
    filter(.data[[flag_name]]) %>%
    arrange(desc({{ var }})) %>%
    head(top_n)
  
  if (!is.null(keep_cols)) top <- top %>% select(all_of(keep_cols))
  
  list(
    df = df_flagged,
    upper_threshold = upper,
    counts = counts,
    top_outliers = top
  )
}

#3.8 Reusable boxplot visualisation function
# Purpose:
# Create a standardised boxplot to visually assess the distribution of a
# numeric variable.
#
# This visualisation supports exploratory analysis by:
# - Highlighting the median, spread, and overall range of the data
# - Making potential outliers immediately visible
# - Supporting comparisons between expected and extreme loyalty point values
#
# Boxplots are particularly useful for understanding skewed customer behaviour
# and identifying segments that may warrant further investigation.
plot_boxplot <- function(df, var, title = NULL, y_label = NULL) {
  var_name <- rlang::as_name(rlang::enquo(var))
  if (is.null(title))  title  <- paste("Boxplot of", var_name)
  if (is.null(y_label)) y_label <- var_name
  
  ggplot(df, aes(y = {{ var }})) +
    geom_boxplot() +
    labs(title = title, y = y_label)
}

# 3.9 Reusable: boxplot-by-group function (any dataframe + any group + any numeric target).
# Purpose:
# Create boxplots that compare the distribution of a numeric outcome across
# customer groups or segments.
#
# This function supports exploratory and comparative analysis by:
# - Visualising how loyalty point accumulation differs between customer segments
# - Highlighting variation, skewness, and outliers within each group
# - Enabling clear comparisons across demographic or behavioural categories
#
# Optional NA handling ensures clean, interpretable visuals that focus on
# valid observations only.

plot_boxplot_by_group <- function(df, group_var, target_var,
                                  title = NULL, x_label = NULL, y_label = NULL,
                                  drop_na = TRUE) {
  g_nm <- rlang::as_name(rlang::enquo(group_var))
  t_nm <- rlang::as_name(rlang::enquo(target_var))
  
  if (is.null(title))  title  <- paste(t_nm, "by", g_nm)
  if (is.null(x_label)) x_label <- g_nm
  if (is.null(y_label)) y_label <- t_nm
  
  df_plot <- df
  if (drop_na) {
    df_plot <- df_plot %>% dplyr::filter(!is.na({{ group_var }}), !is.na({{ target_var }}))
  }
  
  ggplot(df_plot, aes(x = factor({{ group_var }}), y = {{ target_var }})) +
    geom_boxplot() +
    labs(title = title, x = x_label, y = y_label)
}

# 3.10 Reusable histogram function (any dataframe + any numeric column).
# Purpose:
# Create histograms to examine the distribution of a numeric variable.
#
# This function supports exploratory data analysis by:
# - Revealing the overall shape of the distribution (e.g. skewness or clustering)
# - Identifying potential anomalies or extreme values
# - Assessing whether transformations may be required for modelling
#
# Filtering missing values ensures the visualisation accurately reflects
# observed customer behaviour.

plot_histogram <- function(df, var, bins = 30, title = NULL, x_label = NULL) {
  var_name <- rlang::as_name(rlang::enquo(var))
  if (is.null(title))  title  <- paste("Distribution of", var_name)
  if (is.null(x_label)) x_label <- var_name
  
  df_plot <- df %>% dplyr::filter(!is.na({{ var }}))
  
  ggplot(df_plot, aes(x = {{ var }})) +
    geom_histogram(bins = bins) +
    labs(title = title, x = x_label, y = "Count")
}


#3.11 Reusable scatterplot with optional regression line (any df + x + y).
# Purpose:
# Create scatterplots to visually explore the relationship between two
# numeric variables, with the option to overlay a fitted linear trend.
#
# This function supports exploratory and preliminary modelling analysis by:
# - Identifying potential linear relationships relevant to loyalty point accumulation
# - Highlighting patterns, clusters, or heterogeneity in customer behaviour
# - Providing an intuitive visual check before formal regression modelling
#
# Optional regression lines help assess direction and strength of association,
# while filtering missing values ensures clean and interpretable visuals.

plot_scatter_lm <- function(df, x_var, y_var, title = NULL, x_label = NULL, y_label = NULL,
                            alpha = 0.5, show_lm = TRUE, se = FALSE) {
  x_name <- rlang::as_name(rlang::enquo(x_var))
  y_name <- rlang::as_name(rlang::enquo(y_var))
  if (is.null(title))  title  <- paste(x_name, "vs", y_name)
  if (is.null(x_label)) x_label <- x_name
  if (is.null(y_label)) y_label <- y_name
  
  df_plot <- df %>% dplyr::filter(!is.na({{ x_var }}), !is.na({{ y_var }}))
  
  p <- ggplot(df_plot, aes(x = {{ x_var }}, y = {{ y_var }})) +
    geom_point(alpha = alpha) +
    labs(title = title, x = x_label, y = y_label)
  
  if (show_lm) p <- p + geom_smooth(method = "lm", se = se)
  p
}

#3.12 Reusable scatterplot with optional colour grouping + optional regression line.
# Purpose:
# Create scatterplots that visualise relationships between two numeric variables
# while differentiating observations by a categorical grouping variable.
#
# This function supports deeper exploratory analysis by:
# - Revealing how relationships differ across customer segments
# - Identifying segment-specific trends in loyalty point accumulation
# - Supporting targeted marketing insights through visual segmentation
#
# Colour grouping combined with optional regression lines enables comparison
# of behavioural patterns across groups within a single, coherent visual.

plot_scatter_lm_colour <- function(df, x_var, y_var, colour_var,
                                   title = NULL, x_label = NULL, y_label = NULL,
                                   alpha = 0.45, show_lm = TRUE, se = FALSE) {
  x_name <- rlang::as_name(rlang::enquo(x_var))
  y_name <- rlang::as_name(rlang::enquo(y_var))
  c_name <- rlang::as_name(rlang::enquo(colour_var))
  
  if (is.null(title))  title  <- paste(x_name, "vs", y_name, "by", c_name)
  if (is.null(x_label)) x_label <- x_name
  if (is.null(y_label)) y_label <- y_name
  
  p <- ggplot(df, aes(x = {{ x_var }}, y = {{ y_var }}, colour = {{ colour_var }})) +
    geom_point(alpha = alpha) +
    labs(title = title, x = x_label, y = y_label)
  
  if (show_lm) {
    p <- p + geom_smooth(method = "lm", se = se)
  }
  
  p
}

# 3.13 Reusable normality checks + visuals (hist, box, QQ, Shapiro, skew, kurtosis).
# Purpose:
# Assess whether a numeric variable approximates a normal distribution using
# both statistical tests and complementary visual diagnostics.
#
# This function supports model suitability assessment by:
# - Evaluating distributional assumptions relevant to linear regression
# - Identifying skewness, kurtosis, and deviations from normality
# - Combining formal tests (Shapiro–Wilk) with visual evidence (histogram,
#   boxplot, and Q–Q plot) to avoid over-reliance on p-values alone
#
# Sampling is applied for large datasets to respect Shapiro–Wilk test constraints,
# ensuring valid and interpretable results.
#
# The output enables informed decisions on whether transformations or alternative
# modelling approaches may be required.

normality_report <- function(df, var, bins = 30, title_prefix = NULL) {
  var_quo  <- rlang::enquo(var)
  var_name <- rlang::as_name(var_quo)
  if (is.null(title_prefix)) title_prefix <- var_name
  
  x <- dplyr::pull(df, !!var_quo)
  x <- x[!is.na(x)]
  
  if (length(x) < 3) stop("normality_report(): need at least 3 non-NA values for ", var_name)
  
  # Shapiro constraint: recommended n <= 5000; sample for safety.
  x_shapiro <- if (length(x) > 5000) sample(x, 5000) else x
  
  shapiro_out <- stats::shapiro.test(x_shapiro)
  
  # skew/kurtosis (moments package) - fail gracefully if not installed.
  skew <- if (requireNamespace("moments", quietly = TRUE)) moments::skewness(x) else NA_real_
  kurt <- if (requireNamespace("moments", quietly = TRUE)) moments::kurtosis(x) else NA_real_
  
  p_hist <- plot_histogram(df, {{ var }}, bins = bins,
                           title = paste0("Histogram: ", title_prefix),
                           x_label = var_name)
  
  p_box  <- plot_boxplot(df, {{ var }},
                         title = paste0("Boxplot: ", title_prefix),
                         y_label = var_name)
  
  p_qq <- ggplot(df, aes(sample = {{ var }})) +
    stat_qq() +
    stat_qq_line() +
    labs(title = paste0("Q-Q Plot: ", title_prefix), x = "Theoretical Quantiles", y = "Sample Quantiles")
  
  stats_tbl <- tibble::tibble(
    variable = var_name,
    n = length(x),
    shapiro_W = unname(shapiro_out$statistic),
    shapiro_p = shapiro_out$p.value,
    skewness = skew,
    kurtosis = kurt
  )
  
  list(
    stats = stats_tbl,
    plots = list(hist = p_hist, box = p_box, qq = p_qq),
    shapiro = shapiro_out
  )
}

# 3.14 Reusable: one-liner numeric exploration (summary + normality).
# Purpose:
# Provide a concise, single-call function to perform a comprehensive
# exploratory analysis of a numeric variable.
#
# This function integrates descriptive statistics and distributional diagnostics
# to:
# - Summarise central tendency, spread, and extremes
# - Assess normality and distribution shape relevant to modelling assumptions
# - Quickly surface issues such as skewness or outliers in loyalty-related metrics
#
# By combining multiple checks into one reusable step, this function improves
# analytical efficiency and ensures consistency across numeric feature exploration.

explore_numeric <- function(df, var, prefix = NULL, bins = 30, title_prefix = NULL, print_plots = TRUE) {
  summ <- numeric_summary(df, {{ var }}, prefix = prefix)
  norm <- normality_report(df, {{ var }}, bins = bins, title_prefix = title_prefix)
  
  print(summ)
  print(norm$stats)
  
  if (print_plots) {
    print(norm$plots$hist)
    print(norm$plots$box)
    print(norm$plots$qq)
  }
  
  invisible(list(summary = summ, normality = norm))
}

# 3.15 Reusable: add log1p transform safely (creates new column).
# Purpose:
# Apply a log(1 + x) transformation to a numeric variable and store the result
# as a new column in the dataset.
#
# This function supports modelling readiness by:
# - Reducing skewness in highly right-skewed variables (e.g. remuneration)
# - Mitigating the influence of extreme values on regression estimates
# - Preserving zero values safely through the log1p transformation
#
# Creating a transformed variable (rather than overwriting the original)
# maintains transparency and enables model comparison.

add_log1p <- function(df, var, new_name = NULL) {
  var_name <- rlang::as_name(rlang::enquo(var))
  if (is.null(new_name)) new_name <- paste0(var_name, "_log")
  
  df %>%
    mutate(!!new_name := log1p(.data[[var_name]]))
}

# 3.16 Reusable: model fit metrics (R², Adj R², RMSE, AIC, BIC).
# Purpose:
# Summarise key goodness-of-fit metrics for linear regression models in a
# consistent and interpretable format.
#
# This function supports model evaluation and comparison by:
# - Quantifying explanatory power using R² and adjusted R²
# - Measuring predictive accuracy via RMSE
# - Enabling model selection using information criteria (AIC and BIC)
#
# Providing these metrics in a tidy table facilitates transparent comparison
# of alternative models when assessing drivers of loyalty point accumulation.

fit_metrics <- function(model) {
  s <- summary(model)
  resid <- residuals(model)
  
  tibble::tibble(
    n = length(resid),
    r_squared = s$r.squared,
    adj_r_squared = s$adj.r.squared,
    residual_se = s$sigma,
    rmse = sqrt(mean(resid^2)),
    aic = AIC(model),
    bic = BIC(model)
  )
}


#4. Data ingestion and validation
# Purpose:
# Load the cleaned customer dataset and validate that it conforms to the
# expected structure produced in earlier data preparation stages.
#
# This step supports analytical reliability by:
# - Ensuring the required data file is present before proceeding
# - Importing the dataset using a reproducible and transparent approach
# - Verifying that key variables required for loyalty analysis and modelling
#   are available and that excluded fields from earlier cleaning steps
#   are not reintroduced
#
# Early structural validation helps prevent downstream errors and ensures
# all subsequent exploratory analysis and modelling are based on the
# intended, quality-controlled dataset.

# Set working directory (course-friendly approach)
setwd("C:/Users/harry/OneDrive/Documents/LSE Career Accelerator")

data_path <- "df_R.csv"
stopifnot(file.exists(data_path))

# Import the cleaned dataset.
df_R <- readr::read_csv(data_path, show_col_types = FALSE)

# Confirm expected cleaned structure (recommended).
stopifnot(!("language" %in% names(df_R)))
stopifnot(!("platform" %in% names(df_R)))
stopifnot(all(c("remuneration", "spending_score", "loyalty_points") %in% names(df_R)))



#5. Data Exploration.
##5.1 Descriptive statistics and exploratory analysis of loyalty points


#5.1.1 Dataset overview (View + head + summary + skim).
# Purpose:
# Perform an initial exploration of the cleaned customer dataset to understand
# its structure, variable types, completeness, and overall distributions.
#
# Key checks performed:
# - Confirm dataset size and dimensionality (rows and columns)
# - Review variable types to ensure correct encoding for analysis and modelling
# - Assess missing values and data completeness
# - Examine summary statistics to understand ranges, central tendency, and spread
#
# Initial observations:
# - The dataset contains 2,000 customer records with no missing values, indicating
#   strong data quality for downstream analysis.
# - Loyalty points show a wide range and a noticeably right-skewed distribution.
# - Core numeric variables (age, remuneration, spending score, loyalty points) exhibit
#   sufficient variation to support segmentation and predictive modelling.
#
# These checks confirm the dataset is suitable for exploratory analysis and for
# investigating how customers engage with and accumulate loyalty points.

explore_df(df_R)

#5.1.2 Convert chosen columns to factors.
# Purpose:
# Ensure that chosen customer attributes are correctly encoded as categorical
# variables prior to group-based analysis and visualisation.
#
# Converting gender and education to factors supports:
# - Accurate grouping and summarisation of customer behaviour
# - Meaningful comparison of loyalty point accumulation across segments
# - Correct handling of categorical inputs in downstream analysis
#
# This step prepares the dataset for segmentation-focused exploration
# aligned with Turtle Games’ marketing and customer engagement objectives.

df_R <- to_factors(df_R, c("gender", "education"))

#5.1.3 Numeric summary (min, quartiles, median, mean, max).
# Purpose:
# Generate key descriptive statistics for loyalty points to understand
# central tendency, spread, and the presence of extreme values.
#
# Key observations:
# - Loyalty points range widely (25 to 6,847), indicating substantial variation
#   in customer engagement with the loyalty programme.
# - The mean (≈1,578) is notably higher than the median (1,276), confirming a
#   right-skewed distribution driven by high-earning customers.
# - A large IQR and standard deviation suggest heterogeneous behaviour, with a
#   subset of customers contributing disproportionately to total loyalty points.
#
# These characteristics highlight the importance of segmentation and outlier
# analysis when evaluating customer value and designing targeted marketing strategies.

numeric_summary(df_R, loyalty_points, prefix = "loyalty")

#5.1.4 Correlation matrix for selected numeric columns.
# Purpose:
# Examine linear relationships between customer attributes and loyalty points
# to identify potential drivers of loyalty point accumulation.
#
# Key observations:
# - Loyalty points show a strong positive correlation with spending score (≈0.67),
#   indicating that higher-spending customers tend to accumulate more loyalty points.
# - Remuneration is also positively correlated with loyalty points (≈0.62),
#   suggesting income-related purchasing power may influence engagement.
# - Age exhibits a weak relationship with loyalty points, implying it is unlikely
#   to be a primary driver of loyalty accumulation on its own.
#
# These relationships provide early justification for selecting spending score
# and remuneration as candidate predictors in subsequent regression modelling.

cor_matrix(df_R, c("age", "remuneration", "spending_score", "loyalty_points"))

#5.1.5 Add quantile groups (ntile).
# Purpose:
# Derive interpretable customer segments to support group-level analysis of
# loyalty point accumulation and marketing targeting opportunities.
#
# Segments created:
# - spend_q: quartiles of spending score (relative spending tiers)
# - remun_q: quartiles of remuneration (relative income tiers)
# - age_band: business-friendly age groupings for demographic comparisons
#
# These groupings enable consistent comparisons across “low” to “high” tiers,
# helping Turtle Games identify which segments accumulate the most loyalty points
# and where targeted campaigns may be most effective.

df_R <- add_groups(
  df_R,
  ntile_specs = list(
    list(var = "spending_score", n = 4, name = "spend_q"),
    list(var = "remuneration",   n = 4, name = "remun_q")
  ),
  band_specs = list(
    list(
      var = "age",
      breaks = c(17, 25, 35, 45, 55, 65, Inf),
      labels = c("18–25","26–35","36–45","46–55","56–65","66+"),
      name = "age_band"
    )
  )
)

#5.1.6 Summary table of a numeric target by spend_q, arranged by group.
# Purpose:
# Compare loyalty point accumulation across spending-based customer segments
# to assess how engagement varies with spending behaviour.
#
# Key observations:
# - Loyalty points increase monotonically across spending quartiles, indicating
#   a strong positive relationship between spending behaviour and loyalty rewards.
# - Customers in the highest spending quartile (Q4) accumulate substantially more
#   loyalty points than lower-tier customers, both on average and at the median.
# - The gap between quartiles highlights clear behavioural segmentation within
#   the customer base.
#
# This pattern suggests that high-spending customers are a critical segment for
# retention-focused marketing, while mid-tier customers may represent an
# opportunity for targeted incentives to increase engagement.

group_summary_table(df_R, spend_q, loyalty_points, avg_name = "avg_loyalty", med_name = "med_loyalty", arrange = "group")

#5.1.7 Summary table by remun_q, arranged by group.
# Purpose:
# Compare loyalty point accumulation across income-based customer segments
# to assess whether remuneration is associated with engagement levels.
#
# Key observations:
# - Loyalty points increase consistently across remuneration quartiles,
#   indicating a clear positive relationship between income level and loyalty
#   point accumulation.
# - Customers in the highest remuneration quartile accumulate substantially
#   more loyalty points than lower-income groups.
# - Median values rise steadily across quartiles, suggesting this pattern is
#   not driven solely by a small number of extreme outliers.
#
# These results suggest that higher-income customers represent a high-value
# segment for Turtle Games, and remuneration is a relevant feature for both
# segmentation and predictive modelling of loyalty behaviour.

group_summary_table(df_R, remun_q, loyalty_points, avg_name = "avg_loyalty", med_name = "med_loyalty", arrange = "group")

#5.1.8 Summary table by education, arranged by descending average (matches arrange(desc(avg_loyalty))).
# Purpose:
# Assess whether customer education level is associated with differences
# in loyalty point accumulation.
#
# Key observations:
# - Average loyalty points vary across education groups, with customers in the
#   Basic and graduate categories showing higher average accumulation.
# - Median loyalty points are relatively similar across most education levels,
#   suggesting that differences in means may be influenced by high-value customers
#   within certain groups.
# - Education appears to be a weaker and less consistent driver of loyalty
#   behaviour compared to spending and remuneration.
#
# These findings indicate that education may be more useful for descriptive
# segmentation than as a primary predictor in loyalty point modelling.

group_summary_table(df_R, education, loyalty_points, avg_name = "avg_loyalty", med_name = "med_loyalty", arrange = "avg_desc")

#5.1.9 Summary table by gender, no ordering (matches original with no arrange).
# Purpose:
# Compare loyalty point accumulation between genders to assess whether
# meaningful differences exist in engagement with the loyalty programme.
#
# Key observations:
# - Average and median loyalty points are very similar between female and male
#   customers, indicating broadly comparable engagement levels.
# - The small differences observed are unlikely to be practically significant
#   relative to variation seen across spending or remuneration segments.
#
# This suggests that gender alone is not a strong differentiator of loyalty
# behaviour and is unlikely to be a primary driver for targeted marketing
# strategies.

group_summary_table(df_R, gender, loyalty_points, avg_name = "avg_loyalty", med_name = "med_loyalty", arrange = "none")

#5.1.10 Summary table by age_band, arranged by group.
# Purpose:
# Examine how loyalty point accumulation varies across age-based customer
# segments to identify demographic patterns in engagement.
#
# Key observations:
# - Customers aged 26–35 exhibit the highest average loyalty point accumulation,
#   suggesting particularly strong engagement within this age group.
# - Younger customers (18–25) accumulate substantially fewer loyalty points,
#   indicating lower engagement or purchasing power.
# - Loyalty accumulation generally declines in older age bands, though medians
#   remain relatively stable across several groups.
#
# These patterns suggest age-based segmentation may be useful for tailoring
# marketing strategies, with particular emphasis on retaining and upselling
# highly engaged mid-age customer groups.

group_summary_table(df_R, age_band, loyalty_points, avg_name = "avg_loyalty", med_name = "med_loyalty", arrange = "group")

#5.1.11 Identification and inspection of extreme loyalty point values
# Purpose:
# Detect and examine unusually high loyalty point values using an
# interquartile range (IQR)–based outlier approach.
#
# This step supports deeper understanding of customer behaviour by:
# - Quantifying the presence of extreme loyalty point accumulators
# - Distinguishing between potentially anomalous values and genuinely
#   high-value customers
# - Retaining key customer attributes to support interpretation of
#   outlier profiles
#
# Identifying these extreme cases is important for both modelling robustness
# and business decision-making, as such customers may represent either
# data quality issues or strategically valuable segments.

res <- iqr_outlier_report(
  df_R,
  loyalty_points,
  flag_name = "loyalty_outlier",
  top_n = 10,
  keep_cols = c("gender", "age", "education", "remuneration", "spending_score", "loyalty_points")
)

#5.1.11a Upper threshold for loyalty point outliers
# Purpose:
# Report the IQR-based upper threshold used to classify unusually high
# loyalty point values.
#
# Observation:
# - Customers with loyalty points above approximately 3,220 are classified
#   as extreme cases relative to the majority of the customer base.
#
# This threshold provides a transparent and statistically grounded benchmark
# for distinguishing typical customer behaviour from exceptionally high
# engagement with the loyalty programme.

res$upper_threshold

#5.1.11b Distribution of loyalty point outliers
# Purpose:
# Summarise how prevalent extreme loyalty point values are within the
# overall customer population.
#
# Observation:
# - The majority of customers (1,734) fall within the typical range of
#   loyalty point accumulation.
# - A smaller but non-trivial group (266 customers) is classified as
#   high-end outliers based on the IQR threshold.
#
# This indicates that while extreme loyalty behaviour is not the norm,
# a meaningful subset of customers exhibits exceptionally high engagement,
# warranting further investigation from both modelling and marketing
# perspectives.

res$counts

#5.1.11c Profile of highest loyalty point accumulators
# Purpose:
# Inspect the characteristics of customers with the highest loyalty point
# accumulation to understand the nature of extreme engagement.
#
# Key observations:
# - Top outliers are associated with very high spending scores and remuneration,
#   reinforcing the link between purchasing power, spending behaviour, and
#   loyalty point accumulation.
# - Repeated profiles among the highest values suggest consistent behavioural
#   patterns rather than random anomalies.
# - These customers likely represent genuinely high-value segments rather than
#   data errors.
#
# From a business perspective, these customers may warrant tailored retention
# strategies or premium loyalty incentives, while from a modelling perspective,
# their influence should be monitored to avoid undue impact on regression results.

res$top_outliers

### 5.2 Multiple Linear Regression: Modelling Loyalty Points Using Spending Behaviour and Remuneration

# 5.2.1 Treat categorical variables as factors.
# Purpose:
# Convert selected categorical variables to factors to ensure they are
# correctly handled in descriptive statistics, visualisations, and
# subsequent modelling steps.
#
# Treating gender, education, and product as factors supports:
# - Accurate group-level comparisons of loyalty behaviour
# - Consistent interpretation of categorical attributes
# - Compatibility with statistical and graphical methods used later
#
# This step prepares a refined analysis dataset for deeper exploration
# of customer loyalty patterns.

df_R_DS <- df_R %>%
  to_factors(c("gender", "education", "product"))

# 5.2.2 Dataset overview (incl. product).
# Purpose:
# Re-examine the dataset after converting categorical variables to factors
# and adding derived segmentation variables to confirm readiness for
# detailed statistical analysis.
#
# Key observations:
# - The dataset now includes 12 variables, incorporating spending, income,
#   and age-based segments alongside original customer attributes.
# - All categorical variables (gender, education, product, age_band) are
#   correctly encoded as factors, supporting group-based analysis.
# - No missing values are present, indicating the dataset is fully suitable
#   for downstream statistical modelling and visualisation.
# - Loyalty points remain highly right-skewed, reinforcing earlier evidence
#   of heterogeneous customer engagement.
#
# This confirms that the enriched dataset is structurally sound and
# appropriately prepared for deeper exploration and regression modelling
# of loyalty point accumulation.

explore_df(df_R_DS, view = FALSE, head_n = 6, skim = TRUE)

# 5.2.3 Univariate exploration: loyalty points.
# Purpose:
# Examine the distributional characteristics of loyalty points to assess
# central tendency, variability, and suitability for statistical modelling.
#
# Key observations:
# - Loyalty points exhibit a strongly right-skewed distribution, with the mean
#   substantially exceeding the median, indicating disproportionate accumulation
#   by a subset of customers.
# - The Shapiro–Wilk test strongly rejects normality (p ≪ 0.05), supported by
#   positive skewness and high kurtosis values.
# - The Q–Q plot shows clear deviation from the theoretical normal line in the
#   upper tail, confirming the presence of extreme high-value observations.
#
# These results suggest that while loyalty points are informative for modelling,
# transformations or robust modelling approaches may be required to account for
# non-normality and extreme customer behaviour.

explore_numeric(
  df_R_DS,
  loyalty_points,
  prefix = "loyalty",
  bins = 30,
  title_prefix = "Loyalty Points",
  print_plots = TRUE
)

# 5.2.4 Univariate exploration: spending score.
# Purpose:
# Assess the distributional properties of spending score to evaluate its
# stability, symmetry, and suitability as an explanatory variable in
# loyalty point modelling.
#
# Key observations:
# - Spending score is approximately symmetric, with mean and median both
#   centred around 50, indicating balanced spending behaviour across customers.
# - Skewness is close to zero, suggesting minimal asymmetry in the distribution.
# - Although the Shapiro–Wilk test rejects strict normality (as expected with
#   large sample sizes), the Q–Q plot shows only mild deviations from the
#   theoretical normal line.
#
# These results indicate that spending score is a well-behaved numeric feature
# and is appropriate for direct inclusion in linear regression models without
# transformation.


explore_numeric(
  df_R_DS,
  spending_score,
  prefix = "spend",
  bins = 30,
  title_prefix = "Spending Score"
)

# 5.2.5 Univariate exploration: remuneration.
# Purpose:
# Examine the distribution of customer remuneration to assess its behaviour
# and suitability for inclusion in predictive modelling.
#
# Key observations:
# - Remuneration exhibits moderate right skew, with the mean slightly exceeding
#   the median, indicating higher income values for a subset of customers.
# - The Shapiro–Wilk test rejects strict normality (expected given the large
#   sample size).
# - The Q–Q plot shows deviations in both tails:
#     • Upper tail reflects high-income customers
#     • Lower tail compression suggests a floor effect
#
# These characteristics justify applying a log transformation to remuneration
# to reduce skewness and stabilise variance prior to regression modelling.

explore_numeric(
  df_R_DS,
  remuneration,
  prefix = "remun",
  bins = 30,
  title_prefix = "Remuneration"
)

# 5.2.6 Univariate exploration: age.
# Purpose:
# Assess the distribution of customer age to understand demographic spread
# and evaluate suitability for inclusion in modelling.
#
# Key observations:
# - Age is moderately right-skewed, with a higher concentration of customers
#   in younger and middle-age ranges.
# - The Shapiro–Wilk test rejects strict normality (expected for large samples),
#   and the Q–Q plot shows mild deviations in both tails.
# - Variability is moderate, with no extreme outliers dominating the distribution.
#
# These results suggest age is appropriate for descriptive segmentation and
# may be included as a secondary predictor, though it is unlikely to be a
# primary driver of loyalty point accumulation.


explore_numeric(
  df_R_DS,
  age,
  prefix = "age",
  bins = 30,
  title_prefix = "Age"
)

# 5.3 Multiple Linear Regression (Exploration: model build + evaluation outputs).

# 5.3.1 Build modelling dataset (numeric features only) + remove missing values.
# Purpose:
# Prepare a clean modelling dataset containing only the numeric variables
# selected for multiple linear regression.
#
# This step:
# - Retains loyalty points as the response variable
# - Includes spending score and remuneration as candidate predictors,
#   based on prior exploratory and correlation analysis
# - Removes missing values to ensure valid estimation of regression
#   coefficients and model diagnostics
#
# Creating a focused, complete dataset ensures the regression model is
# estimated on consistent observations and supports reliable evaluation
# of model performance.

mlr_df <- df_R %>%
  dplyr::select(loyalty_points, spending_score, remuneration) %>%
  tidyr::drop_na()

# 5.3.2 Ensure remuneration_log exists.
# Purpose:
# Create a log-transformed version of remuneration to address skewness
# and improve adherence to linear regression assumptions.
#
# This transformation:
# - Reduces the influence of extreme income values
# - Stabilises variance across observations
# - Allows comparison between models using raw and transformed predictors
#
# Including both original and transformed variables supports informed
# model specification and evaluation.

mlr_df <- mlr_df %>%
  mutate(remuneration_log = log1p(remuneration))

# 5.3.3 Fit Model A: loyalty_points ~ spending_score + remuneration.
#5.3.3 Fit baseline multiple linear regression model (Model A)
# Purpose:
# Estimate a baseline multiple linear regression model to assess whether
# loyalty point accumulation can be explained by spending behaviour and
# customer remuneration.
#
# Model A specification:
# - Response variable: loyalty_points
# - Predictors: spending_score and remuneration (raw scale)
#
# This model provides a reference point for evaluating explanatory power
# and for comparing alternative specifications, including transformed
# predictors, in subsequent analysis.
mlr_A <- lm(loyalty_points ~ spending_score + remuneration, data = mlr_df)

# 5.3.4 Fit Model B: loyalty_points ~ spending_score + remuneration_log.
# Purpose:
# Estimate an alternative multiple linear regression model incorporating a
# log-transformed remuneration variable to address non-normality and skewness.
#
# Model B specification:
# - Response variable: loyalty_points
# - Predictors: spending_score and log-transformed remuneration
#
# Comparing Model B against the baseline model allows assessment of whether
# transformation improves model fit, interpretability, and robustness.

mlr_B <- lm(loyalty_points ~ spending_score + remuneration_log, data = mlr_df)

# 5.3.5 Model summaries (coefficients, p-values, R²/Adj R², F-statistic).
# Purpose:
# Evaluate coefficient estimates, statistical significance, and overall
# goodness of fit for alternative regression specifications.
#
# Key observations (Model A – raw remuneration):
# - Spending score and remuneration are both highly significant predictors
#   of loyalty point accumulation (p < 0.001).
# - The model explains a large proportion of variation in loyalty points
#   (Adjusted R² ≈ 0.83), indicating strong explanatory power.
#
# Key observations (Model B – log-transformed remuneration):
# - Spending score and log remuneration remain highly significant.
# - Explanatory power is slightly lower (Adjusted R² ≈ 0.80) compared to Model A.
# - The transformation reduces sensitivity to extreme income values.
#
# Interpretation:
# - Both models demonstrate that loyalty points can be predicted using a
#   simple linear specification.
# - Model A provides superior fit, while Model B offers a robustness-oriented
#   alternative.
#
# Further comparison using fit metrics and diagnostics is required before
# selecting a preferred model.

summary(mlr_A)
summary(mlr_B)

# 5.3.6 Goodness-of-fit metrics (R², Adj R², RMSE, AIC, BIC).
# Purpose:
# Quantitatively compare model performance using standard goodness-of-fit
# and information criteria metrics.
#
# Key observations:
# - Model A explains a substantial proportion of the variance in loyalty points
#   (R² ≈ 0.83; Adjusted R² ≈ 0.83), confirming strong explanatory power.
# - RMSE (~534) indicates the typical prediction error magnitude in loyalty points.
# - Information criteria (AIC and BIC) provide a basis for comparing alternative
#   model specifications while penalising unnecessary complexity.
#
# Interpretation:
# - The high R² values reinforce earlier evidence that loyalty point accumulation
#   can be effectively modelled using spending score and remuneration.
# - These metrics support Model A as a strong baseline specification prior to
#   diagnostic checks and robustness assessment.

fit_metrics(mlr_A)
fit_metrics(mlr_B)

# 5.3.7 Scenario predictions (demonstrate how model is used).
# Purpose:
# Define representative customer scenarios to demonstrate how the regression
# model can be used to generate predicted loyalty point outcomes.
#
# Scenarios represent:
# - Low, medium, and high combinations of spending behaviour and remuneration
# - Realistic customer profiles aligned with observed data ranges
#
# Including these scenarios illustrates the practical application of the model
# for forecasting loyalty engagement and supports interpretation of results
# from a business decision-making perspective.

scenarios <- tibble::tibble(
  scenario = c("Low spend / Low remun", "Mid spend / Mid remun", "High spend / High remun"),
  spending_score = c(20, 50, 80),
  remuneration = c(20000, 45000, 80000)
) %>%
  mutate(remuneration_log = log1p(remuneration))

# 5.3.8 Predict using Model A (with prediction intervals).
#5.3.8 Scenario-based predictions using Model A
# Purpose:
# Demonstrate how the regression model can be used to generate predicted
# loyalty point outcomes for representative customer profiles.
#
# Key observations:
# - Predicted loyalty points increase substantially across scenarios as both
#   spending score and remuneration rise, consistent with the estimated
#   positive coefficients in Model A.
# - The magnitude of predictions grows rapidly at higher remuneration levels,
#   reflecting the linear scaling of the model.
# - Prediction intervals widen for higher-value scenarios, indicating greater
#   uncertainty when extrapolating to more extreme customer profiles.
#
# Interpretation:
# - The model produces internally consistent and monotonic predictions that
#   align with exploratory and regression findings.
# - However, the large absolute predictions highlight sensitivity to scale,
#   reinforcing the

pred_A <- predict(mlr_A, newdata = scenarios, interval = "prediction")
cbind(scenarios, as.data.frame(pred_A))

# 5.3.9 Predict using Model B (optional comparison; with prediction intervals).
# Purpose:
# Assess scenario-based predictions from the alternative regression model that
# incorporates a log-transformed remuneration variable to improve robustness.
#
# Key observations:
# - Predicted loyalty points increase steadily across low-, mid-, and high-
#   spending scenarios, confirming a positive relationship with both spending
#   behaviour and income.
# - Compared with Model A, predicted values are substantially smaller in
#   magnitude, reflecting the dampening effect of the log transformation.
# - Prediction intervals widen slightly across scenarios but remain relatively
#   stable, indicating reduced sensitivity to extreme remuneration values.
#
# Interpretation:
# - Model B produces more conservative and stable forecasts for customers with
#   higher remuneration, reducing the influence of extreme income observations.
# - While overall explanatory power is lower than Model A, Model B offers
#   improved robustness and interpretability for practical forecasting.
#
# Comparison insight:
# - Model A maximises explanatory fit, whereas Model B provides a more cautious
#   and realistic prediction profile.
#
# These results support the use of Model B as a robustness-oriented alternative
# when forecasting loyalty engagement across diverse customer segments.

pred_B <- predict(mlr_B, newdata = scenarios, interval = "prediction")
cbind(scenarios, as.data.frame(pred_B))

# 5.3.10 Multicollinearity check (VIF).
# install.packages("car"). 
# run once if needed.
# Purpose:
# Evaluate the presence of multicollinearity among predictors to ensure
# coefficient stability and reliable interpretation in the regression models.
#
# Key observations:
# - VIF values for all predictors in both Model A and Model B are approximately 1.
# - These values indicate negligible correlation between explanatory variables.
#
# Interpretation:
# - There is no evidence of multicollinearity in either model specification.
# - Estimated coefficients can be interpreted independently without concern
#   for inflated variance or instability.
#
# Modelling implication:
# - Both model specifications satisfy the multicollinearity assumption of
#   multiple linear regression and are suitable for further diagnostic checks
#   and business interpretation.


if (requireNamespace("car", quietly = TRUE)) {
  list(
    Model_A = car::vif(mlr_A),
    Model_B = car::vif(mlr_B)
  )
} else message("Install 'car' for VIF: install.packages('car')")

# 5.3.11 Heteroskedasticity test (Breusch–Pagan).
# install.packages("lmtest").   
# run once if needed.
# Purpose:
# Test whether the variance of the regression residuals is constant, which is
# a key assumption of multiple linear regression.
#
# Key observations:
# - For Model A, the Breusch–Pagan test strongly rejects the null hypothesis
#   of homoskedasticity (p ≪ 0.05), indicating heteroskedastic residuals.
# - For Model B, the null hypothesis is also rejected (p < 0.001), though the
#   test statistic is smaller, suggesting reduced—but not eliminated—
#   heteroskedasticity after transformation.
#
# Interpretation:
# - Both model specifications exhibit evidence of non-constant error variance.
# - The log transformation of remuneration in Model B mitigates, but does not
#   fully resolve, heteroskedasticity.
#
# Modelling implication:
# - While coefficient estimates remain unbiased, inference based on standard
#   errors may be affected.
# - Robust standard errors or alternative model specifications could be
#   considered to address this issue in applied settings.


if (requireNamespace("lmtest", quietly = TRUE)) {
  list(
    Model_A = lmtest::bptest(mlr_A),
    Model_B = lmtest::bptest(mlr_B)
  )
} else message("Install 'lmtest' for bptest: install.packages('lmtest')")







#6. Data Visualization.
# 6.1 Distribution of loyalty points
# Purpose:
# Visualise the distribution of loyalty point accumulation across customers to
# understand typical engagement levels and the presence of extreme behaviour.
#
# Key observations:
# - The distribution is strongly right-skewed: most customers cluster at lower
#   loyalty point values, with a long tail extending to very high values.
# - The long upper tail indicates a relatively small group of customers
#   accumulates disproportionately high loyalty points (high-engagement segment).
#
# Business interpretation:
# - The loyalty programme appears to concentrate rewards among a subset of highly
#   engaged customers, suggesting segmentation is essential for effective targeting.
# - Further analysis should distinguish between typical customers and high-value
#   outliers to inform retention incentives and marketing prioritisation.
#
# Modelling implication:
# - The skewed distribution supports earlier evidence that transformations or
#   robust approaches may be required when modelling loyalty points directly.

plot_histogram(
  df_R,
  loyalty_points,
  bins = 30,
  title = "Distribution of Loyalty Points",
  x_label = "Loyalty Points"
)

# 6.2 Overall loyalty points outliers (boxplot)
# Purpose:
# Visualise the spread of loyalty point accumulation and identify extreme
# customer behaviour through outlier detection.
#
# Key observations:
# - The median loyalty point value lies in the lower portion of the overall
#   distribution, reflecting typical customer engagement.
# - A large number of observations appear above the upper quartile and whisker,
#   indicating a heavy concentration of high-end outliers.
# - Loyalty point values beyond the upper whisker represent customers whose
#   engagement is substantially higher than the majority.
#
# Business interpretation:
# - High-end outliers likely correspond to a small group of highly engaged,
#   high-value customers suitable for targeted retention strategies.
# - The wide separation between typical customers and outliers reinforces the
#   need for segmentation rather than reliance on average behaviour.
#
# Modelling implication:
# - The presence of numerous upper-end outliers supports earlier evidence of
#   right-skewness and highlights the importance of robustness checks and
#   alternative model specifications.

plot_boxplot(
  df = df_R,
  var = loyalty_points,
  title = "Loyalty Points (Outliers)",
  y_label = "Loyalty Points"
)

# 6.3 Loyalty points by spending quartile
# Purpose:
# Visualise differences in loyalty point accumulation across spending-based
# customer segments.
#
# Key observations:
# - Median loyalty points increase consistently from the lowest to the highest
#   spending quartile, indicating a strong positive relationship.
# - Higher spending quartiles show greater variability and more extreme
#   high-end values, suggesting heterogeneous engagement among top spenders.
#
# Business interpretation:
# - High-spending customers are associated with substantially higher loyalty
#   engagement and represent priority segments for targeted retention efforts.
# - The wide spread in the top quartile indicates scope for further segmentation
#   within high-value customers.
#
# Modelling implication:
# - The clear ordinal pattern supports spending score as a key explanatory
#   variable in loyalty point prediction models.

plot_boxplot_by_group(
  df = df_R,
  group_var = spend_q,
  target_var = loyalty_points,
  title = "Loyalty Points by Spending Quartile",
  x_label = "Spending Quartile (1 = Low, 4 = High)",
  y_label = "Loyalty Points"
)

#6.4 Core Numeric Relationships. 
# 6.4.1 Spending score vs loyalty points
# Purpose:
# Examine the relationship between customer spending behaviour and loyalty
# point accumulation to assess linear association and variability.
#
# Key observations:
# - There is a clear positive linear relationship between spending score and
#   loyalty points, as indicated by the upward-sloping fitted regression line.
# - Customers with higher spending scores tend to accumulate substantially
#   more loyalty points on average.
# - Variability in loyalty points increases at higher spending scores,
#   suggesting heterogeneous engagement among high-spending customers.
#
# Business interpretation:
# - Spending behaviour is a strong indicator of loyalty engagement and should
#   be a primary focus for targeted marketing and retention strategies.
# - The increased dispersion at higher spending levels indicates potential
#   value in further segmenting high-spend customers.
#
# Modelling implication:
# - The approximately linear trend supports the use of spending score as a key
#   predictor in linear regression models.
# - Heteroskedasticity observed at higher spending levels reinforces the need
#   for robustness checks already identified in earlier diagnostics.

plot_scatter_lm(
  df_R,
  spending_score,
  loyalty_points,
  title = "Spending Score vs Loyalty Points",
  x_label = "Spending Score",
  y_label = "Loyalty Points"
)

# 6.4.2 Remuneration vs loyalty points
# Purpose:
# Examine the relationship between customer remuneration and loyalty point
# accumulation to assess association strength, linearity, and variability.
#
# Key observations:
# - There is a clear positive relationship between remuneration and loyalty
#   points, as shown by the upward-sloping fitted regression line.
# - Customers with higher remuneration tend to accumulate more loyalty points
#   on average.
# - The spread of loyalty points increases markedly at higher remuneration
#   levels, indicating substantial heterogeneity among higher-income customers.
#
# Business interpretation:
# - Higher-income customers generally show greater loyalty engagement, making
#   them important targets for retention and value-based marketing strategies.
# - The wide dispersion at higher remuneration levels suggests that income
#   alone does not fully explain loyalty behaviour, reinforcing the need for
#   multi-factor segmentation.
#
# Modelling implication:
# - The approximately linear trend supports remuneration as a useful predictor
#   in linear regression models.
# - Increasing variance at higher remuneration levels is consistent with
#   earlier evidence of heteroskedasticity and motivates the use of robustness
#   checks or transformations.

plot_scatter_lm(
  df_R,
  remuneration,
  loyalty_points,
  title = "Remuneration vs Loyalty Points",
  x_label = "Remuneration",
  y_label = "Loyalty Points"
)

# 6.4.3 Age vs loyalty points
# Purpose:
# Assess whether customer age is meaningfully associated with loyalty point
# accumulation and whether age should be prioritised as an explanatory feature.
#
# Key observations:
# - The fitted regression line is relatively flat, indicating a weak overall
#   relationship between age and loyalty point accumulation.
# - Loyalty points vary widely across all age groups, with no clear monotonic
#   increase or decrease as age rises.
# - High-engagement customers appear across multiple age ranges rather than
#   being concentrated within a specific cohort.
#
# Business interpretation:
# - Age alone is a poor discriminator of loyalty engagement and is unlikely
#   to be an effective standalone targeting variable.
# - Marketing strategies based purely on age segmentation are unlikely to
#   capture the most engaged customers.
#
# Modelling implication:
# - The weak association supports the exclusion of age from the final multiple
#   linear regression model in favour of more informative behavioural variables
#   such as spending score and remuneration.

plot_scatter_lm(
  df_R,
  age,
  loyalty_points,
  title = "Age vs Loyalty Points",
  x_label = "Age",
  y_label = "Loyalty Points"
)

#6.5 Group-Based Differences
#6.5.1 Loyalty points by gender (boxplot)
# Purpose:
# Compare loyalty point accumulation across gender groups to assess whether
# gender is associated with systematic differences in customer engagement.
#
# Key observations:
# - Median loyalty points are very similar for male and female customers,
#   indicating comparable typical engagement levels across genders.
# - Both groups display a wide spread of loyalty points and a substantial
#   number of high-end outliers.
# - High-engagement customers are present in both gender groups rather than
#   being concentrated in one.
#
# Business interpretation:
# - Gender alone does not appear to be a strong differentiator of loyalty
#   engagement and is unlikely to be an effective primary segmentation variable.
# - Marketing strategies should prioritise behavioural indicators over
#   demographic characteristics such as gender.
#
# Modelling implication:
# - The similarity in distributions supports the exclusion of gender from the
#   final regression model in favour of more predictive behavioural features.

plot_boxplot_by_group(
  df = df_R,
  group_var = gender,
  target_var = loyalty_points,
  title = "Loyalty Points by Gender",
  x_label = "Gender",
  y_label = "Loyalty Points"
)

# 6.5.2 Loyalty points by education
#6.5.2 Loyalty points by education (boxplot)
# Purpose:
# Compare loyalty point accumulation across education groups to assess whether
# educational attainment is associated with systematic differences in customer
# engagement.
#
# Key observations:
# - Median loyalty points are broadly similar across most education groups,
#   indicating comparable typical engagement levels.
# - The "Basic" education group shows a higher median and a wider interquartile
#   range, though this group also appears smaller and more variable.
# - All education categories exhibit substantial upper-end outliers, suggesting
#   highly engaged customers exist across educational backgrounds.
#
# Business interpretation:
# - Education level alone does not strongly differentiate loyalty engagement and
#   is unlikely to be an effective primary segmentation variable.
# - Observed differences are modest relative to within-group variability,
#   reinforcing the importance of behavioural rather than demographic targeting.
#
# Modelling implication:
# - The largely overlapping distributions support the exclusion of education
#   from the final regression model in favour of stronger behavioural predictors.

plot_boxplot_by_group(
  df = df_R,
  group_var = education,
  target_var = loyalty_points,
  title = "Loyalty Points by Education",
  x_label = "Education",
  y_label = "Loyalty Points"
)

# 6.6 Spending vs loyalty by education
# Purpose:
# Examine whether the relationship between spending behaviour and loyalty
# engagement differs across education groups.
#
# Key observations:
# - Across all education categories, loyalty points increase with spending
#   score, indicating a consistently positive relationship.
# - The fitted regression lines are broadly parallel, suggesting similar
#   marginal effects of spending across education groups.
# - Differences between education groups are modest relative to the overall
#   variation driven by spending behaviour.
#
# Business interpretation:
# - Spending behaviour, rather than education level, is the primary driver
#   of loyalty engagement across customer segments.
# - Education-specific targeting is unlikely to yield substantial gains beyond
#   strategies focused on spending intensity.
#
# Modelling implication:
# - The similarity of slopes supports modelling spending score with a common
#   effect rather than introducing education-based interaction terms.

plot_scatter_lm_colour(
  df_R,
  spending_score,
  loyalty_points,
  education,
  title = "Spending Score vs Loyalty Points by Education",
  x_label = "Spending Score",
  y_label = "Loyalty Points"
)

# 6.7 Log-transform remuneration
# Purpose:
# Apply a log transformation to remuneration to reduce right skewness and
# mitigate heteroskedasticity observed in earlier exploratory and diagnostic
# analysis.
#
# Rationale:
# - Remuneration exhibited moderate right skew and increasing variance at
#   higher values.
# - Log transformation dampens the influence of extreme income values while
#   preserving relative ordering between customers.
#
# Modelling implication:
# - The transformed variable supports more stable coefficient estimation and
#   improves robustness when remuneration is used in regression models.
#
# Business relevance:
# - Using a log-scaled income measure allows the model to reflect diminishing
#   marginal effects of remuneration on loyalty engagement.

df_R <- df_R %>%
  mutate(remuneration_log = log1p(remuneration))


# 6.8 Distribution of log-transformed remuneration
# Purpose:
# Visualise the distribution of remuneration after log transformation to assess
# changes in skewness and suitability for regression modelling.
#
# Key observations:
# - The log transformation substantially reduces right skewness compared with
#   the raw remuneration distribution.
# - Values are more evenly distributed across the range, with fewer extreme
#   high-end observations dominating the scale.
# - The distribution appears closer to symmetric, though mild deviations from
#   normality remain.
#
# Modelling implication:
# - The log-transformed remuneration variable is better behaved for use in
#   linear regression, supporting more stable estimation and inference.
# - Remaining non-normality is modest and acceptable given the large sample size.
#
# Business interpretation:
# - Modelling remuneration on a logarithmic scale reflects diminishing marginal
#   effects of income on loyalty engagement, producing more realistic and
#   interpretable predictions for high-income customers.

plot_histogram(
  df_R,
  remuneration_log,
  bins = 30,
  title = "Log-Transformed Remuneration",
  x_label = "log(Remuneration + 1)"
)

# 6.9 Visual demonstration of Model A (Predicted vs Actual)
# Purpose:
# Visually assess the predictive performance of Model A by comparing predicted
# loyalty points against observed values.
#
# Key observations:
# - Most points lie close to the 45-degree reference line, indicating good
#   overall agreement between predicted and actual loyalty points.
# - Prediction accuracy is strongest in the central range of the data, where
#   observations are most concentrated.
# - Dispersion around the reference line increases at higher loyalty point
#   values, suggesting reduced accuracy for extreme observations.
#
# Model evaluation:
# - The strong alignment with the reference line is consistent with the high
#   R² observed for Model A.
# - Increased spread at the upper end reflects the influence of outliers and
#   heteroskedasticity identified in earlier diagnostics.
#
# Interpretation:
# - Model A provides a good overall fit for typical customers but is less
#   precise when predicting extreme loyalty behaviour.
#
# These results highlight the strengths and limitations of the model and
# support cautious interpretation when forecasting for highly engaged customers.


mlr_df <- mlr_df %>%
  mutate(pred_A = predict(mlr_A, newdata = mlr_df))

ggplot(mlr_df, aes(x = pred_A, y = loyalty_points)) +
  geom_point(alpha = 0.55) +
  geom_abline(intercept = 0, slope = 1) +
  labs(
    title = "Model A: Predicted vs Actual Loyalty Points",
    x = "Predicted Loyalty Points",
    y = "Actual Loyalty Points"
  )

# 6.10 Diagnostic plots (assumption checks for linear regression)
# Purpose:
# Perform assumption checks for multiple linear regression to assess whether
# Model A is an appropriate representation of loyalty point behaviour and to
# identify limitations that may affect inference and forecasting.
#
# 1) Residuals vs Fitted (linearity + constant variance)
# - The residual pattern is not purely random around zero; the smooth trend is
#   clearly curved, indicating unmodelled structure (non-linearity and/or
#   omitted effects).
# - Residual dispersion increases as fitted values rise, consistent with
#   heteroskedasticity (error variance is larger for higher predicted loyalty).
# - Practical implication: Model A fits the “typical” range reasonably well but
#   struggles to capture behaviour at the extremes, where the model is most
#   uncertain and where errors are larger.
#
# 2) Normal Q–Q (residual normality)
# - Residuals align reasonably with the theoretical line in the centre, which
#   suggests approximate normality for the bulk of observations.
# - Systematic deviations occur in the tails (both lower and upper), indicating
#   heavy-tailed residuals and non-normality driven by extreme customer cases
#   (high loyalty accumulation and/or unusual predictor combinations).
# - Practical implication: Standard t-tests and confidence intervals may be
#   less reliable in the presence of heavy tails, especially for extreme values.
#
# 3) Scale–Location (homoskedasticity confirmation)
# - The upward trend in the red smooth line indicates that the magnitude of
#   residuals increases with the fitted values (variance is not constant).
# - This visually reinforces earlier evidence from the Breusch–Pagan test:
#   Model A exhibits heteroskedasticity rather than homoskedastic errors.
# - Practical implication: Coefficient estimates remain unbiased, but standard
#   errors (and therefore p-values and confidence intervals) may be distorted
#   unless robust inference is used.
#
# 4) Residuals vs Leverage (influence + high-leverage observations)
# - The majority of observations cluster at low leverage, indicating most
#   customers have typical predictor combinations.
# - A small number of observations appear at higher leverage and/or with large
#   standardized residuals (labelled points), suggesting potential influence.
# - Observations with both high leverage and large residuals can disproportionately
#   affect fitted coefficients and model diagnostics, warranting follow-up.
#
# Integrated conclusion (diagnostic summary):
# - Model A demonstrates strong overall predictive alignment (as seen in the
#   predicted vs actual plot and high R²), but the diagnostics indicate:
#     • non-linearity (curvature in residuals vs fitted),
#     • heteroskedasticity (fanning + scale–location trend),
#     • tail-driven non-normal residuals (Q–Q deviations),
#     • a small set of potentially influential observations (leverage plot).
#
# Recommended corrective actions (model reliability and business use):
# - Use heteroskedasticity-robust standard errors for inference (to protect
#   p-values and confidence intervals).
# - Consider transforming the response (e.g., log1p(loyalty_points)) and/or
#   adding non-linear terms (e.g., splines/polynomial terms) if interpretability
#   remains acceptable.
# - Investigate influential cases (e.g., Cook’s distance) to determine whether
#   they represent valid high-value customers (retain) or data quality anomalies
#   (review/clean).
# - Compare against robustness-oriented alternatives (e.g., Model B, robust
#   regression, or quantile regression) before deploying predictions for
#   high-value customer targeting.

old_par <- par(no.readonly = TRUE)
on.exit(par(old_par), add = TRUE)

par(mfrow = c(2, 2))
plot(mlr_A)


# 6.11 Influence diagnostics (Cook's distance)
# Purpose:
# Identify observations that exert disproportionate influence on the estimated
# regression coefficients and assess model sensitivity to individual data points.
#
# Reference threshold:
# - A common heuristic threshold for Cook’s distance is 4 / n, where n is the
#   sample size.
# - With n = 2000, the threshold is approximately 0.002.
#
# Key observations (Model A):
# - The largest Cook’s distance values are substantially above the heuristic
#   threshold, indicating the presence of influential observations.
# - A small set of observations (e.g. indices ~1700–1900 range) exert noticeably
#   greater influence than the majority of the data.
# - Despite this, Cook’s distance values remain well below 1, suggesting that
#   no single observation dominates the model fit.
#
# Key observations (Model B):
# - A similar pattern is observed, with a small number of influential points
#   exceeding the heuristic threshold.
# - Maximum Cook’s distance values are slightly lower than in Model A, indicating
#   reduced sensitivity to extreme observations following log transformation.
#
# Interpretation:
# - Influential observations correspond to high-leverage and/or high-residual
#   cases identified in earlier diagnostic plots.
# - These observations likely represent genuinely high-value or atypical
#   customers rather than isolated data errors.
#
# Modelling implication:
# - Model results are not driven by a single or very small number of observations,
#   supporting overall model stability.
# - However, sensitivity to influential cases reinforces the need for cautious
#   interpretation when forecasting for extreme customer profiles.
#
# Recommended follow-up:
# - Review influential observations individually to confirm data validity.
# - Compare coefficient stability with and without these cases as a robustness
#   check.
# - Prefer robustness-oriented specifications (e.g. log-transformed models or
#   robust standard errors) for operational use.


list(
  Model_A = sort(cooks.distance(mlr_A), decreasing = TRUE)[1:min(10, nobs(mlr_A))],
  Model_B = sort(cooks.distance(mlr_B), decreasing = TRUE)[1:min(10, nobs(mlr_B))],
  thresholds = c(cooks = 4 / nobs(mlr_A))
)











  

