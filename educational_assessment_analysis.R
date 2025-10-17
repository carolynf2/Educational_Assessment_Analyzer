# Educational Assessment Analysis Program
# Version 1.0
# Date: October 2, 2025
#
# This program provides comprehensive tools for analyzing educational assessments
# following Classical Test Theory and psychometric best practices.
#
# Required R version: 4.0+
#
# Author: Educational Assessment Analysis System
# License: MIT

# ============================================================================
# PACKAGE LOADING AND INSTALLATION
# ============================================================================

# Function to install and load required packages
setup_packages <- function() {
  required_packages <- c(
    "tidyverse", "psych", "ltm", "CTT",
    "ggplot2", "plotly", "patchwork",
    "rmarkdown", "knitr", "kableExtra",
    "readxl", "haven", "janitor",
    "car", "effsize", "difR"
  )

  new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]

  if(length(new_packages) > 0) {
    message("Installing missing packages: ", paste(new_packages, collapse = ", "))
    install.packages(new_packages, dependencies = TRUE)
  }

  # Load all packages
  suppressPackageStartupMessages({
    lapply(required_packages, library, character.only = TRUE)
  })

  message("All required packages loaded successfully!")
}

# ============================================================================
# MODULE 1: DATA IMPORT & VALIDATION
# ============================================================================

#' Import Assessment Data
#'
#' Imports student response data from various file formats
#'
#' @param file_path Path to the data file
#' @param file_type Type of file: "csv", "excel", "spss", "rdata"
#' @param sheet Sheet name or number (for Excel files)
#' @return A data frame containing the imported data
#' @export
import_assessment_data <- function(file_path, file_type = "csv", sheet = 1) {
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }

  data <- switch(tolower(file_type),
    "csv" = read.csv(file_path, stringsAsFactors = FALSE, na.strings = c("", "NA", "N/A")),
    "excel" = readxl::read_excel(file_path, sheet = sheet),
    "spss" = haven::read_sav(file_path),
    "rdata" = {
      load(file_path)
      get(ls()[1])
    },
    stop("Unsupported file type. Use: csv, excel, spss, or rdata")
  )

  message("Data imported successfully: ", nrow(data), " rows, ", ncol(data), " columns")
  return(as.data.frame(data))
}

#' Validate Assessment Data Structure
#'
#' Validates the structure and quality of assessment data
#'
#' @param data Data frame containing student responses
#' @param student_id_col Name of the student ID column (default: "student_id")
#' @param item_cols Vector of item column names (if NULL, auto-detect)
#' @param total_score_col Name of total score column (if exists)
#' @return List containing validation results and cleaned data
#' @export
validate_assessment_data <- function(data, student_id_col = "student_id",
                                     item_cols = NULL, total_score_col = "total_score") {

  validation_report <- list()
  issues <- character()
  warnings <- character()

  # Check if student ID column exists
  if (!(student_id_col %in% names(data))) {
    stop("Student ID column '", student_id_col, "' not found in data")
  }

  # Check for duplicate student IDs
  if (any(duplicated(data[[student_id_col]]))) {
    n_duplicates <- sum(duplicated(data[[student_id_col]]))
    issues <- c(issues, paste("Found", n_duplicates, "duplicate student IDs"))
    data <- data[!duplicated(data[[student_id_col]]), ]
  }

  # Auto-detect item columns if not specified
  if (is.null(item_cols)) {
    # Look for columns named item_1, item_2, etc. or Q1, Q2, etc.
    item_pattern <- "^(item_|Item_|Q|q)[0-9]+$"
    item_cols <- grep(item_pattern, names(data), value = TRUE)

    if (length(item_cols) == 0) {
      # Use all numeric columns except student_id and total_score
      numeric_cols <- names(data)[sapply(data, is.numeric)]
      item_cols <- setdiff(numeric_cols, c(student_id_col, total_score_col))
    }

    message("Auto-detected ", length(item_cols), " item columns")
  }

  # Validate item columns exist
  missing_cols <- item_cols[!(item_cols %in% names(data))]
  if (length(missing_cols) > 0) {
    stop("Item columns not found: ", paste(missing_cols, collapse = ", "))
  }

  # Check for missing data
  item_data <- data[, item_cols]
  missing_prop <- sum(is.na(item_data)) / (nrow(item_data) * ncol(item_data))

  if (missing_prop > 0) {
    warnings <- c(warnings, sprintf("%.1f%% of item responses are missing", missing_prop * 100))
  }

  # Check sample size
  n_students <- nrow(data)
  if (n_students < 30) {
    warnings <- c(warnings, paste("Sample size is very small (n =", n_students,
                                   "). Results may be unreliable."))
  } else if (n_students < 100) {
    warnings <- c(warnings, paste("Sample size is small (n =", n_students,
                                   "). Interpret results with caution."))
  }

  # Check if total score matches sum of items (if total_score column exists)
  if (total_score_col %in% names(data)) {
    calculated_total <- rowSums(item_data, na.rm = TRUE)
    score_mismatch <- sum(abs(data[[total_score_col]] - calculated_total) > 0.01, na.rm = TRUE)

    if (score_mismatch > 0) {
      warnings <- c(warnings, paste(score_mismatch,
                    "students have total scores that don't match sum of items"))
    }
  }

  # Identify outliers using Z-scores
  if (total_score_col %in% names(data)) {
    z_scores <- scale(data[[total_score_col]])
    n_outliers <- sum(abs(z_scores) > 3, na.rm = TRUE)
    if (n_outliers > 0) {
      warnings <- c(warnings, paste("Found", n_outliers, "potential outliers (|Z| > 3)"))
    }
  }

  # Compile validation report
  validation_report$student_id_col <- student_id_col
  validation_report$item_cols <- item_cols
  validation_report$n_students <- n_students
  validation_report$n_items <- length(item_cols)
  validation_report$missing_proportion <- missing_prop
  validation_report$issues <- issues
  validation_report$warnings <- warnings
  validation_report$data <- data
  validation_report$item_data <- item_data

  # Print report
  cat("\n=== DATA VALIDATION REPORT ===\n")
  cat("Students:", n_students, "\n")
  cat("Items:", length(item_cols), "\n")
  cat("Missing data:", sprintf("%.1f%%\n", missing_prop * 100))

  if (length(issues) > 0) {
    cat("\nISSUES FOUND:\n")
    for (issue in issues) cat("  -", issue, "\n")
  }

  if (length(warnings) > 0) {
    cat("\nWARNINGS:\n")
    for (warning in warnings) cat("  -", warning, "\n")
  }

  if (length(issues) == 0 && length(warnings) == 0) {
    cat("\nData validation passed with no issues!\n")
  }

  cat("=============================\n\n")

  return(validation_report)
}

# ============================================================================
# MODULE 2: DESCRIPTIVE STATISTICS
# ============================================================================

#' Calculate Descriptive Statistics
#'
#' Computes comprehensive descriptive statistics for test scores
#'
#' @param data Data frame or numeric vector of scores
#' @param item_cols Vector of item column names (if data is a data frame)
#' @return Data frame with descriptive statistics
#' @export
calculate_descriptive_stats <- function(data, item_cols = NULL) {

  # Extract scores
  if (is.data.frame(data)) {
    if (is.null(item_cols)) {
      stop("Please specify item_cols for data frame input")
    }
    scores <- rowSums(data[, item_cols], na.rm = TRUE)
  } else {
    scores <- data
  }

  # Remove NA values
  scores <- scores[!is.na(scores)]

  # Calculate statistics
  stats <- data.frame(
    N = length(scores),
    Mean = mean(scores),
    Median = median(scores),
    Mode = as.numeric(names(sort(table(scores), decreasing = TRUE)[1])),
    SD = sd(scores),
    Variance = var(scores),
    Min = min(scores),
    Max = max(scores),
    Range = max(scores) - min(scores),
    IQR = IQR(scores),
    Percentile_10 = quantile(scores, 0.10),
    Percentile_25 = quantile(scores, 0.25),
    Percentile_50 = quantile(scores, 0.50),
    Percentile_75 = quantile(scores, 0.75),
    Percentile_90 = quantile(scores, 0.90),
    Skewness = psych::skew(scores),
    Kurtosis = psych::kurtosi(scores)
  )

  return(stats)
}

#' Analyze Subgroup Performance
#'
#' Compares test performance across demographic subgroups
#'
#' @param data Data frame containing scores and demographic variables
#' @param score_col Name of the score column
#' @param group_col Name of the grouping variable
#' @return List containing statistics, t-test/ANOVA results, and effect sizes
#' @export
analyze_subgroups <- function(data, score_col, group_col) {

  # Remove missing values
  clean_data <- data[!is.na(data[[score_col]]) & !is.na(data[[group_col]]), ]

  # Descriptive statistics by group
  group_stats <- clean_data %>%
    group_by(!!sym(group_col)) %>%
    summarise(
      N = n(),
      Mean = mean(!!sym(score_col)),
      SD = sd(!!sym(score_col)),
      Median = median(!!sym(score_col)),
      Min = min(!!sym(score_col)),
      Max = max(!!sym(score_col))
    )

  # Statistical tests
  groups <- unique(clean_data[[group_col]])
  n_groups <- length(groups)

  results <- list(
    group_stats = group_stats,
    n_groups = n_groups
  )

  if (n_groups == 2) {
    # Independent samples t-test
    group1 <- clean_data[clean_data[[group_col]] == groups[1], score_col]
    group2 <- clean_data[clean_data[[group_col]] == groups[2], score_col]

    t_test <- t.test(group1, group2)
    cohen_d <- effsize::cohen.d(group1, group2)

    results$test_type <- "Independent t-test"
    results$t_test <- t_test
    results$effect_size <- cohen_d

  } else if (n_groups > 2) {
    # One-way ANOVA
    formula_obj <- as.formula(paste(score_col, "~", group_col))
    anova_result <- aov(formula_obj, data = clean_data)
    anova_summary <- summary(anova_result)

    # Effect size (eta-squared)
    ss_between <- anova_summary[[1]]["Sum Sq"][[1]][1]
    ss_total <- sum(anova_summary[[1]]["Sum Sq"][[1]])
    eta_squared <- ss_between / ss_total

    results$test_type <- "One-way ANOVA"
    results$anova <- anova_summary
    results$eta_squared <- eta_squared

    # Post-hoc pairwise comparisons (Tukey HSD)
    results$posthoc <- TukeyHSD(anova_result)
  }

  return(results)
}

# ============================================================================
# MODULE 3: RELIABILITY ANALYSIS
# ============================================================================

#' Calculate Cronbach's Alpha
#'
#' Computes Cronbach's alpha reliability coefficient
#'
#' @param item_data Data frame containing item responses
#' @return List containing alpha, alpha-if-item-deleted, and interpretation
#' @export
calculate_cronbach_alpha <- function(item_data) {

  # Remove rows with all NA
  item_data <- item_data[rowSums(!is.na(item_data)) > 0, ]

  # Calculate alpha using psych package
  alpha_result <- psych::alpha(item_data, check.keys = FALSE)

  # Interpretation
  alpha_value <- alpha_result$total$raw_alpha
  interpretation <- case_when(
    alpha_value >= 0.90 ~ "Excellent",
    alpha_value >= 0.80 ~ "Good",
    alpha_value >= 0.70 ~ "Acceptable",
    alpha_value >= 0.60 ~ "Questionable",
    alpha_value >= 0.50 ~ "Poor",
    TRUE ~ "Unacceptable"
  )

  # Items that reduce reliability
  alpha_if_deleted <- alpha_result$alpha.drop$raw_alpha
  problematic_items <- names(alpha_if_deleted)[alpha_if_deleted > alpha_value]

  results <- list(
    alpha = alpha_value,
    interpretation = interpretation,
    alpha_if_item_deleted = alpha_result$alpha.drop,
    problematic_items = problematic_items,
    full_results = alpha_result
  )

  cat("\n=== CRONBACH'S ALPHA RELIABILITY ===\n")
  cat("Overall Alpha:", round(alpha_value, 3), "-", interpretation, "\n")

  if (length(problematic_items) > 0) {
    cat("\nItems that reduce reliability:\n")
    for (item in problematic_items) {
      cat("  -", item, "(α without =", round(alpha_if_deleted[item], 3), ")\n")
    }
  } else {
    cat("\nNo items significantly reduce reliability.\n")
  }
  cat("====================================\n\n")

  return(results)
}

#' Calculate Split-Half Reliability
#'
#' Computes split-half reliability with Spearman-Brown correction
#'
#' @param item_data Data frame containing item responses
#' @param n_iterations Number of random splits to perform (default: 100)
#' @return List containing split-half correlations and statistics
#' @export
calculate_split_half_reliability <- function(item_data, n_iterations = 100) {

  # Odd-even split
  n_items <- ncol(item_data)
  odd_items <- seq(1, n_items, 2)
  even_items <- seq(2, n_items, 2)

  odd_scores <- rowSums(item_data[, odd_items], na.rm = TRUE)
  even_scores <- rowSums(item_data[, even_items], na.rm = TRUE)

  odd_even_cor <- cor(odd_scores, even_scores, use = "complete.obs")
  odd_even_sb <- (2 * odd_even_cor) / (1 + odd_even_cor)

  # Random splits
  random_splits <- numeric(n_iterations)

  for (i in 1:n_iterations) {
    random_half1 <- sample(1:n_items, floor(n_items/2))
    random_half2 <- setdiff(1:n_items, random_half1)

    scores1 <- rowSums(item_data[, random_half1], na.rm = TRUE)
    scores2 <- rowSums(item_data[, random_half2], na.rm = TRUE)

    r <- cor(scores1, scores2, use = "complete.obs")
    random_splits[i] <- (2 * r) / (1 + r)
  }

  results <- list(
    odd_even_correlation = odd_even_cor,
    odd_even_spearman_brown = odd_even_sb,
    random_splits_mean = mean(random_splits),
    random_splits_sd = sd(random_splits),
    random_splits_range = range(random_splits)
  )

  cat("\n=== SPLIT-HALF RELIABILITY ===\n")
  cat("Odd-Even Split:\n")
  cat("  Correlation:", round(odd_even_cor, 3), "\n")
  cat("  Spearman-Brown:", round(odd_even_sb, 3), "\n\n")
  cat("Random Splits (", n_iterations, " iterations):\n", sep="")
  cat("  Mean:", round(mean(random_splits), 3), "\n")
  cat("  SD:", round(sd(random_splits), 3), "\n")
  cat("  Range:", round(min(random_splits), 3), "-", round(max(random_splits), 3), "\n")
  cat("===============================\n\n")

  return(results)
}

#' Calculate Standard Error of Measurement
#'
#' Computes SEM and confidence intervals for observed scores
#'
#' @param scores Vector of test scores
#' @param reliability Reliability coefficient (e.g., Cronbach's alpha)
#' @param confidence_levels Vector of confidence levels (default: c(0.68, 0.95, 0.99))
#' @return Data frame with SEM and confidence intervals
#' @export
calculate_sem <- function(scores, reliability, confidence_levels = c(0.68, 0.95, 0.99)) {

  sd_scores <- sd(scores, na.rm = TRUE)
  sem <- sd_scores * sqrt(1 - reliability)

  # Z-scores for confidence levels
  z_scores <- qnorm((1 + confidence_levels) / 2)

  results <- data.frame(
    Confidence_Level = paste0(confidence_levels * 100, "%"),
    Z_Score = round(z_scores, 2),
    Margin_of_Error = round(z_scores * sem, 2),
    SEM = round(sem, 2)
  )

  cat("\n=== STANDARD ERROR OF MEASUREMENT ===\n")
  cat("SEM:", round(sem, 2), "\n\n")
  cat("Confidence Intervals:\n")
  print(results, row.names = FALSE)
  cat("======================================\n\n")

  return(list(SEM = sem, confidence_intervals = results))
}

# ============================================================================
# MODULE 4: ITEM ANALYSIS
# ============================================================================

#' Calculate Item Difficulty (P-value)
#'
#' Computes the proportion of students answering each item correctly
#'
#' @param item_data Data frame containing dichotomous item responses (0/1)
#' @return Data frame with item difficulty statistics
#' @export
calculate_item_difficulty <- function(item_data) {

  difficulty <- colMeans(item_data, na.rm = TRUE)

  classification <- case_when(
    difficulty > 0.90 ~ "Very Easy",
    difficulty > 0.70 ~ "Easy",
    difficulty >= 0.30 ~ "Medium",
    difficulty >= 0.10 ~ "Hard",
    TRUE ~ "Very Hard"
  )

  recommendation <- case_when(
    difficulty >= 0.30 & difficulty <= 0.70 ~ "Keep",
    difficulty > 0.90 | difficulty < 0.10 ~ "Review/Revise",
    TRUE ~ "Consider revising"
  )

  results <- data.frame(
    Item = names(item_data),
    P_Value = round(difficulty, 3),
    Classification = classification,
    Recommendation = recommendation
  )

  return(results)
}

#' Calculate Item Discrimination
#'
#' Computes point-biserial correlations and discrimination indices
#'
#' @param item_data Data frame containing dichotomous item responses (0/1)
#' @param total_scores Vector of total test scores (optional, will calculate if not provided)
#' @return Data frame with discrimination statistics
#' @export
calculate_item_discrimination <- function(item_data, total_scores = NULL) {

  if (is.null(total_scores)) {
    total_scores <- rowSums(item_data, na.rm = TRUE)
  }

  # Point-biserial correlation
  pb_correlations <- sapply(item_data, function(item) {
    cor(item, total_scores, use = "complete.obs")
  })

  # Upper-lower 27% discrimination index
  n <- length(total_scores)
  n_group <- floor(0.27 * n)

  sorted_indices <- order(total_scores, decreasing = TRUE)
  upper_group <- sorted_indices[1:n_group]
  lower_group <- sorted_indices[(n - n_group + 1):n]

  disc_index <- sapply(item_data, function(item) {
    p_upper <- mean(item[upper_group], na.rm = TRUE)
    p_lower <- mean(item[lower_group], na.rm = TRUE)
    return(p_upper - p_lower)
  })

  # Classification
  quality <- case_when(
    pb_correlations >= 0.40 ~ "Excellent",
    pb_correlations >= 0.30 ~ "Good",
    pb_correlations >= 0.20 ~ "Acceptable",
    pb_correlations >= 0.00 ~ "Poor",
    TRUE ~ "Problematic (negative)"
  )

  recommendation <- case_when(
    pb_correlations < 0.00 ~ "Remove or major revision",
    pb_correlations < 0.20 ~ "Revise",
    TRUE ~ "Keep"
  )

  results <- data.frame(
    Item = names(item_data),
    Point_Biserial = round(pb_correlations, 3),
    Discrimination_Index = round(disc_index, 3),
    Quality = quality,
    Recommendation = recommendation
  )

  return(results)
}

#' Comprehensive Item Analysis
#'
#' Performs complete item analysis including difficulty and discrimination
#'
#' @param item_data Data frame containing dichotomous item responses (0/1)
#' @param total_scores Vector of total test scores (optional)
#' @return Data frame with comprehensive item statistics
#' @export
comprehensive_item_analysis <- function(item_data, total_scores = NULL) {

  if (is.null(total_scores)) {
    total_scores <- rowSums(item_data, na.rm = TRUE)
  }

  difficulty_results <- calculate_item_difficulty(item_data)
  discrimination_results <- calculate_item_discrimination(item_data, total_scores)

  # Combine results
  combined <- merge(difficulty_results, discrimination_results, by = "Item")

  # Overall recommendation
  combined$Overall_Recommendation <- with(combined, {
    case_when(
      Point_Biserial < 0 ~ "REMOVE - Negative discrimination",
      Point_Biserial < 0.20 & (P_Value < 0.10 | P_Value > 0.90) ~ "REVISE - Poor discrimination and extreme difficulty",
      Point_Biserial < 0.20 ~ "REVISE - Poor discrimination",
      P_Value < 0.10 | P_Value > 0.90 ~ "REVIEW - Extreme difficulty",
      TRUE ~ "RETAIN - Acceptable quality"
    )
  })

  return(combined)
}

#' Distractor Analysis for Multiple Choice Items
#'
#' Analyzes the effectiveness of distractors in multiple choice items
#'
#' @param responses Data frame with student responses (letters A, B, C, D, etc.)
#' @param correct_answers Vector of correct answers for each item
#' @param total_scores Vector of total test scores
#' @param quartile_split Proportion for upper/lower groups (default: 0.27)
#' @return List containing distractor analysis for each item
#' @export
analyze_distractors <- function(responses, correct_answers, total_scores, quartile_split = 0.27) {

  n <- length(total_scores)
  n_group <- floor(quartile_split * n)

  sorted_indices <- order(total_scores, decreasing = TRUE)
  upper_group <- sorted_indices[1:n_group]
  lower_group <- sorted_indices[(n - n_group + 1):n]

  results <- list()

  for (item_name in names(responses)) {
    item_responses <- responses[[item_name]]
    correct_answer <- correct_answers[item_name]

    # Overall selection frequency
    overall_freq <- table(item_responses)
    overall_prop <- prop.table(overall_freq)

    # Upper group selection
    upper_freq <- table(item_responses[upper_group])
    upper_prop <- prop.table(upper_freq)

    # Lower group selection
    lower_freq <- table(item_responses[lower_group])
    lower_prop <- prop.table(lower_freq)

    # Combine into data frame
    options <- sort(unique(item_responses))
    distractor_df <- data.frame(
      Option = options,
      Overall_N = as.numeric(overall_freq[as.character(options)]),
      Overall_Pct = round(as.numeric(overall_prop[as.character(options)]) * 100, 1),
      Upper_Pct = round(as.numeric(upper_prop[as.character(options)]) * 100, 1),
      Lower_Pct = round(as.numeric(lower_prop[as.character(options)]) * 100, 1),
      Is_Correct = options == correct_answer
    )

    distractor_df$Upper_Pct[is.na(distractor_df$Upper_Pct)] <- 0
    distractor_df$Lower_Pct[is.na(distractor_df$Lower_Pct)] <- 0

    # Effectiveness
    distractor_df$Effectiveness <- with(distractor_df, {
      case_when(
        Is_Correct ~ "Correct Answer",
        Overall_Pct < 5 ~ "Non-functional (< 5%)",
        Upper_Pct > Lower_Pct ~ "Problematic (attracts high scorers)",
        Lower_Pct > Upper_Pct ~ "Good distractor",
        TRUE ~ "Neutral"
      )
    })

    results[[item_name]] <- distractor_df
  }

  return(results)
}

# ============================================================================
# MODULE 5: VISUALIZATION ENGINE
# ============================================================================

#' Plot Score Distribution
#'
#' Creates a histogram with normal curve overlay
#'
#' @param scores Vector of test scores
#' @param title Plot title
#' @param bins Number of bins for histogram
#' @return ggplot object
#' @export
plot_score_distribution <- function(scores, title = "Score Distribution", bins = 30) {

  scores_df <- data.frame(scores = scores)

  p <- ggplot(scores_df, aes(x = scores)) +
    geom_histogram(aes(y = after_stat(density)), bins = bins,
                   fill = "steelblue", color = "white", alpha = 0.7) +
    geom_density(color = "darkblue", linewidth = 1) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(scores, na.rm = TRUE),
                             sd = sd(scores, na.rm = TRUE)),
                  color = "red", linewidth = 1, linetype = "dashed") +
    labs(title = title,
         x = "Score",
         y = "Density") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14))

  return(p)
}

#' Plot Subgroup Comparison
#'
#' Creates box plots comparing scores across groups
#'
#' @param data Data frame with scores and grouping variable
#' @param score_col Name of score column
#' @param group_col Name of grouping column
#' @param title Plot title
#' @return ggplot object
#' @export
plot_subgroup_comparison <- function(data, score_col, group_col, title = "Subgroup Comparison") {

  p <- ggplot(data, aes(x = !!sym(group_col), y = !!sym(score_col), fill = !!sym(group_col))) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(width = 0.2, alpha = 0.3, size = 1) +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "red") +
    labs(title = title,
         x = group_col,
         y = "Score") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14),
          legend.position = "none")

  return(p)
}

#' Plot Item Difficulty-Discrimination
#'
#' Creates scatter plot of item difficulty vs discrimination
#'
#' @param item_analysis_df Data frame from comprehensive_item_analysis()
#' @param title Plot title
#' @return ggplot object
#' @export
plot_item_difficulty_discrimination <- function(item_analysis_df,
                                                title = "Item Difficulty vs Discrimination") {

  p <- ggplot(item_analysis_df, aes(x = P_Value, y = Point_Biserial, label = Item)) +
    geom_point(aes(color = Quality), size = 3, alpha = 0.7) +
    geom_text(hjust = -0.1, vjust = -0.1, size = 3) +
    geom_hline(yintercept = 0.20, linetype = "dashed", color = "red") +
    geom_vline(xintercept = c(0.30, 0.70), linetype = "dashed", color = "blue") +
    scale_color_manual(values = c("Excellent" = "darkgreen",
                                  "Good" = "green",
                                  "Acceptable" = "orange",
                                  "Poor" = "red",
                                  "Problematic (negative)" = "darkred")) +
    labs(title = title,
         x = "Item Difficulty (P-value)",
         y = "Item Discrimination (Point-Biserial)",
         caption = "Dashed lines: discrimination threshold (0.20), optimal difficulty range (0.30-0.70)") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14))

  return(p)
}

#' Create Comprehensive Dashboard
#'
#' Creates a multi-panel dashboard with key metrics
#'
#' @param scores Vector of test scores
#' @param item_data Data frame with item responses
#' @param item_analysis_df Data frame from comprehensive_item_analysis()
#' @return Combined ggplot object using patchwork
#' @export
create_assessment_dashboard <- function(scores, item_data, item_analysis_df) {

  # Score distribution
  p1 <- plot_score_distribution(scores, "Score Distribution")

  # Q-Q plot for normality
  scores_df <- data.frame(scores = scores)
  p2 <- ggplot(scores_df, aes(sample = scores)) +
    stat_qq() +
    stat_qq_line(color = "red") +
    labs(title = "Q-Q Plot for Normality", x = "Theoretical Quantiles", y = "Sample Quantiles") +
    theme_minimal()

  # Item difficulty-discrimination
  p3 <- plot_item_difficulty_discrimination(item_analysis_df)

  # Item difficulty distribution
  p4 <- ggplot(item_analysis_df, aes(x = P_Value)) +
    geom_histogram(bins = 20, fill = "steelblue", color = "white") +
    geom_vline(xintercept = c(0.30, 0.70), linetype = "dashed", color = "red") +
    labs(title = "Distribution of Item Difficulty", x = "P-value", y = "Count") +
    theme_minimal()

  # Combine plots
  combined <- (p1 | p2) / (p3 | p4) +
    plot_annotation(title = "Assessment Analysis Dashboard",
                    theme = theme(plot.title = element_text(size = 16, face = "bold")))

  return(combined)
}

# ============================================================================
# MODULE 6: REPORTING SYSTEM
# ============================================================================

#' Generate Executive Summary Report
#'
#' Creates a comprehensive assessment report
#'
#' @param validation_results Output from validate_assessment_data()
#' @param descriptive_stats Output from calculate_descriptive_stats()
#' @param reliability_results Output from calculate_cronbach_alpha()
#' @param item_analysis Output from comprehensive_item_analysis()
#' @return Character string with formatted report
#' @export
generate_executive_summary <- function(validation_results, descriptive_stats,
                                       reliability_results, item_analysis) {

  report <- paste0(
    "\n",
    "═══════════════════════════════════════════════════════════════\n",
    "           EDUCATIONAL ASSESSMENT ANALYSIS REPORT\n",
    "═══════════════════════════════════════════════════════════════\n\n",

    "ASSESSMENT OVERVIEW\n",
    "-------------------------------------------------------------------\n",
    "Number of Students:      ", validation_results$n_students, "\n",
    "Number of Items:         ", validation_results$n_items, "\n",
    "Missing Data:            ", sprintf("%.1f%%", validation_results$missing_proportion * 100), "\n\n",

    "SCORE STATISTICS\n",
    "-------------------------------------------------------------------\n",
    "Mean Score:              ", round(descriptive_stats$Mean, 2), "\n",
    "Median Score:            ", round(descriptive_stats$Median, 2), "\n",
    "Standard Deviation:      ", round(descriptive_stats$SD, 2), "\n",
    "Score Range:             ", descriptive_stats$Min, " - ", descriptive_stats$Max, "\n",
    "Skewness:                ", round(descriptive_stats$Skewness, 2),
    ifelse(abs(descriptive_stats$Skewness) < 0.5, " (approximately normal)",
           ifelse(descriptive_stats$Skewness > 0, " (positively skewed)", " (negatively skewed)")), "\n\n",

    "RELIABILITY ANALYSIS\n",
    "-------------------------------------------------------------------\n",
    "Cronbach's Alpha:        ", round(reliability_results$alpha, 3),
    " (", reliability_results$interpretation, ")\n",
    "Interpretation:          ",
    ifelse(reliability_results$alpha >= 0.70,
           "Test reliability is acceptable for decision-making.",
           "Test reliability is below acceptable standards. Consider revision."), "\n\n",

    "ITEM QUALITY SUMMARY\n",
    "-------------------------------------------------------------------\n",
    "Total Items Analyzed:    ", nrow(item_analysis), "\n"
  )

  # Item quality breakdown
  n_retain <- sum(grepl("RETAIN", item_analysis$Overall_Recommendation))
  n_review <- sum(grepl("REVIEW", item_analysis$Overall_Recommendation))
  n_revise <- sum(grepl("REVISE", item_analysis$Overall_Recommendation))
  n_remove <- sum(grepl("REMOVE", item_analysis$Overall_Recommendation))

  report <- paste0(report,
    "  - Retain (Good):       ", n_retain, " (", round(n_retain/nrow(item_analysis)*100, 1), "%)\n",
    "  - Review:              ", n_review, " (", round(n_review/nrow(item_analysis)*100, 1), "%)\n",
    "  - Revise:              ", n_revise, " (", round(n_revise/nrow(item_analysis)*100, 1), "%)\n",
    "  - Remove:              ", n_remove, " (", round(n_remove/nrow(item_analysis)*100, 1), "%)\n\n"
  )

  # Key recommendations
  report <- paste0(report,
    "KEY RECOMMENDATIONS\n",
    "-------------------------------------------------------------------\n"
  )

  if (reliability_results$alpha < 0.70) {
    report <- paste0(report,
      "1. CRITICAL: Test reliability is below acceptable standards.\n",
      "   Consider adding more items or revising existing ones.\n\n")
  }

  if (n_remove > 0) {
    problematic_items <- item_analysis$Item[grepl("REMOVE", item_analysis$Overall_Recommendation)]
    report <- paste0(report,
      "2. Remove or substantially revise these items with negative\n",
      "   discrimination: ", paste(problematic_items, collapse = ", "), "\n\n")
  }

  if (n_revise > 0) {
    report <- paste0(report,
      "3. Review and revise ", n_revise, " items with poor discrimination\n",
      "   or extreme difficulty levels.\n\n")
  }

  # Item difficulty distribution
  very_easy <- sum(item_analysis$P_Value > 0.90)
  very_hard <- sum(item_analysis$P_Value < 0.10)

  if (very_easy > 0 || very_hard > 0) {
    report <- paste0(report,
      "4. Difficulty balance issues detected:\n",
      "   - Very easy items (p > 0.90): ", very_easy, "\n",
      "   - Very hard items (p < 0.10): ", very_hard, "\n",
      "   Consider adjusting difficulty for better discrimination.\n\n")
  }

  if (abs(descriptive_stats$Skewness) > 1) {
    report <- paste0(report,
      "5. Score distribution is significantly skewed.\n",
      "   This may indicate the test is too easy or too difficult\n",
      "   for the target population.\n\n")
  }

  report <- paste0(report,
    "═══════════════════════════════════════════════════════════════\n",
    "End of Executive Summary\n",
    "═══════════════════════════════════════════════════════════════\n"
  )

  return(report)
}

#' Save Complete Analysis Report
#'
#' Saves all analysis results to an HTML file
#'
#' @param output_file Path for output HTML file
#' @param validation_results Validation results
#' @param descriptive_stats Descriptive statistics
#' @param reliability_results Reliability analysis
#' @param item_analysis Item analysis results
#' @param plots List of ggplot objects
#' @export
save_html_report <- function(output_file, validation_results, descriptive_stats,
                             reliability_results, item_analysis, plots = NULL) {

  # Create HTML content
  html_content <- paste0(
    "<!DOCTYPE html>\n",
    "<html>\n",
    "<head>\n",
    "  <title>Assessment Analysis Report</title>\n",
    "  <style>\n",
    "    body { font-family: Arial, sans-serif; margin: 40px; background-color: #f5f5f5; }\n",
    "    .container { background-color: white; padding: 30px; border-radius: 8px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }\n",
    "    h1 { color: #2c3e50; border-bottom: 3px solid #3498db; padding-bottom: 10px; }\n",
    "    h2 { color: #34495e; margin-top: 30px; border-bottom: 2px solid #95a5a6; padding-bottom: 5px; }\n",
    "    h3 { color: #7f8c8d; }\n",
    "    table { border-collapse: collapse; width: 100%; margin: 20px 0; }\n",
    "    th { background-color: #3498db; color: white; padding: 12px; text-align: left; }\n",
    "    td { padding: 10px; border-bottom: 1px solid #ddd; }\n",
    "    tr:hover { background-color: #f5f5f5; }\n",
    "    .metric { display: inline-block; margin: 10px 20px 10px 0; }\n",
    "    .metric-label { font-weight: bold; color: #555; }\n",
    "    .metric-value { font-size: 1.2em; color: #2c3e50; }\n",
    "    .alert { padding: 15px; margin: 20px 0; border-radius: 4px; }\n",
    "    .alert-success { background-color: #d4edda; border-left: 4px solid #28a745; }\n",
    "    .alert-warning { background-color: #fff3cd; border-left: 4px solid #ffc107; }\n",
    "    .alert-danger { background-color: #f8d7da; border-left: 4px solid #dc3545; }\n",
    "  </style>\n",
    "</head>\n",
    "<body>\n",
    "<div class='container'>\n",
    "  <h1>Educational Assessment Analysis Report</h1>\n",
    "  <p><strong>Generated:</strong> ", Sys.time(), "</p>\n"
  )

  # Add summary statistics
  html_content <- paste0(html_content,
    "  <h2>Assessment Overview</h2>\n",
    "  <div class='metric'><span class='metric-label'>Students:</span> ",
    "    <span class='metric-value'>", validation_results$n_students, "</span></div>\n",
    "  <div class='metric'><span class='metric-label'>Items:</span> ",
    "    <span class='metric-value'>", validation_results$n_items, "</span></div>\n",
    "  <div class='metric'><span class='metric-label'>Mean Score:</span> ",
    "    <span class='metric-value'>", round(descriptive_stats$Mean, 2), "</span></div>\n",
    "  <div class='metric'><span class='metric-label'>Cronbach's Alpha:</span> ",
    "    <span class='metric-value'>", round(reliability_results$alpha, 3), "</span></div>\n"
  )

  # Add reliability alert
  if (reliability_results$alpha >= 0.80) {
    alert_class <- "alert-success"
    alert_msg <- "Test reliability is good."
  } else if (reliability_results$alpha >= 0.70) {
    alert_class <- "alert-warning"
    alert_msg <- "Test reliability is acceptable."
  } else {
    alert_class <- "alert-danger"
    alert_msg <- "Test reliability is below acceptable standards. Consider revision."
  }

  html_content <- paste0(html_content,
    "  <div class='alert ", alert_class, "'>", alert_msg, "</div>\n"
  )

  # Add item analysis table
  html_content <- paste0(html_content,
    "  <h2>Item Analysis</h2>\n",
    "  <table>\n",
    "    <tr><th>Item</th><th>Difficulty</th><th>Discrimination</th>",
    "    "<th>Quality</th><th>Recommendation</th></tr>\n"
  )

  for (i in 1:nrow(item_analysis)) {
    html_content <- paste0(html_content,
      "    <tr>\n",
      "      <td>", item_analysis$Item[i], "</td>\n",
      "      <td>", round(item_analysis$P_Value[i], 3), "</td>\n",
      "      <td>", round(item_analysis$Point_Biserial[i], 3), "</td>\n",
      "      <td>", item_analysis$Quality[i], "</td>\n",
      "      <td>", item_analysis$Overall_Recommendation[i], "</td>\n",
      "    </tr>\n"
    )
  }

  html_content <- paste0(html_content,
    "  </table>\n",
    "</div>\n",
    "</body>\n",
    "</html>"
  )

  # Write to file
  writeLines(html_content, output_file)
  message("Report saved to: ", output_file)
}

# ============================================================================
# MAIN WORKFLOW FUNCTION
# ============================================================================

#' Run Complete Assessment Analysis
#'
#' Executes a complete assessment analysis workflow
#'
#' @param file_path Path to assessment data file
#' @param file_type Type of file ("csv", "excel", "spss", "rdata")
#' @param student_id_col Name of student ID column
#' @param item_cols Vector of item column names (NULL for auto-detection)
#' @param output_dir Directory for saving results
#' @param generate_plots Whether to generate visualizations (default: TRUE)
#' @return List containing all analysis results
#' @export
run_complete_analysis <- function(file_path, file_type = "csv",
                                  student_id_col = "student_id",
                                  item_cols = NULL, output_dir = ".",
                                  generate_plots = TRUE) {

  cat("\n╔════════════════════════════════════════════════════════════╗\n")
  cat("║     EDUCATIONAL ASSESSMENT ANALYSIS SYSTEM v1.0            ║\n")
  cat("╚════════════════════════════════════════════════════════════╝\n\n")

  # Step 1: Import data
  cat("Step 1: Importing data...\n")
  data <- import_assessment_data(file_path, file_type)

  # Step 2: Validate data
  cat("\nStep 2: Validating data...\n")
  validation <- validate_assessment_data(data, student_id_col, item_cols)

  item_cols <- validation$item_cols
  item_data <- validation$item_data

  # Step 3: Calculate scores
  cat("\nStep 3: Calculating total scores...\n")
  total_scores <- rowSums(item_data, na.rm = TRUE)

  # Step 4: Descriptive statistics
  cat("\nStep 4: Computing descriptive statistics...\n")
  desc_stats <- calculate_descriptive_stats(data, item_cols)
  print(desc_stats)

  # Step 5: Reliability analysis
  cat("\nStep 5: Analyzing reliability...\n")
  reliability <- calculate_cronbach_alpha(item_data)
  split_half <- calculate_split_half_reliability(item_data)
  sem <- calculate_sem(total_scores, reliability$alpha)

  # Step 6: Item analysis
  cat("\nStep 6: Performing item analysis...\n")
  item_analysis <- comprehensive_item_analysis(item_data, total_scores)
  cat("\nItem Analysis Results:\n")
  print(item_analysis, row.names = FALSE)

  # Step 7: Generate executive summary
  cat("\nStep 7: Generating executive summary...\n")
  summary_report <- generate_executive_summary(validation, desc_stats,
                                                reliability, item_analysis)
  cat(summary_report)

  # Step 8: Create visualizations
  plots <- list()
  if (generate_plots) {
    cat("\nStep 8: Creating visualizations...\n")

    plots$score_dist <- plot_score_distribution(total_scores)
    plots$item_analysis <- plot_item_difficulty_discrimination(item_analysis)
    plots$dashboard <- create_assessment_dashboard(total_scores, item_data, item_analysis)

    # Save plots
    ggsave(file.path(output_dir, "score_distribution.png"), plots$score_dist,
           width = 8, height = 6, dpi = 300)
    ggsave(file.path(output_dir, "item_analysis.png"), plots$item_analysis,
           width = 10, height = 7, dpi = 300)
    ggsave(file.path(output_dir, "dashboard.png"), plots$dashboard,
           width = 14, height = 10, dpi = 300)

    cat("Plots saved to:", output_dir, "\n")
  }

  # Step 9: Save HTML report
  cat("\nStep 9: Saving HTML report...\n")
  report_file <- file.path(output_dir, "assessment_report.html")
  save_html_report(report_file, validation, desc_stats, reliability,
                   item_analysis, plots)

  # Compile all results
  results <- list(
    data = data,
    validation = validation,
    descriptive_stats = desc_stats,
    reliability = reliability,
    split_half = split_half,
    sem = sem,
    item_analysis = item_analysis,
    total_scores = total_scores,
    plots = plots,
    summary_report = summary_report
  )

  cat("\n╔════════════════════════════════════════════════════════════╗\n")
  cat("║              ANALYSIS COMPLETED SUCCESSFULLY!              ║\n")
  cat("╚════════════════════════════════════════════════════════════╝\n\n")

  return(invisible(results))
}

# ============================================================================
# EXAMPLE USAGE AND DEMO DATA GENERATOR
# ============================================================================

#' Generate Example Assessment Data
#'
#' Creates synthetic assessment data for testing and demonstration
#'
#' @param n_students Number of students (default: 200)
#' @param n_items Number of test items (default: 25)
#' @param mean_ability Mean ability level (default: 0.7)
#' @param sd_ability Standard deviation of ability (default: 0.15)
#' @param seed Random seed for reproducibility
#' @return Data frame with student responses
#' @export
generate_example_data <- function(n_students = 200, n_items = 25,
                                  mean_ability = 0.7, sd_ability = 0.15,
                                  seed = 12345) {
  set.seed(seed)

  # Generate student abilities
  abilities <- rnorm(n_students, mean = mean_ability, sd = sd_ability)
  abilities <- pmax(0, pmin(1, abilities))  # Constrain to [0, 1]

  # Generate item difficulties
  item_difficulties <- runif(n_items, 0.2, 0.8)

  # Generate responses based on simple IRT-like model
  responses <- matrix(0, nrow = n_students, ncol = n_items)

  for (i in 1:n_students) {
    for (j in 1:n_items) {
      prob_correct <- plogis(2.5 * (abilities[i] - item_difficulties[j]))
      responses[i, j] <- rbinom(1, 1, prob_correct)
    }
  }

  # Create data frame
  df <- data.frame(
    student_id = paste0("S", sprintf("%04d", 1:n_students)),
    responses
  )

  colnames(df)[2:(n_items + 1)] <- paste0("item_", 1:n_items)

  # Add total score
  df$total_score <- rowSums(df[, 2:(n_items + 1)])

  # Add some demographic variables
  df$gender <- sample(c("M", "F"), n_students, replace = TRUE)
  df$grade_level <- sample(9:12, n_students, replace = TRUE)
  df$special_education <- sample(c("Yes", "No"), n_students, replace = TRUE, prob = c(0.12, 0.88))

  return(df)
}

# ============================================================================
# INITIALIZATION MESSAGE
# ============================================================================

cat("\n")
cat("╔═══════════════════════════════════════════════════════════════╗\n")
cat("║  Educational Assessment Analysis System v1.0                  ║\n")
cat("║  Comprehensive Psychometric Analysis for K-12 and Higher Ed  ║\n")
cat("╚═══════════════════════════════════════════════════════════════╝\n\n")

cat("System loaded successfully!\n\n")

cat("Quick Start Guide:\n")
cat("------------------\n")
cat("1. Install packages: setup_packages()\n")
cat("2. Generate demo data: demo_data <- generate_example_data()\n")
cat("3. Save demo data: write.csv(demo_data, 'demo_assessment.csv', row.names=FALSE)\n")
cat("4. Run analysis: results <- run_complete_analysis('demo_assessment.csv')\n\n")

cat("For help with any function, use: ?function_name\n")
cat("Example: ?run_complete_analysis\n\n")

cat("═══════════════════════════════════════════════════════════════\n\n")
