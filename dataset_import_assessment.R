# ============================================================================
# DATASET IMPORT & QUALITY ASSESSMENT
# Purpose: Load data, assess quality, visualize missing patterns
# ============================================================================

library(tidyverse)
library(VIM)        
library(naniar)
library(gridExtra)  # For combining plots
library(scales)     # For percentage formatting

# Load the dataset
grades <- read.csv("grades.csv", stringsAsFactors = FALSE)

# ============================================================================
# 1. BASIC DATASET INFORMATION
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║           DATASET DIMENSIONS & STRUCTURE                       ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Dataset Dimensions:\n")
cat("  • Rows (observations):", nrow(grades), "\n")
cat("  • Columns (variables):", ncol(grades), "\n")
cat("  • Total data points:", nrow(grades) * ncol(grades), "\n\n")

cat("Variables in Dataset:\n")
print(names(grades))
cat("\n")

cat("Data Structure:\n")
str(grades)
cat("\n")

cat("First 10 Observations:\n")
print(head(grades, 10))
cat("\n")

cat("Summary Statistics:\n")
print(summary(grades))
cat("\n")

# ============================================================================
# 2. MISSING DATA ANALYSIS
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║                 MISSING DATA ANALYSIS                          ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# Calculate missing values
missing_counts <- colSums(is.na(grades))
missing_percent <- round(100 * missing_counts / nrow(grades), 2)
missing_summary <- data.frame(
  Variable = names(missing_counts),
  Missing_Count = missing_counts,
  Missing_Percent = paste0(missing_percent, "%"),
  Complete_Count = nrow(grades) - missing_counts
) %>%
  arrange(desc(missing_counts))

cat("Missing Values by Variable:\n")
print(missing_summary, row.names = FALSE)
cat("\n")

# Overall missing data
total_missing <- sum(is.na(grades))
total_cells <- nrow(grades) * ncol(grades)
cat("Overall Missing Data:\n")
cat("  • Total missing values:", total_missing, "\n")
cat("  • Percentage of all data:", round(100 * total_missing / total_cells, 2), "%\n\n")

# Rows with missing data
rows_with_missing <- sum(!complete.cases(grades))
complete_rows <- nrow(grades) - rows_with_missing
cat("Complete vs Incomplete Cases:\n")
cat("  • Complete rows:", complete_rows, 
    paste0("(", round(100 * complete_rows / nrow(grades), 1), "%)"), "\n")
cat("  • Rows with any missing data:", rows_with_missing, 
    paste0("(", round(100 * rows_with_missing / nrow(grades), 1), "%)"), "\n\n")

# ============================================================================
# 3. MISSING DATA PATTERNS
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║              MISSING DATA PATTERNS ANALYSIS                    ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# Check correlation of missingness
missing_pattern <- grades %>%
  mutate(
    Missing_Midterm = is.na(Midterm),
    Missing_Final = is.na(Final),
    Missing_Attendance = is.na(Attendance),
    Missing_Department = is.na(Department)
  )

both_exams <- sum(missing_pattern$Missing_Midterm & missing_pattern$Missing_Final)
midterm_only <- sum(missing_pattern$Missing_Midterm & !missing_pattern$Missing_Final)
final_only <- sum(!missing_pattern$Missing_Midterm & missing_pattern$Missing_Final)

cat("Exam Missing Patterns:\n")
cat("  • Missing BOTH Midterm AND Final:", both_exams, "\n")
cat("  • Missing Midterm ONLY:", midterm_only, "\n")
cat("  • Missing Final ONLY:", final_only, "\n\n")

# Missing by Letter Grade
cat("Missing Data by Letter Grade:\n")
missing_by_grade <- grades %>%
  group_by(LetterGrade) %>%
  summarise(
    Count = n(),
    Missing_Midterm = sum(is.na(Midterm)),
    Pct_Miss_Midterm = round(100 * sum(is.na(Midterm)) / n(), 1),
    Missing_Final = sum(is.na(Final)),
    Pct_Miss_Final = round(100 * sum(is.na(Final)) / n(), 1),
    Missing_Attendance = sum(is.na(Attendance)),
    Pct_Miss_Attendance = round(100 * sum(is.na(Attendance)) / n(), 1),
    .groups = 'drop'
  ) %>%
  arrange(desc(Count))

print(missing_by_grade)
cat("\n")

# ============================================================================
# 4. SPECIAL GRADE CATEGORIES (FZ, FX, W)
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║           SPECIAL GRADE CATEGORIES ANALYSIS                    ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

fz_count <- sum(grades$LetterGrade == "FZ", na.rm = TRUE)
fx_count <- sum(grades$LetterGrade == "FX", na.rm = TRUE)
w_count <- sum(grades$LetterGrade == "W", na.rm = TRUE)

cat("Special Grade Frequencies:\n")
cat("  • FZ (failed attendance/performance):", fz_count, 
    paste0("(", round(100 * fz_count / nrow(grades), 2), "%)"), "\n")
cat("  • FX (failed, no-show at final):", fx_count, 
    paste0("(", round(100 * fx_count / nrow(grades), 2), "%)"), "\n")
cat("  • W (withdrawn):", w_count, 
    paste0("(", round(100 * w_count / nrow(grades), 2), "%)"), "\n\n")

special_grades <- grades %>%
  filter(LetterGrade %in% c("FZ", "FX", "W"))

if(nrow(special_grades) > 0) {
  cat("Missing Data in Special Grade Categories:\n")
  special_missing <- special_grades %>%
    group_by(LetterGrade) %>%
    summarise(
      Total = n(),
      Missing_Midterm = sum(is.na(Midterm)),
      Missing_Final = sum(is.na(Final)),
      Missing_Attendance = sum(is.na(Attendance)),
      Missing_Department = sum(is.na(Department)),
      .groups = 'drop'
    )
  print(special_missing)
  cat("\n")
}

# ============================================================================
# 5. MISSING DATA VISUALIZATIONS
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║            GENERATING MISSING DATA VISUALIZATIONS              ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# VIM aggregation plot
cat("Generating VIM aggregation plot...\n")
aggr_plot <- aggr(grades, 
                  col = c('navyblue','red'), 
                  numbers = TRUE, 
                  sortVars = TRUE, 
                  labels = names(grades), 
                  cex.axis = 0.7, 
                  gap = 3, 
                  ylab = c("Histogram of missing data", "Pattern"),
                  main = "Missing Data Pattern Analysis")

# Naniar missing data plot
cat("Generating naniar variable plot...\n")
print(
  gg_miss_var(grades, show_pct = TRUE) +
    labs(title = "Missing Data by Variable",
         y = "Variable",
         x = "Number of Missing Values") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
)

# ============================================================================
# 6. SUMMARY VISUALIZATIONS
# ============================================================================

cat("\n╔════════════════════════════════════════════════════════════════╗\n")
cat("║          COMPREHENSIVE SUMMARY VISUALIZATIONS                  ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# VISUALIZATION 1: Data Quality Dashboard
cat("Creating Data Quality Dashboard...\n")

# Prepare data for completeness visualization
completeness_data <- data.frame(
  Variable = names(grades),
  Complete = sapply(grades, function(x) sum(!is.na(x))),
  Missing = sapply(grades, function(x) sum(is.na(x)))
) %>%
  pivot_longer(cols = c(Complete, Missing), 
               names_to = "Status", 
               values_to = "Count") %>%
  mutate(Percentage = Count / nrow(grades) * 100)

p1 <- ggplot(completeness_data, aes(x = reorder(Variable, -Count), 
                                     y = Count, fill = Status)) +
  geom_bar(stat = "identity", position = "stack") +
  geom_text(aes(label = ifelse(Status == "Missing" & Count > 0, 
                                paste0(round(Percentage, 1), "%"), "")),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold", size = 3) +
  scale_fill_manual(values = c("Complete" = "#2ecc71", "Missing" = "#e74c3c")) +
  labs(title = "Data Completeness by Variable",
       x = "Variable",
       y = "Count",
       fill = "Status") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold", hjust = 0.5),
        legend.position = "bottom")

# Grade distribution
p2 <- grades %>%
  count(LetterGrade) %>%
  mutate(LetterGrade = fct_reorder(LetterGrade, n)) %>%
  ggplot(aes(x = LetterGrade, y = n, fill = LetterGrade %in% c("FZ", "FX", "W"))) +
  geom_col() +
  geom_text(aes(label = n), hjust = -0.2, size = 3) +
  scale_fill_manual(values = c("FALSE" = "#3498db", "TRUE" = "#e74c3c"),
                    labels = c("Regular Grades", "Special Categories"),
                    name = "Grade Type") +
  coord_flip() +
  labs(title = "Letter Grade Distribution",
       x = "Letter Grade",
       y = "Frequency") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        legend.position = "bottom")

# Combine plots
grid.arrange(p1, p2, ncol = 2,
             top = "Data Quality Assessment Summary - Part 1")

# VISUALIZATION 2: Missing Data Insights Dashboard
cat("Creating Missing Data Insights Dashboard...\n")

# Missing by year and semester
p3 <- grades %>%
  group_by(Year, Semester) %>%
  summarise(
    Total = n(),
    Missing_Midterm = sum(is.na(Midterm)),
    Missing_Final = sum(is.na(Final)),
    Missing_Attendance = sum(is.na(Attendance)),
    .groups = 'drop'
  ) %>%
  pivot_longer(cols = starts_with("Missing"), 
               names_to = "Variable", 
               values_to = "Count") %>%
  mutate(Variable = str_replace(Variable, "Missing_", ""),
         Percentage = Count / Total * 100) %>%
  ggplot(aes(x = Year, y = Percentage, color = Variable, group = Variable)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~Semester, ncol = 1) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "Missing Data Trends Over Time",
       x = "Year",
       y = "Missing Data (%)",
       color = "Variable") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        legend.position = "bottom")

# Missing patterns heatmap
p4 <- grades %>%
  group_by(LetterGrade) %>%
  summarise(
    Count = n(),
    `Midterm` = sum(is.na(Midterm)) / n() * 100,
    `Final` = sum(is.na(Final)) / n() * 100,
    `Attendance` = sum(is.na(Attendance)) / n() * 100,
    `Department` = sum(is.na(Department)) / n() * 100,
    .groups = 'drop'
  ) %>%
  filter(Count > 10) %>%  # Only show grades with >10 occurrences
  pivot_longer(cols = -c(LetterGrade, Count), 
               names_to = "Variable", 
               values_to = "Missing_Pct") %>%
  ggplot(aes(x = Variable, y = LetterGrade, fill = Missing_Pct)) +
  geom_tile(color = "white") +
  geom_text(aes(label = ifelse(Missing_Pct > 0, 
                                paste0(round(Missing_Pct, 1), "%"), "")),
            size = 3) +
  scale_fill_gradient2(low = "#2ecc71", mid = "#f39c12", high = "#e74c3c",
                       midpoint = 25, name = "Missing %") +
  labs(title = "Missing Data Heatmap by Letter Grade",
       x = "Variable",
       y = "Letter Grade") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Combine plots
grid.arrange(p3, p4, ncol = 2,
             top = "Data Quality Assessment Summary - Part 2")

cat("\n╔════════════════════════════════════════════════════════════════╗\n")
cat("║              DATA QUALITY ASSESSMENT COMPLETE                  ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("KEY FINDINGS:\n")
cat("  1. Total observations:", nrow(grades), "\n")
cat("  2. Variables with missing data:", sum(missing_counts > 0), "out of", ncol(grades), "\n")
cat("  3. Most missing variable:", names(which.max(missing_counts)), 
    "(", max(missing_percent), "%)\n")
cat("  4. Complete cases:", complete_rows, 
    paste0("(", round(100 * complete_rows / nrow(grades), 1), "%)"), "\n")
cat("  5. Special grades (FZ/FX/W):", fz_count + fx_count + w_count,
    paste0("(", round(100 * (fz_count + fx_count + w_count) / nrow(grades), 1), "%)"), "\n")
cat("\n")