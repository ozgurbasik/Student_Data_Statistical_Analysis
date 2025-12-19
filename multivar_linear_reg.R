# ============================================================================
# MULTIVARIABLE LINEAR REGRESSION ANALYSIS
# Student Performance Analysis: Impact of Major Events
# ============================================================================

# Load required libraries
library(dplyr)
library(car)        # For VIF calculation
library(broom)      # For tidy regression output
library(ggplot2)    # For visualizations

# ============================================================================
# 1. DATA LOADING AND PREPARATION
# ============================================================================

# Load the preprocessed dataset
grades <- read.csv("grades_gpa.csv", stringsAsFactors = FALSE)

# Display dataset structure
cat("Dataset Structure:\n")
str(grades)

cat("\n\nFirst few rows:\n")
head(grades)

# ============================================================================
# 2. PREPARE VARIABLES FOR REGRESSION
# ============================================================================

# Convert categorical variables to factors
grades$Semester <- factor(grades$Semester, levels = c("Fall", "Spring", "Summer"))
grades$CourseCode <- factor(grades$CourseCode)
grades$Department <- factor(grades$Department)

# Check for missing values in key variables
cat("\n\nMissing values in regression variables:\n")
regression_vars <- c("GPA", "Year", "Semester", "CourseCode", "Department", 
                     "Midterm_z", "Final_z", "Attendance_z")
missing_summary <- sapply(grades[regression_vars], function(x) sum(is.na(x)))
print(missing_summary)

# Remove any remaining rows with missing values in regression variables
grades_clean <- grades %>%
  filter(complete.cases(select(., all_of(regression_vars))))

cat("\n\nFinal sample size for regression:", nrow(grades_clean), "\n")

# ============================================================================
# 3. BUILD MULTIVARIABLE LINEAR REGRESSION MODEL
# ============================================================================

# Model 1: Full model with all predictors
model_full <- lm(GPA ~ Year + Semester + CourseCode + Department + 
                 Midterm_z + Final_z + Attendance_z, 
                 data = grades_clean)

# Display comprehensive model summary
cat("\n\n")
cat(rep("=", 80), "\n", sep = "")
cat("MULTIVARIABLE LINEAR REGRESSION RESULTS\n")
cat(rep("=", 80), "\n\n", sep = "")

summary(model_full)

# ============================================================================
# 4. EXTRACT KEY STATISTICS
# ============================================================================

# Get model summary statistics
model_summary <- summary(model_full)

# Extract R-squared values
r_squared <- model_summary$r.squared
adj_r_squared <- model_summary$adj.r.squared

# Extract F-statistic
f_statistic <- model_summary$fstatistic[1]
f_df1 <- model_summary$fstatistic[2]
f_df2 <- model_summary$fstatistic[3]
f_p_value <- pf(f_statistic, f_df1, f_df2, lower.tail = FALSE)

# Display key statistics
cat("\n\n")
cat(rep("=", 80), "\n", sep = "")
cat("KEY MODEL STATISTICS\n")
cat(rep("=", 80), "\n\n", sep = "")

cat("R-squared:                 ", sprintf("%.4f", r_squared), "\n")
cat("Adjusted R-squared:        ", sprintf("%.4f", adj_r_squared), "\n")
cat("F-statistic:               ", sprintf("%.4f", f_statistic), "\n")
cat("F-statistic df:            ", f_df1, ",", f_df2, "\n")
cat("F-statistic p-value:       ", format.pval(f_p_value, digits = 4), "\n")
cat("Residual Standard Error:   ", sprintf("%.4f", model_summary$sigma), "\n")
cat("Number of observations:    ", nrow(grades_clean), "\n")

# ============================================================================
# 5. VARIANCE INFLATION FACTOR (VIF) ANALYSIS
# ============================================================================

cat("\n\n")
cat(rep("=", 80), "\n", sep = "")
cat("MULTICOLLINEARITY DIAGNOSTICS - VIF & TOLERANCE\n")
cat(rep("=", 80), "\n\n", sep = "")

# Calculate VIF for all predictors
vif_values <- vif(model_full)

# For factors with multiple levels, VIF returns GVIF
# We need to handle this appropriately
if(is.matrix(vif_values)) {
  # GVIF for multi-level factors
  vif_df <- as.data.frame(vif_values)
  vif_df$Variable <- rownames(vif_df)
  vif_df$Tolerance <- 1 / vif_df$GVIF
  vif_df <- vif_df[, c("Variable", "GVIF", "Df", "GVIF^(1/(2*Df))", "Tolerance")]
  colnames(vif_df) <- c("Variable", "GVIF", "Df", "GVIF_Adjusted", "Tolerance")
} else {
  # Regular VIF for continuous/binary predictors
  vif_df <- data.frame(
    Variable = names(vif_values),
    VIF = vif_values,
    Tolerance = 1 / vif_values
  )
}

# Display VIF results
cat("VIF Interpretation Guide:\n")
cat("  VIF < 5:     No multicollinearity concern\n")
cat("  VIF 5-10:    Moderate multicollinearity\n")
cat("  VIF > 10:    High multicollinearity (problematic)\n\n")
cat("Tolerance Interpretation Guide:\n")
cat("  Tolerance > 0.2:  Acceptable\n")
cat("  Tolerance < 0.2:  Multicollinearity concern\n")
cat("  Tolerance < 0.1:  Serious multicollinearity\n\n")

print(vif_df, row.names = FALSE)

# ============================================================================
# 6. MODEL DIAGNOSTICS
# ============================================================================

cat("\n\n")
cat(rep("=", 80), "\n", sep = "")
cat("MODEL ASSUMPTIONS & DIAGNOSTICS\n")
cat(rep("=", 80), "\n\n", sep = "")

# Test for normality of residuals (Shapiro-Wilk test)
# Use sample if dataset is too large (>5000)
if(nrow(grades_clean) > 5000) {
  shapiro_test <- shapiro.test(sample(residuals(model_full), 5000))
} else {
  shapiro_test <- shapiro.test(residuals(model_full))
}

cat("Shapiro-Wilk Normality Test of Residuals:\n")
cat("  W statistic:", sprintf("%.4f", shapiro_test$statistic), "\n")
cat("  p-value:    ", format.pval(shapiro_test$p.value, digits = 4), "\n")
if(shapiro_test$p.value < 0.05) {
  cat("  Result: Residuals are NOT normally distributed (p < 0.05)\n")
} else {
  cat("  Result: Residuals appear normally distributed (p >= 0.05)\n")
}

# Durbin-Watson test for autocorrelation
dw_test <- durbinWatsonTest(model_full)
cat("\nDurbin-Watson Test for Autocorrelation:\n")
cat("  DW statistic:", sprintf("%.4f", dw_test$dw), "\n")
cat("  p-value:     ", format.pval(dw_test$p, digits = 4), "\n")

# ============================================================================
# 7. COEFFICIENT ANALYSIS
# ============================================================================

cat("\n\n")
cat(rep("=", 80), "\n", sep = "")
cat("REGRESSION COEFFICIENTS - DETAILED ANALYSIS\n")
cat(rep("=", 80), "\n\n", sep = "")

# Get tidy coefficient table
coef_table <- tidy(model_full, conf.int = TRUE)

# Add significance stars
coef_table$Significance <- case_when(
  coef_table$p.value < 0.001 ~ "***",
  coef_table$p.value < 0.01 ~ "**",
  coef_table$p.value < 0.05 ~ "*",
  coef_table$p.value < 0.1 ~ ".",
  TRUE ~ ""
)

print(coef_table, n = Inf)

cat("\nSignificance codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1\n")

# ============================================================================
# 8. ALTERNATIVE MODEL (WITHOUT EVENT INDICATORS)
# ============================================================================

cat("\n\n")
cat(rep("=", 80), "\n", sep = "")
cat("SIMPLIFIED MODEL (Main Predictors Only)\n")
cat(rep("=", 80), "\n\n", sep = "")

# Model 2: Simplified model with key predictors
model_simple <- lm(GPA ~ Midterm_z + Final_z + Attendance_z, 
                   data = grades_clean)

summary(model_simple)

# Compare models
cat("\n\nModel Comparison:\n")
anova_result <- anova(model_simple, model_full)
print(anova_result)

# ============================================================================
# 9. VISUALIZATION OF MODEL FIT
# ============================================================================

cat("\n\nGenerating diagnostic plots...\n")

# Set up plotting area
par(mfrow = c(2, 2))
plot(model_full, main = "Full Model Diagnostics")
par(mfrow = c(1, 1))

# Actual vs Predicted plot
grades_clean$predicted_GPA <- predict(model_full)

ggplot(grades_clean, aes(x = predicted_GPA, y = GPA)) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed", size = 1) +
  labs(title = "Actual vs Predicted GPA",
       x = "Predicted GPA",
       y = "Actual GPA") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))

# ============================================================================
# 10. EXPORT RESULTS
# ============================================================================

# Save model summary to file
sink("regression_results.txt")
cat(rep("=", 80), "\n", sep = "")
cat("MULTIVARIABLE LINEAR REGRESSION RESULTS\n")
cat("Student Performance Analysis\n")
cat(rep("=", 80), "\n\n", sep = "")
print(summary(model_full))
cat("\n\nVIF Analysis:\n")
print(vif_df)
sink()

cat("\n\nResults exported to 'regression_results.txt'\n")

# Save coefficient table
write.csv(coef_table, "regression_coefficients.csv", row.names = FALSE)
cat("Coefficients exported to 'regression_coefficients.csv'\n")

cat("\n\nAnalysis Complete!\n")