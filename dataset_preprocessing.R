library(tidyverse)

# Load the dataset
grades <- read.csv("grades.csv", stringsAsFactors = FALSE)

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║                    ORIGINAL DATASET                            ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")
cat("Total rows:", nrow(grades), "\n")
cat("Total columns:", ncol(grades), "\n")
cat("Time span:", min(grades$Year), "-", max(grades$Year), "\n\n")

# ============================================================================
# STEP 1: CLASSIFY GRADE TYPES & CREATE FLAGS
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║              STEP 1: CLASSIFYING GRADE TYPES                   ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

grades_full <- grades %>%
  mutate(
    # Classify grade types
    GradeType = case_when(
      LetterGrade == 'W' ~ 'Withdrawn',
      LetterGrade == 'FZ' ~ 'FailedRequirements',
      LetterGrade == 'FX' ~ 'NoShowFinal',
      TRUE ~ 'Regular'
    ),
    
    # Completion flags
    CompletedCourse = !LetterGrade %in% c('W', 'FZ', 'FX'),
    HasMidterm = !is.na(Midterm),
    HasFinal = !is.na(Final),
    HasAttendance = !is.na(Attendance)
  )

# Summary of grade types
grade_type_summary <- grades_full %>%
  group_by(GradeType) %>%
  summarise(
    Count = n(),
    Pct = round(100 * n() / nrow(grades_full), 2),
    .groups = 'drop'
  ) %>%
  arrange(desc(Count))

cat("Grade Type Distribution:\n")
print(grade_type_summary)
cat("\n")

# ============================================================================
# STEP 2: CREATE COMPLETE STUDENTS DATASET
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║         STEP 2: CREATING COMPLETE STUDENTS DATASET             ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Filtering criteria:\n")
cat("  • Completed course (no W, FZ, FX)\n")
cat("  • Has both Midterm and Final scores\n\n")

grades_complete <- grades_full %>%
  filter(CompletedCourse == TRUE) %>%
  filter(!is.na(Midterm) & !is.na(Final))

cat("Results:\n")
cat("  • Retained:", nrow(grades_complete), "students\n")
cat("  • Removed:", nrow(grades) - nrow(grades_complete), "students\n")
cat("  • Retention rate:", round(100 * nrow(grades_complete) / nrow(grades), 1), "%\n\n")

# ============================================================================
# STEP 3: ATTENDANCE IMPUTATION STRATEGY
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║           STEP 3: ATTENDANCE IMPUTATION STRATEGY               ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

missing_attendance_before <- sum(is.na(grades_complete$Attendance))
cat("Missing attendance values:", missing_attendance_before, "\n")
cat("Percentage:", round(100 * missing_attendance_before / nrow(grades_complete), 2), "%\n\n")

cat("Imputation method: Course-Semester-Year group mean\n")
cat("Rationale: Attendance patterns vary by course difficulty and time\n\n")

# Impute attendance using course-semester mean
grades_complete <- grades_complete %>%
  group_by(Year, Semester, CourseCode) %>%
  mutate(
    Attendance_Original = Attendance,
    Attendance_Imputed = is.na(Attendance),
    Attendance = ifelse(is.na(Attendance), 
                       mean(Attendance, na.rm = TRUE), 
                       Attendance)
  ) %>%
  ungroup()

# Handle edge case: if entire group has NA, use overall mean
remaining_na <- sum(is.na(grades_complete$Attendance))
if(remaining_na > 0) {
  overall_mean <- mean(grades_complete$Attendance, na.rm = TRUE)
  grades_complete <- grades_complete %>%
    mutate(
      Attendance = ifelse(is.na(Attendance), overall_mean, Attendance)
    )
  cat("Note: Used overall mean (", round(overall_mean, 3), 
      ") for", remaining_na, "remaining NAs\n")
}

cat("✓ Successfully imputed", missing_attendance_before, "values\n")
cat("✓ No remaining missing values\n\n")

# ============================================================================
# STEP 4: Z-SCORE NORMALIZATION
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║            STEP 4: Z-SCORE NORMALIZATION                       ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Normalization scope: Within each Course-Semester-Year combination\n")
cat("Rationale: Different courses/semesters have different difficulty levels\n\n")

grades_complete <- grades_complete %>%
  group_by(Year, Semester, CourseCode) %>%
  mutate(
    # Midterm z-scores
    Midterm_Mean = mean(Midterm, na.rm = TRUE),
    Midterm_SD = sd(Midterm, na.rm = TRUE),
    Midterm_z = ifelse(Midterm_SD > 0, 
                       (Midterm - Midterm_Mean) / Midterm_SD, 
                       0),
    
    # Final z-scores
    Final_Mean = mean(Final, na.rm = TRUE),
    Final_SD = sd(Final, na.rm = TRUE),
    Final_z = ifelse(Final_SD > 0, 
                    (Final - Final_Mean) / Final_SD, 
                    0),
    
    # Attendance z-scores
    Attendance_Mean = mean(Attendance, na.rm = TRUE),
    Attendance_SD = sd(Attendance, na.rm = TRUE),
    Attendance_z = ifelse(Attendance_SD > 0, 
                         (Attendance - Attendance_Mean) / Attendance_SD, 
                         0)
  ) %>%
  ungroup()

cat("✓ Midterm z-scores calculated\n")
cat("✓ Final z-scores calculated\n")
cat("✓ Attendance z-scores calculated\n\n")

# Show normalization example
cat("Example normalization effect:\n")
norm_example <- grades_complete %>%
  filter(CourseCode == first(CourseCode) & 
         Semester == first(Semester) & 
         Year == first(Year)) %>%
  select(ID, Midterm, Midterm_z, Final, Final_z) %>%
  head(3)
print(norm_example)
cat("\n")

# ============================================================================
# STEP 5: CONVERT LETTER GRADES TO GPA
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║          STEP 5: LETTER GRADE TO GPA CONVERSION                ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# GPA conversion based on university catalog
grade_to_gpa <- c(
  "A+" = 4.00, "A" = 4.00, "A-" = 3.70,
  "B+" = 3.30, "B" = 3.00, "B-" = 2.70,
  "C+" = 2.30, "C" = 2.00, "C-" = 1.70,
  "D+" = 1.30, "D" = 1.00,
  "F" = 0.00, "FZ" = 0.00, "FX" = 0.00
)

grades_complete <- grades_complete %>%
  mutate(
    GPA = grade_to_gpa[LetterGrade],
    PassFail = ifelse(GPA >= 2.00, "Pass", "Fail")
  )

cat("GPA Scale: 0.00 (F) to 4.00 (A+)\n")
cat("Pass threshold: GPA >= 2.00 (C)\n\n")

# GPA distribution summary
gpa_summary <- grades_complete %>%
  summarise(
    Mean_GPA = round(mean(GPA, na.rm = TRUE), 2),
    Median_GPA = round(median(GPA, na.rm = TRUE), 2),
    SD_GPA = round(sd(GPA, na.rm = TRUE), 2),
    Min_GPA = min(GPA, na.rm = TRUE),
    Max_GPA = max(GPA, na.rm = TRUE),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1)
  )

cat("GPA Statistics:\n")
print(gpa_summary)
cat("\n")

# ============================================================================
# STEP 6: CREATE EVENT INDICATORS (CRITICAL FOR RESEARCH QUESTIONS)
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║         STEP 6: CREATING EVENT INDICATORS                      ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

grades_complete <- grades_complete %>%
  mutate(
    # COVID-19 Pandemic (2020-2021)
    COVID_Period = case_when(
      Year == 2020 | Year == 2021 ~ 1,
      TRUE ~ 0
    ),
    COVID_Label = ifelse(COVID_Period == 1, "COVID", "Pre-COVID"),
    
    # Hatay Earthquake (February 6, 2023)
    # Affected Spring 2023 semester directly
    Earthquake_Semester = case_when(
      Year == 2023 & Semester == "Spring" ~ 1,
      TRUE ~ 0
    ),
    Earthquake_Label = ifelse(Earthquake_Semester == 1, "Earthquake", "Normal"),
    
    # AI Era (ChatGPT launched Nov 30, 2022)
    # Consider 2023 onwards as AI-accessible period
    AI_Era = case_when(
      Year >= 2023 ~ 1,
      TRUE ~ 0
    ),
    AI_Label = ifelse(AI_Era == 1, "AI Era", "Pre-AI"),
    
    # Economic Crisis Phases
    # Turkey experienced significant economic challenges 2018+
    Economic_Period = case_when(
      Year >= 2018 ~ "Crisis",
      TRUE ~ "Stable"
    ),
    
    # Combined Event Flag (for complex analysis)
    Event_Period = case_when(
      Year == 2023 & Semester == "Spring" ~ "Earthquake",
      Year >= 2023 ~ "AI Era",
      Year %in% c(2020, 2021) ~ "COVID",
      Year >= 2018 ~ "Economic Crisis",
      TRUE ~ "Baseline"
    ),
    
    # Any major event indicator
    Any_Major_Event = ifelse(
      COVID_Period == 1 | Earthquake_Semester == 1 | AI_Era == 1,
      1, 0
    )
  )

# Event summary
cat("EVENT INDICATOR SUMMARY:\n\n")

cat("1. COVID-19 Pandemic (2020-2021):\n")
covid_stats <- grades_complete %>%
  group_by(COVID_Label) %>%
  summarise(
    Students = n(),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1),
    .groups = 'drop'
  )
print(covid_stats)
cat("\n")

cat("2. Hatay Earthquake (Spring 2023):\n")
eq_stats <- grades_complete %>%
  group_by(Earthquake_Label) %>%
  summarise(
    Students = n(),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1),
    .groups = 'drop'
  )
print(eq_stats)
cat("\n")

cat("3. AI Era (2023+):\n")
ai_stats <- grades_complete %>%
  group_by(AI_Label) %>%
  summarise(
    Students = n(),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1),
    .groups = 'drop'
  )
print(ai_stats)
cat("\n")

cat("4. Economic Crisis (2018+):\n")
econ_stats <- grades_complete %>%
  group_by(Economic_Period) %>%
  summarise(
    Students = n(),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1),
    .groups = 'drop'
  )
print(econ_stats)
cat("\n")

# ============================================================================
# STEP 7: CREATE DERIVED PERFORMANCE VARIABLES
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║        STEP 7: CREATING DERIVED VARIABLES                      ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

grades_complete <- grades_complete %>%
  mutate(
    # Performance improvement
    Score_Improvement = Final - Midterm,
    Score_Improvement_z = Final_z - Midterm_z,
    Improved = ifelse(Score_Improvement > 0, "Improved", "Declined"),
    
    # Average scores
    Average_Score = (Midterm + Final) / 2,
    Average_z = (Midterm_z + Final_z) / 2,
    
    # Attendance categories
    Attendance_Category = case_when(
      Attendance >= 0.80 ~ "High (80%+)",
      Attendance >= 0.60 ~ "Medium (60-80%)",
      Attendance >= 0.40 ~ "Low (40-60%)",
      TRUE ~ "Very Low (<40%)"
    ),
    Attendance_Category = factor(
      Attendance_Category, 
      levels = c("Very Low (<40%)", "Low (40-60%)", 
                 "Medium (60-80%)", "High (80%+)")
    ),
    
    # Grade categories
    Grade_Category = case_when(
      GPA >= 3.70 ~ "A",
      GPA >= 3.00 ~ "B",
      GPA >= 2.00 ~ "C",
      GPA >= 1.00 ~ "D",
      TRUE ~ "F"
    ),
    Grade_Category = factor(
      Grade_Category, 
      levels = c("F", "D", "C", "B", "A")
    ),
    
    # Performance level
    Performance_Level = case_when(
      GPA >= 3.50 ~ "Excellent",
      GPA >= 3.00 ~ "Good",
      GPA >= 2.00 ~ "Satisfactory",
      TRUE ~ "Unsatisfactory"
    )
  )

cat("Derived variables created:\n")
cat("  • Score_Improvement (Final - Midterm)\n")
cat("  • Average_Score & Average_z\n")
cat("  • Attendance_Category (4 levels)\n")
cat("  • Grade_Category (A, B, C, D, F)\n")
cat("  • Performance_Level\n")
cat("  • PassFail indicator\n\n")

# ============================================================================
# STEP 8: CREATE GPA-FOCUSED ANALYSIS DATASET
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║       STEP 8: CREATING GPA-FOCUSED ANALYSIS DATASET           ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# Create streamlined dataset for regression analysis
grades_gpa <- grades_complete %>%
  select(
    # Identifiers
    ID, Year, Semester, CourseCode, Department,
    
    # Raw scores
    Midterm, Final, Attendance,
    
    # Normalized scores (PRIMARY FOR REGRESSION)
    Midterm_z, Final_z, Attendance_z,
    
    # Outcome variable
    GPA, LetterGrade, PassFail,
    
    # Event indicators
    COVID_Period, COVID_Label,
    Earthquake_Semester, Earthquake_Label,
    AI_Era, AI_Label,
    Economic_Period, Event_Period, Any_Major_Event,
    
    # Derived variables
    Score_Improvement, Score_Improvement_z,
    Average_Score, Average_z,
    Attendance_Category, Grade_Category, Performance_Level,
    
    # Flags
    Attendance_Imputed
  )

cat("GPA-focused dataset created with", ncol(grades_gpa), "variables\n")
cat("Key features:\n")
cat("  • Outcome: GPA (continuous, 0.00-4.00)\n")
cat("  • Predictors: Midterm_z, Final_z, Attendance_z (normalized)\n")
cat("  • Events: COVID, Earthquake, AI, Economic indicators\n")
cat("  • Departments: For subgroup analysis\n\n")

# ============================================================================
# STEP 9: FINAL SUMMARY STATISTICS
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║              FINAL DATASET SUMMARY                             ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Dataset dimensions:\n")
cat("  • Students:", nrow(grades_gpa), "\n")
cat("  • Variables:", ncol(grades_gpa), "\n")
cat("  • Time span:", min(grades_gpa$Year), "-", max(grades_gpa$Year), "\n")
cat("  • Courses:", n_distinct(grades_gpa$CourseCode), "\n")
cat("  • Departments:", n_distinct(grades_gpa$Department), "\n\n")

# Overall statistics
cat("Performance Statistics:\n")
overall_stats <- grades_gpa %>%
  summarise(
    Avg_Midterm = round(mean(Midterm), 2),
    Avg_Final = round(mean(Final), 2),
    Avg_Attendance = round(mean(Attendance), 2),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate_Pct = round(100 * mean(PassFail == "Pass"), 1)
  )
print(overall_stats)
cat("\n")

# Department breakdown
cat("Performance by Department:\n")
dept_stats <- grades_gpa %>%
  group_by(Department) %>%
  summarise(
    Students = n(),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1),
    .groups = 'drop'
  ) %>%
  arrange(desc(Students))
print(dept_stats)
cat("\n")

# Year-by-year summary
cat("Year-by-Year Summary:\n")
year_stats <- grades_gpa %>%
  group_by(Year) %>%
  summarise(
    Students = n(),
    Avg_GPA = round(mean(GPA), 2),
    Pass_Rate = round(100 * mean(PassFail == "Pass"), 1),
    .groups = 'drop'
  )
print(year_stats)
cat("\n")

# ============================================================================
# STEP 10: SAVE PROCESSED DATASET
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║              SAVING PROCESSED DATASET                          ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

# Save GPA-focused analysis dataset (PRIMARY AND ONLY DATASET)
write.csv(grades_gpa, "grades_gpa.csv", row.names = FALSE)
cat("✓ grades_gpa.csv saved successfully!\n")
cat("  • Rows:", nrow(grades_gpa), "\n")
cat("  • Variables:", ncol(grades_gpa), "\n")
cat("  • Purpose: Complete dataset ready for all analyses\n\n")

# ============================================================================
# STEP 11: VERIFICATION CHECKS
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║              VERIFICATION CHECKS                               ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("Data Quality Checks:\n")
cat("  ✓ No missing Midterm:", sum(is.na(grades_gpa$Midterm)) == 0, "\n")
cat("  ✓ No missing Final:", sum(is.na(grades_gpa$Final)) == 0, "\n")
cat("  ✓ No missing Attendance:", sum(is.na(grades_gpa$Attendance)) == 0, "\n")
cat("  ✓ All z-scores calculated:", sum(is.na(grades_gpa$Midterm_z)) == 0, "\n")
cat("  ✓ All GPA values assigned:", sum(is.na(grades_gpa$GPA)) == 0, "\n")
cat("  ✓ Event indicators created:", 
    all(c("COVID_Period", "Earthquake_Semester", "AI_Era") %in% names(grades_gpa)), "\n\n")

cat("Z-score Verification (should be ~0 mean, ~1 SD):\n")
zscore_check <- grades_gpa %>%
  summarise(
    Midterm_z_mean = round(mean(Midterm_z), 3),
    Midterm_z_sd = round(sd(Midterm_z), 3),
    Final_z_mean = round(mean(Final_z), 3),
    Final_z_sd = round(sd(Final_z), 3)
  )
print(zscore_check)
cat("\n")

# ============================================================================
# STEP 12: EXAMPLE OUTPUT
# ============================================================================

cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║            EXAMPLE: FIRST 5 STUDENTS                           ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

example <- grades_gpa %>%
  select(ID, Year, Semester, Department, 
         Midterm, Midterm_z, Final, Final_z, 
         Attendance, GPA, 
         COVID_Period, Earthquake_Semester, AI_Era) %>%
  head(5)
print(example)
cat("\n")
