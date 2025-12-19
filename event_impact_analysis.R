library(dplyr)
library(ggplot2)
library(tidyr)
library(gridExtra)
library(scales)

# Set plotting theme
theme_set(theme_minimal())

# Load data
grades <- read.csv("grades_gpa.csv", stringsAsFactors = FALSE)

# Ensure factors are properly set
grades$Semester <- factor(grades$Semester, levels = c("Fall", "Spring", "Summer"))
grades$Department <- factor(grades$Department)

# ============================================================================
# QUESTION 1: IMPACT OF AI (ChatGPT) ON STUDENT PERFORMANCE
# ============================================================================

cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("QUESTION 1: IMPACT OF AI ERA (ChatGPT Launch)\n")
cat(rep("=", 80), "\n\n", sep = "")

# Define AI Era periods
# Pre-AI: 2010-2022, AI Era: 2023-2024
grades$AI_Period <- ifelse(grades$Year >= 2023, "AI Era (2023-2024)", "Pre-AI (2010-2022)")

# Summary statistics by AI period
ai_summary <- grades %>%
  group_by(AI_Period) %>%
  summarise(
    N = n(),
    Mean_GPA = mean(GPA, na.rm = TRUE),
    SD_GPA = sd(GPA, na.rm = TRUE),
    Mean_Midterm = mean(Midterm, na.rm = TRUE),
    Mean_Final = mean(Final, na.rm = TRUE),
    Mean_Attendance = mean(Attendance, na.rm = TRUE),
    Pass_Rate = mean(PassFail == "Pass", na.rm = TRUE) * 100
  )

print(ai_summary)

# T-test for GPA difference
ai_test <- t.test(GPA ~ AI_Period, data = grades)
cat("\nT-test for GPA difference between Pre-AI and AI Era:\n")
cat("t-statistic:", round(ai_test$statistic, 3), "\n")
cat("p-value:", format.pval(ai_test$p.value, digits = 4), "\n")
cat("Mean difference:", round(diff(ai_test$estimate), 3), "\n\n")

# By Department Analysis
ai_by_dept <- grades %>%
  group_by(Department, AI_Period) %>%
  summarise(
    N = n(),
    Mean_GPA = mean(GPA, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = AI_Period, values_from = c(N, Mean_GPA)) %>%
  mutate(GPA_Change = `Mean_GPA_AI Era (2023-2024)` - `Mean_GPA_Pre-AI (2010-2022)`)

cat("GPA Change by Department (AI Era vs Pre-AI):\n")
print(ai_by_dept %>% arrange(desc(GPA_Change)), n = Inf)

# PLOTS FOR QUESTION 1

# Plot 1: GPA Distribution Comparison
p1_ai_dist <- ggplot(grades, aes(x = GPA, fill = AI_Period)) +
  geom_density(alpha = 0.6) +
  scale_fill_manual(values = c("Pre-AI (2010-2022)" = "#3498db", 
                                "AI Era (2023-2024)" = "#e74c3c")) +
  labs(title = "GPA Distribution: Pre-AI vs AI Era",
       subtitle = "Impact of ChatGPT and Generative AI Tools",
       x = "GPA", y = "Density", fill = "Period") +
  theme(legend.position = "bottom")

# Plot 2: Mean GPA by Period with Error Bars
p2_ai_mean <- ggplot(ai_summary, aes(x = AI_Period, y = Mean_GPA, fill = AI_Period)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_errorbar(aes(ymin = Mean_GPA - SD_GPA/sqrt(N), 
                    ymax = Mean_GPA + SD_GPA/sqrt(N)), 
                width = 0.2) +
  geom_text(aes(label = sprintf("%.2f", Mean_GPA)), vjust = -0.5, size = 5) +
  scale_fill_manual(values = c("Pre-AI (2010-2022)" = "#3498db", 
                                "AI Era (2023-2024)" = "#e74c3c")) +
  labs(title = "Mean GPA: Pre-AI vs AI Era",
       x = NULL, y = "Mean GPA") +
  theme(legend.position = "none") +
  ylim(0, 3)

# Plot 3: Department-Specific Impact
p3_ai_dept <- ggplot(ai_by_dept %>% filter(!is.na(GPA_Change)), 
                     aes(x = reorder(Department, GPA_Change), y = GPA_Change, 
                         fill = GPA_Change > 0)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#27ae60", "FALSE" = "#e74c3c"),
                    labels = c("Decrease", "Increase")) +
  labs(title = "GPA Change by Department: AI Era vs Pre-AI",
       x = "Department", y = "GPA Change", fill = "Direction") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme(legend.position = "bottom")

# Plot 4: Attendance Comparison
p4_ai_attend <- grades %>%
  group_by(AI_Period) %>%
  summarise(Mean_Attendance = mean(Attendance, na.rm = TRUE) * 100,
            SE = sd(Attendance, na.rm = TRUE) / sqrt(n()) * 100) %>%
  ggplot(aes(x = AI_Period, y = Mean_Attendance, fill = AI_Period)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_errorbar(aes(ymin = Mean_Attendance - SE, ymax = Mean_Attendance + SE), 
                width = 0.2) +
  geom_text(aes(label = sprintf("%.1f%%", Mean_Attendance)), vjust = -0.5, size = 5) +
  scale_fill_manual(values = c("Pre-AI (2010-2022)" = "#3498db", 
                                "AI Era (2023-2024)" = "#e74c3c")) +
  labs(title = "Attendance Rate: Pre-AI vs AI Era",
       x = NULL, y = "Attendance Rate (%)") +
  theme(legend.position = "none") +
  ylim(0, 100)

# Save plots
ggsave("Q1_AI_GPA_Distribution.png", p1_ai_dist, width = 10, height = 6, dpi = 300)
ggsave("Q1_AI_Mean_GPA.png", p2_ai_mean, width = 8, height = 6, dpi = 300)
ggsave("Q1_AI_Department_Impact.png", p3_ai_dept, width = 10, height = 8, dpi = 300)
ggsave("Q1_AI_Attendance.png", p4_ai_attend, width = 8, height = 6, dpi = 300)

cat("\nQuestion 1 plots saved!\n")

# ============================================================================
# QUESTION 2: ECONOMIC CRISIS EFFECT (2018 onwards)
# ============================================================================

cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("QUESTION 2: TURKEY ECONOMIC CRISIS EFFECT (2018-2024)\n")
cat(rep("=", 80), "\n\n", sep = "")

# Define economic periods
grades$Economic_Period_Group <- ifelse(grades$Year >= 2018, 
                                       "Crisis Period (2018-2024)", 
                                       "Pre-Crisis (2010-2017)")

# Summary statistics
econ_summary <- grades %>%
  group_by(Economic_Period_Group) %>%
  summarise(
    N = n(),
    Mean_GPA = mean(GPA, na.rm = TRUE),
    SD_GPA = sd(GPA, na.rm = TRUE),
    Mean_Attendance = mean(Attendance, na.rm = TRUE),
    Pass_Rate = mean(PassFail == "Pass", na.rm = TRUE) * 100
  )

print(econ_summary)

# T-test for economic crisis effect
econ_test <- t.test(GPA ~ Economic_Period_Group, data = grades)
cat("\nT-test for GPA difference:\n")
cat("t-statistic:", round(econ_test$statistic, 3), "\n")
cat("p-value:", format.pval(econ_test$p.value, digits = 4), "\n\n")

# Year-by-year trend during crisis
econ_yearly <- grades %>%
  filter(Year >= 2015) %>%
  group_by(Year) %>%
  summarise(
    Mean_GPA = mean(GPA, na.rm = TRUE),
    Mean_Attendance = mean(Attendance, na.rm = TRUE) * 100,
    N = n()
  )

print(econ_yearly)

# Department-specific impact
econ_by_dept <- grades %>%
  group_by(Department, Economic_Period_Group) %>%
  summarise(Mean_GPA = mean(GPA, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Economic_Period_Group, values_from = Mean_GPA) %>%
  mutate(GPA_Change = `Crisis Period (2018-2024)` - `Pre-Crisis (2010-2017)`)

cat("\nDepartment-specific impact:\n")
print(econ_by_dept %>% arrange(desc(GPA_Change)), n = Inf)

# PLOTS FOR QUESTION 2

# Plot 1: Year-by-year GPA trend with crisis marker
p1_econ_trend <- ggplot(grades %>% 
                          group_by(Year) %>% 
                          summarise(Mean_GPA = mean(GPA, na.rm = TRUE),
                                    SE = sd(GPA, na.rm = TRUE) / sqrt(n())),
                        aes(x = Year, y = Mean_GPA)) +
  geom_line(size = 1.2, color = "#3498db") +
  geom_point(size = 3, color = "#2c3e50") +
  geom_ribbon(aes(ymin = Mean_GPA - SE, ymax = Mean_GPA + SE), 
              alpha = 0.2, fill = "#3498db") +
  geom_vline(xintercept = 2018, linetype = "dashed", color = "#e74c3c", size = 1) +
  annotate("text", x = 2018, y = max(grades$GPA, na.rm = TRUE) * 0.95, 
           label = "Economic Crisis Begins", angle = 90, vjust = -0.5, color = "#e74c3c") +
  labs(title = "GPA Trend Over Time: Economic Crisis Impact",
       subtitle = "Vertical line marks beginning of economic crisis (2018)",
       x = "Year", y = "Mean GPA") +
  scale_x_continuous(breaks = seq(2010, 2024, 2))

# Plot 2: Attendance trend during economic crisis
p2_econ_attend <- ggplot(econ_yearly, aes(x = Year, y = Mean_Attendance)) +
  geom_line(size = 1.2, color = "#27ae60") +
  geom_point(size = 3, color = "#27ae60") +
  geom_vline(xintercept = 2018, linetype = "dashed", color = "#e74c3c", size = 1) +
  annotate("text", x = 2018, y = max(econ_yearly$Mean_Attendance) * 0.95,
           label = "Crisis Begins", angle = 90, vjust = -0.5, color = "#e74c3c") +
  labs(title = "Attendance Rate Over Time: Economic Crisis Impact",
       x = "Year", y = "Attendance Rate (%)") +
  scale_x_continuous(breaks = seq(2015, 2024, 1))

# Plot 3: Pre-crisis vs Crisis comparison
p3_econ_compare <- econ_summary %>%
  select(Economic_Period_Group, Mean_GPA, Mean_Attendance) %>%
  pivot_longer(cols = c(Mean_GPA, Mean_Attendance), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(Metric = recode(Metric, 
                         "Mean_GPA" = "GPA (0-4 scale)",
                         "Mean_Attendance" = "Attendance (0-1 scale)")) %>%
  ggplot(aes(x = Economic_Period_Group, y = Value, fill = Economic_Period_Group)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  facet_wrap(~ Metric, scales = "free_y") +
  scale_fill_manual(values = c("Pre-Crisis (2010-2017)" = "#3498db",
                                "Crisis Period (2018-2024)" = "#e74c3c")) +
  labs(title = "Performance Comparison: Pre-Crisis vs Crisis Period",
       x = NULL, y = "Value") +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 4: Department impact
p4_econ_dept <- ggplot(econ_by_dept %>% filter(!is.na(GPA_Change)),
                       aes(x = reorder(Department, GPA_Change), y = GPA_Change,
                           fill = GPA_Change > 0)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#27ae60", "FALSE" = "#e74c3c"),
                    labels = c("Decrease", "Increase")) +
  labs(title = "Department-Specific Impact of Economic Crisis",
       subtitle = "GPA Change: Crisis Period vs Pre-Crisis",
       x = "Department", y = "GPA Change", fill = "Direction") +
  geom_hline(yintercept = 0, linetype = "dashed")

# Save plots
ggsave("Q2_Economic_GPA_Trend.png", p1_econ_trend, width = 12, height = 6, dpi = 300)
ggsave("Q2_Economic_Attendance_Trend.png", p2_econ_attend, width = 12, height = 6, dpi = 300)
ggsave("Q2_Economic_Comparison.png", p3_econ_compare, width = 10, height = 6, dpi = 300)
ggsave("Q2_Economic_Department_Impact.png", p4_econ_dept, width = 10, height = 8, dpi = 300)

cat("\nQuestion 2 plots saved!\n")

# ============================================================================
# QUESTION 3: HATAY EARTHQUAKE EFFECT (Spring 2023)
# ============================================================================

cat("\n")
cat(rep("=", 80), "\n", sep = "")
cat("QUESTION 3: HATAY EARTHQUAKE EFFECT (February 2023)\n")
cat(rep("=", 80), "\n\n", sep = "")

# Focus on Spring semesters for comparison
spring_data <- grades %>%
  filter(Semester == "Spring") %>%
  mutate(Earthquake_Period = ifelse(Year == 2023, "Earthquake (Spring 2023)", "Other Years"))

# Summary statistics
earthquake_summary <- spring_data %>%
  group_by(Earthquake_Period) %>%
  summarise(
    N = n(),
    Mean_GPA = mean(GPA, na.rm = TRUE),
    SD_GPA = sd(GPA, na.rm = TRUE),
    Mean_Attendance = mean(Attendance, na.rm = TRUE) * 100,
    SD_Attendance = sd(Attendance, na.rm = TRUE) * 100,
    Pass_Rate = mean(PassFail == "Pass", na.rm = TRUE) * 100
  )

print(earthquake_summary)

# T-test
eq_test <- t.test(GPA ~ Earthquake_Period, data = spring_data)
cat("\nT-test for GPA difference:\n")
cat("t-statistic:", round(eq_test$statistic, 3), "\n")
cat("p-value:", format.pval(eq_test$p.value, digits = 4), "\n\n")

# Attendance comparison
eq_attend_test <- t.test(Attendance ~ Earthquake_Period, data = spring_data)
cat("T-test for Attendance difference:\n")
cat("t-statistic:", round(eq_attend_test$statistic, 3), "\n")
cat("p-value:", format.pval(eq_attend_test$p.value, digits = 4), "\n\n")

# Department-specific impact
eq_by_dept <- spring_data %>%
  group_by(Department, Earthquake_Period) %>%
  summarise(Mean_GPA = mean(GPA, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Earthquake_Period, values_from = Mean_GPA) %>%
  mutate(GPA_Change = `Earthquake (Spring 2023)` - `Other Years`)

cat("Department-specific earthquake impact:\n")
print(eq_by_dept %>% arrange(desc(GPA_Change)), n = Inf)

# Year-by-year Spring semester comparison
spring_yearly <- grades %>%
  filter(Semester == "Spring") %>%
  group_by(Year) %>%
  summarise(
    Mean_GPA = mean(GPA, na.rm = TRUE),
    Mean_Attendance = mean(Attendance, na.rm = TRUE) * 100,
    N = n()
  )

# PLOTS FOR QUESTION 3

# Plot 1: Spring semester GPA over years with earthquake marker
p1_eq_trend <- ggplot(spring_yearly, aes(x = Year, y = Mean_GPA)) +
  geom_line(size = 1.2, color = "#3498db") +
  geom_point(size = 3, color = "#2c3e50") +
  geom_point(data = spring_yearly %>% filter(Year == 2023), 
             aes(x = Year, y = Mean_GPA), 
             size = 5, color = "#e74c3c") +
  geom_vline(xintercept = 2023, linetype = "dashed", color = "#e74c3c") +
  annotate("text", x = 2023, y = max(spring_yearly$Mean_GPA) * 0.95,
           label = "Hatay Earthquake", angle = 90, vjust = -0.5, color = "#e74c3c") +
  labs(title = "Spring Semester GPA Trend: Earthquake Impact",
       subtitle = "Red point indicates Spring 2023 (earthquake semester)",
       x = "Year", y = "Mean GPA") +
  scale_x_continuous(breaks = seq(2010, 2024, 2))

# Plot 2: Attendance comparison for Spring semesters
p2_eq_attend_trend <- ggplot(spring_yearly, aes(x = Year, y = Mean_Attendance)) +
  geom_line(size = 1.2, color = "#27ae60") +
  geom_point(size = 3, color = "#27ae60") +
  geom_point(data = spring_yearly %>% filter(Year == 2023),
             aes(x = Year, y = Mean_Attendance),
             size = 5, color = "#e74c3c") +
  geom_vline(xintercept = 2023, linetype = "dashed", color = "#e74c3c") +
  labs(title = "Spring Semester Attendance: Earthquake Impact",
       subtitle = "Comparing Spring 2023 to other years",
       x = "Year", y = "Attendance Rate (%)") +
  scale_x_continuous(breaks = seq(2010, 2024, 2))

# Plot 3: Side-by-side comparison
p3_eq_compare <- earthquake_summary %>%
  select(Earthquake_Period, Mean_GPA, Mean_Attendance) %>%
  pivot_longer(cols = c(Mean_GPA, Mean_Attendance),
               names_to = "Metric", values_to = "Value") %>%
  mutate(Metric = recode(Metric,
                         "Mean_GPA" = "GPA",
                         "Mean_Attendance" = "Attendance (%)")) %>%
  ggplot(aes(x = Earthquake_Period, y = Value, fill = Earthquake_Period)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  facet_wrap(~ Metric, scales = "free_y") +
  scale_fill_manual(values = c("Earthquake (Spring 2023)" = "#e74c3c",
                                "Other Years" = "#3498db")) +
  labs(title = "Performance Comparison: Earthquake vs Other Spring Semesters",
       x = NULL, y = "Value") +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 4: Department impact
p4_eq_dept <- ggplot(eq_by_dept %>% filter(!is.na(GPA_Change)),
                     aes(x = reorder(Department, GPA_Change), y = GPA_Change,
                         fill = GPA_Change > 0)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#27ae60", "FALSE" = "#e74c3c"),
                    labels = c("Decrease", "Increase")) +
  labs(title = "Department-Specific Earthquake Impact",
       subtitle = "GPA Change: Spring 2023 vs Other Spring Semesters",
       x = "Department", y = "GPA Change", fill = "Direction") +
  geom_hline(yintercept = 0, linetype = "dashed")

# Save plots
ggsave("Q3_Earthquake_GPA_Trend.png", p1_eq_trend, width = 12, height = 6, dpi = 300)
ggsave("Q3_Earthquake_Attendance_Trend.png", p2_eq_attend_trend, width = 12, height = 6, dpi = 300)
ggsave("Q3_Earthquake_Comparison.png", p3_eq_compare, width = 10, height = 6, dpi = 300)
ggsave("Q3_Earthquake_Department_Impact.png", p4_eq_dept, width = 10, height = 8, dpi = 300)

cat("\nQuestion 3 plots saved!\n")

