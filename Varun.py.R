# Screens 4 Life - EDA Test Validation in R
# This script independently validates the Python EDA results
# by computing the same metrics and producing the same plots

# Load required libraries
library(readr)
library(readxl)
library(ggplot2)

# Load both factory datasets
factory0 <- read_csv("Screens4Life_0F.csv")
factory1 <- read_excel("Screens4Life_1F.xlsx")

# Check column names
cat("Factory 0 columns:\n")
print(names(factory0))
cat("\nFactory 1 columns:\n")
print(names(factory1))

# Combine both datasets
combined <- rbind(factory0, factory1)

cat("\n--- Dataset Overview ---\n")
cat("Factory 0 rows:", nrow(factory0), "\n")
cat("Factory 1 rows:", nrow(factory1), "\n")
cat("Combined rows:", nrow(combined), "\n")
cat("Combined columns:", ncol(combined), "\n")

# Rename columns for easier use
names(combined)[names(combined) == "Raise (1=Yes; 0=Redundancy)"] <- "Raise"
names(combined)[names(combined) == "Factory_Loc"] <- "FactoryLocation"

# Check for missing values
cat("\n--- Missing Values per Column ---\n")
for (col in names(combined)) {
  n_missing <- sum(is.na(combined[[col]]))
  if (n_missing > 0) {
    cat(" ", col, ":", n_missing, "missing\n")
  }
}
cat("Total missing:", sum(is.na(combined)), "\n")

# Check for duplicate rows
cat("\nDuplicate rows:", sum(duplicated(combined)), "\n")

# Print raw data metrics before cleaning
cat("\n")
cat("=============================================\n")
cat("  EDA VALIDATION - RAW DATA (before cleaning)\n")
cat("=============================================\n")

cat("\nAverage Years of Experience:",
    round(mean(combined$YearsExperience, na.rm = TRUE), 2), "\n")
cat("Average Defect Rate (percent):",
    round(mean(combined[["DefectRate(%)"]], na.rm = TRUE), 2), "\n")
cat("Average Punctuality (percent):",
    round(mean(combined[["Punctuality(%)"]], na.rm = TRUE), 2), "\n")
cat("Average Units Produced Per Hour:",
    round(mean(combined$UnitsProducedPerHour, na.rm = TRUE), 2), "\n")
cat("Average Current Salary:",
    round(mean(combined$CurrentSalary, na.rm = TRUE), 2), "\n")

cat("\nShift Flexibility Counts:\n")
print(table(combined$ShiftFlexibility))

cat("\nRaise Distribution:\n")
print(table(combined$Raise))

# Summary statistics
cat("\n--- Summary Statistics ---\n")
cat("\nUnits Produced Per Hour:\n")
print(summary(combined$UnitsProducedPerHour))
cat("\nDefect Rate:\n")
print(summary(combined[["DefectRate(%)"]]))
cat("\nPunctuality:\n")
print(summary(combined[["Punctuality(%)"]]))
cat("\nCurrent Salary:\n")
print(summary(combined$CurrentSalary))
cat("\nYears Experience:\n")
print(summary(combined$YearsExperience))


# =============================================
# DATA CLEANING (same steps as Python notebook)
# =============================================

# Remove duplicates
cleaned <- combined[!duplicated(combined), ]
cat("\nRows after removing duplicates:", nrow(cleaned), "\n")

# Impute numeric missing values with median
numeric_cols <- c("UnitsProducedPerHour", "DefectRate(%)", "OnTimeCompletion(%)",
                  "YearsExperience", "Age", "AbsenteeismRate(days/year)",
                  "Punctuality(%)", "CurrentSalary")

for (col in numeric_cols) {
  n_missing <- sum(is.na(cleaned[[col]]))
  if (n_missing > 0) {
    med_val <- median(cleaned[[col]], na.rm = TRUE)
    cleaned[[col]][is.na(cleaned[[col]])] <- med_val
    cat("  Filled", col, ":", n_missing, "missing with median", round(med_val, 2), "\n")
  }
}

# Impute categorical missing values with mode
get_mode <- function(x) {
  x <- x[!is.na(x)]
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

for (col in c("Gender", "Ethnicity")) {
  n_missing <- sum(is.na(cleaned[[col]]))
  if (n_missing > 0) {
    mode_val <- get_mode(cleaned[[col]])
    cleaned[[col]][is.na(cleaned[[col]])] <- mode_val
    cat("  Filled", col, ":", n_missing, "missing with mode", mode_val, "\n")
  }
}

cat("\nMissing values after imputation:", sum(is.na(cleaned)), "\n")

# Standardise ShiftFlexibility
cleaned$ShiftFlexibility <- trimws(cleaned$ShiftFlexibility)
flex_map <- c("L" = "Low", "M" = "Medium", "H" = "High",
              "Low" = "Low", "Medium" = "Medium", "High" = "High")
cleaned$ShiftFlexibility <- flex_map[cleaned$ShiftFlexibility]

# Standardise Gender and Ethnicity
cleaned$Gender <- trimws(cleaned$Gender)
cleaned$Ethnicity <- trimws(cleaned$Ethnicity)

# Cap outliers using IQR method
outlier_cols <- c("UnitsProducedPerHour", "DefectRate(%)", "OnTimeCompletion(%)",
                  "AbsenteeismRate(days/year)", "Punctuality(%)", "CurrentSalary")

for (col in outlier_cols) {
  Q1 <- quantile(cleaned[[col]], 0.25)
  Q3 <- quantile(cleaned[[col]], 0.75)
  IQR_val <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_val
  upper <- Q3 + 1.5 * IQR_val
  n_outliers <- sum(cleaned[[col]] < lower | cleaned[[col]] > upper)
  cleaned[[col]] <- pmax(pmin(cleaned[[col]], upper), lower)
  cat("  ", col, ":", n_outliers, "outliers capped\n")
}


# =============================================
# POST-CLEANING METRICS
# =============================================

cat("\n")
cat("=============================================\n")
cat("  EDA VALIDATION - AFTER CLEANING\n")
cat("=============================================\n")

cat("\nTotal employees:", nrow(cleaned), "\n")
cat("Average Years of Experience:",
    round(mean(cleaned$YearsExperience), 2), "\n")
cat("Average Defect Rate:",
    round(mean(cleaned[["DefectRate(%)"]]), 2), "\n")
cat("Average Punctuality:",
    round(mean(cleaned[["Punctuality(%)"]]), 2), "\n")
cat("Average Units Produced Per Hour:",
    round(mean(cleaned$UnitsProducedPerHour), 2), "\n")
cat("Average Current Salary:",
    round(mean(cleaned$CurrentSalary), 2), "\n")

cat("\nShift Flexibility Counts after standardisation:\n")
print(table(cleaned$ShiftFlexibility))

cat("\nRaise Counts:\n")
print(table(cleaned$Raise))


# =============================================
# PLOTS - Matching Required Python EDA Only
# =============================================

# Convert Raise to a factor for plotting
cleaned$Raise_Label <- factor(cleaned$Raise, levels = c(0, 1),
                              labels = c("No Raise", "Raise"))

# Convert ShiftFlexibility to ordered factor
cleaned$ShiftFlexibility <- factor(cleaned$ShiftFlexibility,
                                   levels = c("Low", "Medium", "High"))

# Set a clean theme for all plots
theme_set(theme_minimal(base_size = 12))


# Plot 1: Distribution of Units Produced Per Hour (histogram)
cat("\nPlot 1: Units Produced Per Hour - Histogram\n")
avg_units <- mean(cleaned$UnitsProducedPerHour)

p1 <- ggplot(cleaned, aes(x = UnitsProducedPerHour)) +
  geom_histogram(bins = 25, fill = "steelblue", colour = "white", alpha = 0.8) +
  geom_vline(xintercept = avg_units, colour = "red", linetype = "dashed", linewidth = 1) +
  annotate("text", x = avg_units + 2, y = Inf, vjust = 2,
           label = paste("Mean:", round(avg_units, 2)), colour = "red") +
  labs(title = "Distribution of Units Produced Per Hour",
       x = "Units Produced Per Hour", y = "Frequency")
print(p1)


# Plot 2: Units Produced Per Hour by Raise Decision (boxplot)
cat("Plot 2: Units Produced Per Hour by Raise Decision - Boxplot\n")

p2 <- ggplot(cleaned, aes(x = Raise_Label, y = UnitsProducedPerHour, fill = Raise_Label)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("No Raise" = "#e74c3c", "Raise" = "#2ecc71")) +
  labs(title = "Units Per Hour by Raise Decision",
       x = "Raise Decision", y = "Units Produced Per Hour") +
  theme(legend.position = "none")
print(p2)


# Plot 3: Distribution of Defect Rate (histogram)
cat("Plot 3: Defect Rate - Histogram\n")
avg_defect <- mean(cleaned[["DefectRate(%)"]])

p3 <- ggplot(cleaned, aes(x = cleaned[["DefectRate(%)"]])) +
  geom_histogram(bins = 25, fill = "tomato", colour = "white", alpha = 0.8) +
  geom_vline(xintercept = avg_defect, colour = "navy", linetype = "dashed", linewidth = 1) +
  annotate("text", x = avg_defect + 0.3, y = Inf, vjust = 2,
           label = paste("Mean:", round(avg_defect, 2), "%"), colour = "navy") +
  labs(title = "Distribution of Employee Defect Rate",
       x = "Defect Rate (%)", y = "Frequency")
print(p3)


# Plot 4: Distribution of Punctuality (histogram)
cat("Plot 4: Punctuality - Histogram\n")
avg_punct <- mean(cleaned[["Punctuality(%)"]])

p4 <- ggplot(cleaned, aes(x = cleaned[["Punctuality(%)"]])) +
  geom_histogram(bins = 25, fill = "mediumseagreen", colour = "white", alpha = 0.8) +
  geom_vline(xintercept = avg_punct, colour = "red", linetype = "dashed", linewidth = 1) +
  annotate("text", x = avg_punct + 1, y = Inf, vjust = 2,
           label = paste("Mean:", round(avg_punct, 2), "%"), colour = "red") +
  labs(title = "Distribution of Punctuality",
       x = "Punctuality (%)", y = "Frequency")
print(p4)


# Plot 5: Punctuality by Raise Decision (boxplot)
cat("Plot 5: Punctuality by Raise Decision - Boxplot\n")

p5 <- ggplot(cleaned, aes(x = Raise_Label, y = cleaned[["Punctuality(%)"]], fill = Raise_Label)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("No Raise" = "#e74c3c", "Raise" = "#2ecc71")) +
  labs(title = "Punctuality by Raise Decision",
       x = "Raise Decision", y = "Punctuality (%)") +
  theme(legend.position = "none")
print(p5)


# Plot 6: Shift Flexibility Bar Chart
cat("Plot 6: Shift Flexibility - Bar Chart\n")

flex_data <- as.data.frame(table(cleaned$ShiftFlexibility))
names(flex_data) <- c("Flexibility", "Count")

p6 <- ggplot(flex_data, aes(x = Flexibility, y = Count, fill = Flexibility)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_text(aes(label = Count), vjust = -0.5, fontface = "bold") +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Shift Flexibility Category Counts",
       x = "Shift Flexibility", y = "Number of Employees") +
  theme(legend.position = "none")
print(p6)


# Plot 7: Distribution of Current Salary (histogram)
cat("Plot 7: Current Salary - Histogram\n")
avg_salary <- mean(cleaned$CurrentSalary)

p7 <- ggplot(cleaned, aes(x = CurrentSalary)) +
  geom_histogram(bins = 25, fill = "goldenrod", colour = "white", alpha = 0.8) +
  geom_vline(xintercept = avg_salary, colour = "red", linetype = "dashed", linewidth = 1) +
  annotate("text", x = avg_salary + 200, y = Inf, vjust = 2,
           label = paste("Mean:", round(avg_salary, 0)), colour = "red") +
  labs(title = "Distribution of Current Salary",
       x = "Annual Salary", y = "Frequency")
print(p7)


# Plot 8: Salary by Raise Decision (boxplot)
cat("Plot 8: Salary by Raise Decision - Boxplot\n")

p8 <- ggplot(cleaned, aes(x = Raise_Label, y = CurrentSalary, fill = Raise_Label)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("No Raise" = "#e74c3c", "Raise" = "#2ecc71")) +
  labs(title = "Salary by Raise Decision",
       x = "Raise Decision", y = "Annual Salary") +
  theme(legend.position = "none")
print(p8)


# Plot 9: Raise Class Distribution (bar chart)
cat("Plot 9: Raise Distribution - Bar Chart\n")

raise_data <- as.data.frame(table(cleaned$Raise_Label))
names(raise_data) <- c("Decision", "Count")
raise_data$Percent <- round(raise_data$Count / sum(raise_data$Count) * 100, 1)

p9 <- ggplot(raise_data, aes(x = Decision, y = Count, fill = Decision)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_text(aes(label = paste(Count, " (", Percent, "%)", sep = "")),
            vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = c("No Raise" = "#e74c3c", "Raise" = "#2ecc71")) +
  labs(title = "Target Variable: Raise Decision Distribution",
       x = "Decision", y = "Number of Employees") +
  theme(legend.position = "none")
print(p9)


# Plot 10: Correlation Heatmap
cat("Plot 10: Correlation Heatmap\n")

# Select only numeric columns for correlation
numeric_data <- cleaned[, c("FactoryLocation", "UnitsProducedPerHour", "DefectRate(%)",
                            "OnTimeCompletion(%)", "YearsExperience",
                            "AbsenteeismRate(days/year)", "Punctuality(%)",
                            "CurrentSalary", "Age", "Raise")]

corr_mat <- cor(numeric_data, use = "complete.obs")

# Print correlations with Raise
cat("\nFeature correlations with Raise (descending):\n")
raise_corrs <- sort(corr_mat[, "Raise"], decreasing = TRUE)
raise_corrs <- raise_corrs[names(raise_corrs) != "Raise"]
for (i in seq_along(raise_corrs)) {
  cat("  ", names(raise_corrs)[i], ":", round(raise_corrs[i], 3), "\n")
}

# Reshape correlation matrix for ggplot heatmap
corr_melted <- reshape2::melt(corr_mat)
names(corr_melted) <- c("Var1", "Var2", "Correlation")

# Only show lower triangle
corr_melted$Correlation[upper.tri(corr_mat)] <- NA

p10 <- ggplot(corr_melted, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(is.na(Correlation), "", round(Correlation, 2))),
            size = 2.8) +
  scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                       midpoint = 0, na.value = "white",
                       limits = c(-1, 1)) +
  labs(title = "Correlation Heatmap - Numeric Features") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 8),
        axis.text.y = element_text(size = 8),
        axis.title = element_blank())
print(p10)