# ==============================================================================
# Script Name: inferential_statistics.R
# Purpose: Apply inferential statistics to test the hypothesis:
# "Older customers are more likely to subscribe to a term deposit"
# Inputs: processed_bank_data.csv
# Outputs: Console results (T-test, Logistic Regression) and visualization
# ==============================================================================

# Load necessary libraries
library(dplyr)
library(ggplot2)

# --- 1. DATA LOADING ---
file_name <- "processed_bank_data.csv"

# Check if file exists in the working directory
if (file.exists(file_name)) {
  dataset <- read.csv(file_name, stringsAsFactors = TRUE)
  print("Data loaded successfully.")
} else {
  # Fallback if file is not found automatically
  message("File not found. Please select 'processed_bank_data.csv' manually.")
  dataset <- read.csv(file.choose(), stringsAsFactors = TRUE)
}

# Ensure 'y' (target variable) is a factor and Age is numeric
# 'y' contains "yes" or "no"
str(dataset)

# ==============================================================================
# 2. METHOD 1: INDEPENDENT SAMPLES T-TEST
# ==============================================================================
# RATIONALE:
# Our hypothesis concerns a continuous variable (Age) and a binary group (y: yes/no).
# An independent t-test compares the mean age of the 'no' group vs. the 'yes' group.
# Null Hypothesis (H0): The mean age of subscribers is equal to non-subscribers.
# Alt. Hypothesis (H1): The mean age of subscribers is different (specifically higher).

print("==========================================")
print("RUNNING T-TEST (Comparison of Means)")
print("==========================================")

# Run t-test
t_test_result <- t.test(age ~ y, data = dataset)

# Print results
print(t_test_result)

# VISUALIZATION FOR T-TEST
# A boxplot helps visualize the difference in age distributions
boxplot_age <- ggplot(dataset, aes(x = y, y = age, fill = y)) +
  geom_boxplot() +
  labs(title = "Distribution of Age by Subscription Status",
       subtitle = "Visualizing if subscribers tend to be older",
       x = "Subscribed (y)",
       y = "Age") +
  theme_minimal()

print(boxplot_age)

# ==============================================================================
# 3. METHOD 2: LOGISTIC REGRESSION (GLM)
# ==============================================================================
# RATIONALE:
# Logistic regression is ideal for predicting a binary outcome (yes/no) based on
# a predictor (age). The coefficient for 'age' will tell us the direction and
# strength of the relationship.
# If the coefficient is POSITIVE and significant (p < 0.05), it confirms 
# that as age increases, the likelihood of subscribing increases.

print("==========================================")
print("RUNNING LOGISTIC REGRESSION")
print("==========================================")

# Build the model: y depends on age
# Family = binomial is mandatory for binary outcomes
logit_model <- glm(y ~ age, data = dataset, family = "binomial")

# Print summary to see Coefficients and P-values
summary(logit_model)

# ==============================================================================
# 4. AUTOMATED INTERPRETATION

print("==========================================")
print("FINAL INTERPRETATION")
print("==========================================")

# Extract p-value and coefficient for Age
# Note: Usually 'yes' is the second level factor, so positive coef means more likely to say yes
coef_age <- coef(logit_model)["age"]
p_val_age <- summary(logit_model)$coefficients["age", 4]

cat("Coefficient for Age:", coef_age, "\n")
cat("P-value for Age:", p_val_age, "\n\n")

if (p_val_age < 0.05 && coef_age > 0) {
  message("CONCLUSION: The hypothesis is SUPPORTED.")
  message("Statistical evidence suggests that older customers are significantly more likely to subscribe.")
  message("Reasoning: P-value is < 0.05 and the Age coefficient is positive.")
} else {
  message("CONCLUSION: The hypothesis is NOT supported by this specific linear test.")
  message("Check if the relationship is non-linear (e.g., U-shaped) or if p-value > 0.05.")
}