library(dplyr)
library(ggplot2)
library(summarytools)

# --- Data Loading ---
file_name <- "processed_bank_data.csv"

if (file.exists(file_name)) {
  bank_data <- read.csv(file_name, stringsAsFactors = FALSE)
} else {
  message("Local file not found. Please select the preprocessed CSV file.")
  bank_data <- read.csv(file.choose(), stringsAsFactors = FALSE)
}

# bank_data overview
glimpse(bank_data)

# =======================================
# 1. GENERAL DESCRIPTIVE STATISTICS
# =======================================

bank_data[] <- lapply(bank_data, function(x) {   
  if (is.character(x)) as.factor(x) else x
})

summary(bank_data)

#some standard deviations 

cat("\n--- Age Standard Deviation and Variance ---\n")
cat("Standard Deviation:", sd(bank_data$age), "\n")
cat("\n--- Balance Dispersion ---\n")
cat("Standard Deviation (Balance):", sd(bank_data$balance, na.rm = TRUE), "\n")

# Descriptive stats for categorical variables
categorical_vars <- c("job", "marital", "education", "housing", "loan", "contact", "y")

for (var in categorical_vars) {
  cat("\n--- Variable:", var, "---\n")
  freq <- table(bank_data[[var]])
  perc <- prop.table(freq) * 100
  print(data.frame(Frequency=freq, Percentage=round(perc,1)))
  cat("Mode:", names(freq)[which.max(freq)], "\n")
  cat("Missing/Unknown values:", sum(bank_data[[var]]=="unknown"), "\n")
}

# Target variable analysis
cat("\n--- Subscription Frequency ---\n")
prop.table(table(bank_data$y))
# Observation: About 88% of clients did not subscribe, ~12% subscribed.

# Age distribution plot
ggplot(bank_data, aes(x = age)) +
  geom_histogram(binwidth = 5, fill = "royalblue", color = "black") +
  theme_minimal() +
  labs(
    title = "Age Distribution of Customers",
    x = "Age",
    y = "Number of Customers"
  )
# Observation: Slightly right-skewed distribution, concentrated around 30-40 years.

# ===============================================================
# 2. DESCRIPTIVE STATISTICS BY SUBSCRIPTION STATUS
# ===============================================================

# Age statistics by subscription status
age_by_sub <- bank_data %>%
  group_by(y) %>%
  summarise(
    count = n(),
    mean_age = mean(age, na.rm = TRUE),
    median_age = median(age, na.rm = TRUE),
    sd_age = sd(age, na.rm = TRUE),
    min_age = min(age, na.rm = TRUE),
    max_age = max(age, na.rm = TRUE)
  )
print(age_by_sub)

# Observation:
# - Subscribers have a slightly higher mean age than non-subscribers.
# - Age spread is slightly larger for subscribers.
# - Median is slightly below the mean, indicating a slightly right-skewed distribution.

# ===============================================================
# 3. VOLUME AND SUBSCRIPTION RATE BY AGE GROUP
# ===============================================================

# Create age groups
bank_data <- bank_data %>%
  mutate(age_group = cut(age, breaks = c(0, 30, 40, 50, 60, Inf), right = FALSE,
                         labels = c("0-29", "30-39", "40-49", "50-59", "60+")))

# Calculate volume and subscription rate
age_summary <- bank_data %>%
  group_by(age_group) %>%
  summarise(
    total = n(),
    subscribed = sum(y == "yes", na.rm = TRUE), 
    rate = subscribed / total
  )

print(age_summary)

# Observation:
# - Age group 30-39 represents the largest number of customers contacted.
# - Age group 60+ has the highest subscription proportion.
# - These are descriptive observations illustrating subscription distribution by age group.

# Comparative graph: Volume vs Subscription Rate
ggplot(age_summary, aes(x = age_group)) +
  geom_bar(aes(y = total), stat = "identity", fill = "black", alpha = 0.7) +
  geom_point(aes(y = rate * max(total), color = "Subscription Rate"), size = 3) +
  scale_y_continuous(
    name = "Number of Customers (Bars)",
    sec.axis = sec_axis(~./max(age_summary$total), name = "Subscription Rate (Points)")
  ) +
  theme_minimal() +
  labs(
    title = "Volume and Subscription Rate by Age Group",
    x = "Age Group"
  ) +
  scale_color_manual("", values = "red")

# Bar height shows total customers per age group, while red points represent the subscription rate in each group.



