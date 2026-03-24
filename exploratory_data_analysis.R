# 1. Load Libraries
install.packages(c("ggplot2", "dplyr", "corrplot", "tidyverse"))
library(ggplot2)   # For all charts
library(dplyr)     # For data filtering and transforming
library(corrplot)  # For Correlation Matrix
data <- read.csv("processed_bank_data.csv", sep = ",", stringsAsFactors = TRUE)


# FIRST PLOT: Correlation Analysis


# Why: Correlation only works with numbers. 
# Our 'y' (success) is "yes/no". We change it to 1/0 so R can calculate its relationship.
data$target <- ifelse(data$y == "yes", 1, 0)

# Select only numerical variables available in your file

numeric_vars <- data %>% 
  select(age, balance, target)

# Compute the correlation matrix
# 'complete.obs' ensures that missing values do not cause errors.
cor_matrix <- cor(numeric_vars, use = "complete.obs")

# Visualize:
# Blue means a positive link, red means negative.
# Blue is the automatic default of the corrplot package for positive values.
# 'tl.srt = 45' slants the text labels for better readability.
corrplot(cor_matrix, method = "circle", type = "lower", 
         tl.col = "red", tl.srt = 45, 
         title = "\n Correlation Analysis Between Variables")


# SECOND PLOT: Age by Subscription Status


# We use a boxplot to see the age range of our customers.
# The dark cyan dots are 'outliers' (people who are much older or younger than average).
ggplot(data, aes(x = y, y = age, fill = y)) +
  geom_boxplot(outlier.colour = "darkcyan", outlier.shape = 16) +
  theme_minimal() +
  labs(title = "Distribution of Age by Subscription Status",
       subtitle = "Statistical Comparison of 'Yes' vs 'No' Respondent Profiles",
       x = "Did they subscribe to the term deposit?",
       y = "Age of the Client") +
  scale_fill_manual(values = c("no" = "blue", "yes" = "lightseagreen"))


# THIRD PLOT: Education vs Subscription Success


# Proportionate Bar Chart
# I used a proportionate chart to see the success percentage for each group.
# 'position = fill' makes all bars 100% so we can compare the success rate fairly.
ggplot(data, aes(x = education, fill = y)) +
  geom_bar(position = "fill") + 
  coord_flip() + # Flipped the chart so long education names fit better
  theme_minimal() +
  labs(title = "Conditional Probability of Subscription by Education",
       subtitle = "Relative success rates normalized to 100% per category",
       x = "Education Level",
       y = "Probability / Proportion") +
  scale_fill_manual(values = c("no" = "cyan4", "yes" = "cyan3"))









