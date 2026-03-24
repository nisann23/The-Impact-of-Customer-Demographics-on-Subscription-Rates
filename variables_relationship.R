library(readr)
library(dplyr)
library(ggplot2)
library(broom)

# 1) Load data
df <- read_csv("processed_bank_data.csv")

# 2) Make target numeric (yes=1, no=0)
df$y <- ifelse(df$y == "yes", 1, 0)

# 3) Model: subscription ~ age (logistic regression)
m1 <- glm(y ~ age, data = df, family = binomial)
summary(m1)

exp(coef(m1))


# 4) Stronger model with controls
m2 <- glm(y ~ age + balance + housing + loan + marital + education,
          data = df, family = binomial)
summary(m2)

exp(coef(m2))

# 5) Simple plot: predicted probability vs age (from m1)
ages <- data.frame(age = seq(min(df$age), max(df$age), 1))
ages$prob <- predict(m1, newdata = ages, type = "response")

ggplot(ages, aes(age, prob)) + geom_line() +
  labs(title="Probability of subscription by age",
       x="Age", y="Predicted probability")
