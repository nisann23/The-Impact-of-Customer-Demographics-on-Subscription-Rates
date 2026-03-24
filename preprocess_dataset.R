library(readxl)
library(dplyr)

file_name <- "bank-full.xlsx"

if (file.exists(file_name)) {
  raw_data <- read_excel(file_name)
} else {
  raw_data <- read_excel(file.choose())
}

names(raw_data) <- tolower(names(raw_data))

processed_data <- raw_data %>%
  select(age, job, marital, education, balance, housing, loan, contact, y) %>%
  mutate(
    job = as.factor(job),
    marital = as.factor(marital),
    education = as.factor(education),
    housing = as.factor(housing),
    loan = as.factor(loan),
    contact = as.factor(contact),
    y = as.factor(y)
  )

write.csv(processed_data, "processed_bank_data.csv", row.names = FALSE)