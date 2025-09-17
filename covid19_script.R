rm(list=ls()) # removes all variables stored previously
library(Hmisc) # import

install.packages("Hmisc")
library(Hmisc)
library(ggplot2) # for advanced plotting
library(dplyr) # for data manipulation
library(gridExtra) # for combining plots
library(RColorBrewer) # for color palettes
library(scales)
setwd("~/Desktop/Projects/R")

data <- read.csv("COVID19_line_list_data.csv", stringsAsFactors = FALSE)
head(data)

# cleaned up death column
data$death_dummy <- as.integer(data$death != 0)
# death rate
sum(data$death_dummy) / nrow(data)

# AGE
# claim: people who die are older
dead = subset(data, death_dummy == 1)
alive = subset(data, death_dummy == 0)
mean(dead$age, na.rm = TRUE)
mean(alive$age, na.rm = TRUE)

# is this statistically significant?
t.test(alive$age, dead$age, alternative="two.sided", conf.level = 0.99)

# normally, if p-value < 0.05, we reject null hypothesis
# here, p-value ~ 0, so we reject the null hypothesis and 
# conclude that this is statistically significant

# GENDER
# claim: gender has no effect
men = subset(data, gender == "male")
women = subset(data, gender == "female")
mean(men$death_dummy, na.rm = TRUE) 
mean(women$death_dummy, na.rm = TRUE)
#men have a death rate of 8.5% and women 3.6%

# is this statistically significant?
t.test(men$death_dummy, women$death_dummy, alternative="two.sided", conf.level = 0.99)
# 99% confidence: men have from 0.8% to 8.8% higher chance
# of dying.
# p-value = 0.002 < 0.05, so this is statistically
# significant


data_viz <- data %>%
  filter(!is.na(age), !is.na(gender), !is.na(death_dummy)) %>%
  mutate(
    age_group = case_when(
      age < 30 ~ "0-29",
      age < 50 ~ "30-49", 
      age < 70 ~ "50-69",
      TRUE ~ "70+"
    ),
    age_group = factor(age_group, levels = c("0-29", "30-49", "50-69", "70+")),
    gender = factor(gender, levels = c("male", "female")),
    outcome = ifelse(death_dummy == 1, "Deceased", "Survived"),
    outcome = factor(outcome, levels = c("Survived", "Deceased"))
  )

#Visualizations:

# Histogram of ages
ggplot(data_viz, aes(x = age)) +        # choose the data and map 'age' to the x-axis
  geom_histogram(bins = 20,              # draw a histogram with 20 bins (bars)
                 fill = "#4C78A8",       # bar color
                 color = "white") +      # white borders around bars
  labs(title = "Age Distribution of Patients",
       x = "Age (years)",
       y = "Count of patients") +        # axis labels
  theme_minimal()    
ggsave("/Users/viraldalal/Desktop/Projects/R/age_hist.png", width = 8, height = 5, dpi = 300)


# Count of patients by age group
ggplot(data_viz, aes(x = age_group)) +   # put age_group on the x-axis
  geom_bar(fill = "#72B7B2",             # bar chart (counts rows per group automatically)
           color = "white") +
  labs(title = "Number of Patients by Age Group",
       x = "Age group",
       y = "Count of patients") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/patient_count.png", width = 8, height = 5, dpi = 300)


# Calculate death rate by age group (simple summary)
death_rate_by_age <- data_viz %>%
  group_by(age_group) %>%                 # group rows by age group
  summarise(death_rate = mean(death_dummy), .groups = "drop")  # average of 0/1 = rate
# Plot the death rate by age group
ggplot(death_rate_by_age, aes(x = age_group, y = death_rate)) +
  geom_col(fill = "#E45756") +            # column (bar) chart using pre-summarized values
  scale_y_continuous(labels = scales::percent_format()) +  # show y as percentages
  labs(title = "Death Rate by Age Group",
       x = "Age group",
       y = "Death rate") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/death_rate_by_age.png", width = 8, height = 5, dpi = 300)

knitr::kable(death_rate_by_age, digits = 3, caption = "Death Rate by Age Group")

print(death_rate_by_age)

# Calculate death rate by gender
death_rate_by_gender <- data_viz %>%
  group_by(gender) %>%
  summarise(death_rate = mean(death_dummy), .groups = "drop")

# Plot the death rate by gender
ggplot(death_rate_by_gender, aes(x = gender, y = death_rate, fill = gender)) +
  geom_col() +
  scale_fill_manual(values = c("male" = "#4C78A8", "female" = "#F28E2B")) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Death Rate by Gender",
       x = "Gender",
       y = "Death rate") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("/Users/viraldalal/Desktop/Projects/R/death_rate_by_gender.png", width = 8, height = 5, dpi = 300)


# Boxplot of age by outcome
ggplot(data_viz, aes(x = outcome, y = age, fill = outcome)) +
  geom_boxplot(alpha = 0.8) +             # draw boxplots for each outcome
  scale_fill_manual(values = c("Survived" = "#59A14F", "Deceased" = "#E15759")) +
  labs(title = "Age Distribution by Outcome",
       x = "Outcome",
       y = "Age (years)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("/Users/viraldalal/Desktop/Projects/R/age_by_outcome.png", width = 8, height = 5, dpi = 300)


# plot showing within each age group, how many survived vs deceased
ggplot(data_viz, aes(x = age_group, fill = outcome)) +
  geom_bar(position = "fill") +  # 'fill' shows proportions stacked to 100%
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = c("Survived" = "#59A14F", "Deceased" = "#E15759")) +
  labs(title = "Outcome Proportions by Age Group",
       x = "Age group", y = "Proportion", fill = "Outcome") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/age_group_outcome.png", width = 8, height = 5, dpi = 300)

#plot showing age distribution separately for survived vs deceased
ggplot( , aes(x = age)) +
  geom_histogram(bins = 20, fill = "#4C78A8", color = "white") +
  facet_wrap(~ outcome, ncol = 1, scales = "free_y") +
  labs(title = "Age Distribution by Outcome",
       x = "Age (years)", y = "Count") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/age_distribution.png", width = 8, height = 5, dpi = 300)

# logistic regression model for predicting whether a person has covid or not
names(data)

# Step 1: Prepare the modeling dataset
# Keep only the variables we need and remove missing values
model_data <- data %>%
  select(death_dummy, age, gender) %>%
  filter(!is.na(death_dummy), !is.na(age), !is.na(gender)) %>%
  mutate(gender = factor(gender, levels = c("male", "female")))

# Check our data
cat("Model dataset shape:", nrow(model_data), "rows\n")
cat("Death rate in dataset:", round(mean(model_data$death_dummy) * 100, 1), "%\n")

# Step 2: Split into training (80%) and testing (20%) sets
set.seed(123) 
n <- nrow(model_data)
train_size <- floor(0.8 * n)
train_indices <- sample(seq_len(n), size = train_size)

train_data <- model_data[train_indices, ]
test_data  <- model_data[-train_indices, ]

cat("Training set:", nrow(train_data), "rows\n")
cat("Testing set:", nrow(test_data), "rows\n")

# Step 3: Train the logistic regression model
# Formula: log-odds(death) = β₀ + β₁×age + β₂×gender_female
model <- glm(death_dummy ~ age + gender, 
             data = train_data, 
             family = binomial(link = "logit"))

# Step 4: View model results
cat("\n=== MODEL SUMMARY ===\n")
summary(model)

# Step 4: Print model accuracy
test_data$pred_prob  <- predict(model, newdata = test_data, type = "response")
test_data$pred_class <- ifelse(test_data$pred_prob >= 0.5, 1, 0)

accuracy <- mean(test_data$pred_class == test_data$death_dummy)
cat(sprintf("Model accuracy: %.1f%% (%d/%d correct)\n",
            accuracy * 100,
            sum(test_data$pred_class == test_data$death_dummy),
            nrow(test_data)))

#model trained had 92.7% accuracy!

