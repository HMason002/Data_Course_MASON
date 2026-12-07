
### Assignment 9 ###

### Step 1: Load packages and Data
library(tidyverse)
library(performance)
library(easystats)

grad_data = read.csv("GradSchool_Admissions.csv")

### Step 2: Explore the data set
glimpse(grad_data)
summary(grad_data)

# Check for missing values
colSums(is.na(grad_data))

# Convert institution rank to a factor
grad_data = grad_data |>
  mutate(rank = factor(rank))

# Calculate overall admission rate
mean(grad_data$admit)

### Step 3: Create visual analyses of this data
ggplot(grad_data, aes(x = factor(admit), y = gre, fill = factor(admit))) +
  geom_boxplot() +
  scale_x_discrete(labels = c("Rejected", "Admitted")) +
  labs(
    title = "GRE Scores by Admission Status",
    x = "Admission Status",
    y = "GRE Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggplot(grad_data, aes(x = factor(admit), y = gpa, fill = factor(admit))) +
  geom_boxplot() +
  scale_x_discrete(labels = c("Rejected", "Admitted")) +
  labs(
    title = "GPA by Admission Status",
    x = "Admission Status",
    y = "GPA"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

rank_admission = grad_data |>
  group_by(rank) |>
  summarize(Admission_Rate = mean(admit))

ggplot(rank_admission, aes(x = rank, y = Admission_Rate, fill = rank)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Admission Rate by Institution Rank",
    x = "Institution Rank",
    y = "Admission Rate"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

### Step 4: Build the models

mod1 = glm(admit ~ gre, data = grad_data, family = binomial)
mod2 = glm(admit ~ gpa, data = grad_data, family = binomial)
mod3 = glm(admit ~ rank, data = grad_data, family = binomial)
mod4 = glm(admit ~ gre + gpa + rank, data = grad_data, family = binomial)
mod5 = glm(admit ~ gre * gpa * rank, data = grad_data, family = binomial)

step_model = step(mod5, direction = "both")

formula(step_model)

# Compare AIC
AIC(mod1, mod2, mod3, mod4, mod5, step_model)

# Compare model performance
compare_performance(mod1, mod2, mod3, mod4, mod5, step_model)

# Visualize model performance
compare_performance(mod1, mod2, mod3, mod4, mod5, step_model) |>
  plot()

### Step 5: Train and Test models
# Create an 80/20 training and testing split
set.seed(123)

train_index = sample(1:nrow(grad_data),
                     size = 0.8 * nrow(grad_data))

grad_train = grad_data[train_index, ]
grad_test = grad_data[-train_index, ]

# Fit models using training data
train_mod4 = update(mod4, data = grad_train)
train_mod5 = update(mod5, data = grad_train)
train_step = update(step_model, data = grad_train)

# Make predictions using testing data
grad_test$pred4 = predict(train_mod4, grad_test, type = "response")
grad_test$pred5 = predict(train_mod5, grad_test, type = "response")
grad_test$pred_step = predict(train_step, grad_test, type = "response")

# Add predicted probabilities to the original dataset
grad_data$predicted = predict(mod4, grad_data, type = "response")

# Visualize predicted admission probabilities
ggplot(grad_data, aes(x = gre, y = predicted, color = rank)) +
  geom_point(alpha = 0.7) +
  facet_wrap(~rank) +
  labs(
    title = "Predicted Probability of Graduate School Admission",
    x = "GRE Score",
    y = "Predicted Admission Probability",
    color = "Institution Rank"
  ) +
  theme_minimal() +
  theme(legend.position = "none")













