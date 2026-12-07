
      ### Assignment 9 ###

### Step 1: Load packages and Data
library(tidyverse)
library(performance)
library(easystats)

grad_data = read.csv("GradSchool_Admissions.csv")

### Step 2: Explore the data set
glimpse(grad_data)
summary(grad_data)
table(grad_data$admit)
table(grad_data$rank)

# Convert institution rank to a categorical variable
grad_data <- grad_data |>
  mutate(rank = factor(rank, levels = c(1, 2, 3, 4)))

# Verify changes
glimpse(grad_data)

# Calculate the overall admission rate
mean(grad_data$admit) * 100

### Step 3: Create data analysis visuals

# Distribution of admission outcomes
ggplot(grad_data, aes(x = factor(admit), fill = factor(admit))) +
  geom_bar() +
  scale_x_discrete(labels = c("Rejected", "Admitted")) +
  labs(
    title = "Graduate School Admission Outcomes",
    x = "Admission Status",
    y = "Number of Applicants"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# GRE scores by admission status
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

# GPA by admission status
ggplot(grad_data, aes(x = factor(admit), y = gpa, fill = factor(admit))) +
  geom_boxplot() +
  scale_x_discrete(labels = c("Rejected", "Admitted")) +
  labs(
    title = "GPA by Admission Status",
    x = "Admission Status",
    y = "Undergraduate GPA"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Calculate admission rate by institution rank
rank_admission <- grad_data |>
  group_by(rank) |>
  summarize(
    Applicants = n(),
    Admitted = sum(admit),
    Admission_Rate = mean(admit)
  )

rank_admission

# Admission rate by institution rank
ggplot(rank_admission, aes(x = rank, y = Admission_Rate, fill = rank)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Admission Rate by Undergraduate Institution Rank",
    x = "Institution Rank",
    y = "Admission Rate"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# GRE and GPA by admission status and institution rank
ggplot(grad_data, aes(x = gre, y = gpa, color = factor(admit))) +
  geom_point(alpha = 0.6) +
  facet_wrap(~rank) +
  scale_color_discrete(
    name = "Admission Status",
    labels = c("Rejected", "Admitted")
  ) +
  labs(
    title = "GRE and GPA by Institution Rank and Admission Status",
    x = "GRE Score",
    y = "Undergraduate GPA"
  ) +
  theme_minimal()

### Step 4: Build Data Analysis Models
# Null model (baseline)
mod0 = glm(
  admit ~ 1,
  data = grad_data,
  family = binomial
)

# GRE model
mod1 = glm(
  admit ~ gre,
  data = grad_data,
  family = binomial
)

# GPA model
mod2 = glm(
  admit ~ gpa,
  data = grad_data,
  family = binomial
)

# Institution rank model
mod3 = glm(
  admit ~ rank,
  data = grad_data,
  family = binomial
)

# Additive model with GRE and GPA
mod4 = glm(
  admit ~ gre + gpa,
  data = grad_data,
  family = binomial
)

# Additive model with all predictors
mod5 = glm(
  admit ~ gre + gpa + rank,
  data = grad_data,
  family = binomial
)

# Model with all two-way interactions
mod6 = glm(
  admit ~ (gre + gpa + rank)^2,
  data = grad_data,
  family = binomial
)

# Full interactive model
mod7 = glm(
  admit ~ gre * gpa * rank,
  data = grad_data,
  family = binomial
)

# Compare AIC values
AIC(mod0, mod1, mod2, mod3, mod4, mod5, mod6, mod7)

# Compare overall model performance
compare_performance(
  mod0, mod1, mod2, mod3,
  mod4, mod5, mod6, mod7
)

# Visualize model performance
compare_performance(
  mod0, mod1, mod2, mod3,
  mod4, mod5, mod6, mod7
) |> plot()

### Step 5: Evaluate the models
# Step-wise AIC model selection
step_model = step(
  mod7,
  scope = list(
    lower = formula(mod0),
    upper = formula(mod7)
  ),
  direction = "both",
  trace = 1
)

# Identify selected model formula
formula(step_model)

# Examine selected model
summary(step_model)

# Compare selected model with our preferred model
AIC(mod5, step_model)

compare_performance(mod5, step_model)

# Does adding institution rank improve the GRE + GPA model?
anova(mod4, mod5, test = "Chisq")

# Does adding GRE and GPA improve the rank-only model?
anova(mod3, mod5, test = "Chisq")

# Do two-way interactions significantly improve mod5?
anova(mod5, mod6, test = "Chisq")

# Do three-way interactions significantly improve mod6?
anova(mod6, mod7, test = "Chisq")

# Does the GRE:GPA interaction significantly improve model 5?
anova(mod5, step_model, test = "Chisq")

### Step 6: Training and testing models

# Set seed for reproducibility
set.seed(123)

# Randomly select 80% of observations
train_index = sample(
  1:nrow(grad_data),
  size = 0.8 * nrow(grad_data)
)

# Create training and testing datasets
grad_train = grad_data[train_index, ]

grad_test = grad_data[-train_index, ]

# Check dimensions
dim(grad_train)
dim(grad_test)

# Check admission outcomes
table(grad_train$admit)
table(grad_test$admit)

# Compare admission rates
mean(grad_train$admit)
mean(grad_test$admit)

# Check institution rank distributions
table(grad_train$rank)
table(grad_test$rank)

# Retrain the models
train_mod5 = update(mod5, data = grad_train)
train_mod6 = update(mod6, data = grad_train)
train_mod7 = update(mod7, data = grad_train)

# Stepwise model selection using training data
train_step_model = step(
  train_mod7,
  scope = list(
    lower = formula(train_mod5),
    upper = formula(train_mod7)
  ),
  direction = "both",
  trace = 1
)

# Examine selected model
formula(train_step_model)
summary(train_step_model)

# Compare training model AIC
AIC(
  train_mod5, train_mod6, train_mod7, train_step_model
)

# Compare training model performance
compare_performance(
  train_mod5, train_mod6, train_mod7, train_step_model
)

# Visualize training model performance
compare_performance(
  train_mod5, train_mod6, train_mod7, train_step_model
) |> plot()

# Create a dataframe for testing predictions
grad_test_full = grad_test

# Predict admission probabilities
grad_test_full$pred5 = predict(
  train_mod5, grad_test, type = "response"
)

grad_test_full$pred6 = predict(
  train_mod6, grad_test, type = "response"
)

grad_test_full$pred7 = predict(
  train_mod7, grad_test, type = "response"
)

grad_test_full$pred_step = predict(
  train_step_model, grad_test, type = "response"
)

# View predictions
head(grad_test_full)

# Calculate testing MSE for each model
mse5 = mean((grad_test_full$admit - grad_test_full$pred5)^2)

mse6 = mean((grad_test_full$admit - grad_test_full$pred6)^2)

mse7 = mean((grad_test_full$admit - grad_test_full$pred7)^2)

mse_step = mean((grad_test_full$admit - grad_test_full$pred_step)^2)

# Combine testing performance into a table
test_performance = data.frame(
  Model = c("mod5", "mod6", "mod7", "step_model"),
  MSE = c(mse5, mse6, mse7, mse_step)
) |>
  mutate(RMSE = sqrt(MSE))

test_performance

# Calculate training RMSE
training_rmse = c(
  sqrt(mean((grad_train$admit - fitted(train_mod5))^2)),
  sqrt(mean((grad_train$admit - fitted(train_mod6))^2)),
  sqrt(mean((grad_train$admit - fitted(train_mod7))^2)),
  sqrt(mean((grad_train$admit - fitted(train_step_model))^2))
)

# Combine training and testing RMSE
rmse_comparison = test_performance |>
  mutate(
    Training_RMSE = training_rmse,
    Testing_RMSE = RMSE,
    Difference = Testing_RMSE - Training_RMSE
  ) |>
  select(Model, Training_RMSE, Testing_RMSE, Difference)

rmse_comparison

# Reshape data for visualization
rmse_long = rmse_comparison |>
  pivot_longer(
    cols = c(Training_RMSE, Testing_RMSE),
    names_to = "Dataset",
    values_to = "RMSE"
  )

# Compare training and testing RMSE
ggplot(rmse_long, aes(x = Model, y = RMSE, fill = Dataset)) +
  geom_col(position = "dodge") +
  labs(
    title = "Training vs. Testing Model Performance",
    subtitle = "Evaluating potential model overfitting",
    x = "Model",
    y = "RMSE",
    fill = "Dataset"
  ) +
  theme_minimal()





















