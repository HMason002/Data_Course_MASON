
# Import data
nonlinear_data <- read.csv("non_linear_relationship.csv")

# Look at the data
head(nonlinear_data)
names(nonlinear_data)

# Method to model a non-linear relationship: Cubic polynomial regression
cubic_model <- lm(
  response ~ poly(predictor, 3),
  data = nonlinear_data
)

# Run a summary of the model to check efficiency
summary(cubic_model)



# Graph to visualize the data
library(ggplot2)

ggplot(nonlinear_data, aes(x = predictor, y = response)) +
  geom_point(color = "darkgreen", size = 2, alpha = 0.7) +
  geom_smooth(
    method = "lm",
    formula = y ~ poly(x, 3),
    se = TRUE,
    color = "purple",
    linewidth = 1.2
  ) +
  labs(
    title = "Cubic Polynomial Regression",
    subtitle = "Relationship between Predictor and Response",
    x = "Predictor",
    y = "Response"
  ) +
  theme_minimal()

