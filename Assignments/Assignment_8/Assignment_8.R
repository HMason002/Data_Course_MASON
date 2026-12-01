      
      ### Assignment 8 ###

### Step 1: Load Data and Packages

library(modelr)
library(easystats)
library(tidyverse)

mushroom_data = read.csv("mushroom_growth.csv")

glimpse(mushroom_data)
summary(mushroom_data)
view(mushroom_data)

### Step 2: Create several plots exploring relationships between the response and predictors

# GrowthRate vs Light
ggplot(mushroom_data, aes(x = Light, y = GrowthRate)) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_minimal()

# GrowthRate vs Nitrogen
ggplot(mushroom_data, aes(x = Nitrogen, y = GrowthRate)) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_minimal()

# GrowthRate vs Temperature
ggplot(mushroom_data, aes(x = Temperature, y = GrowthRate)) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_minimal()

# GrowthRate vs Humidity
ggplot(mushroom_data, aes(x = Humidity, y = GrowthRate)) +
  geom_boxplot() +
  theme_minimal()

# GrowthRate vs Species
ggplot(mushroom_data, aes(x = Species, y = GrowthRate)) +
  geom_boxplot() +
  theme_minimal()

### Step 3: Define at least 4 models that explain the dependent variable “GrowthRate”.

# Model 1: Light only
mod1 <- lm(GrowthRate ~ Light, data = mushroom_data)

# Model 2: Species and Humidity
mod2 <- lm(GrowthRate ~ Species + Humidity, data = mushroom_data)

# Model 3: Light, Species, and Humidity
mod3 <- lm(GrowthRate ~ Light + Species + Humidity, data = mushroom_data)

# Model 4: All five explanatory variables
mod4 <- lm(GrowthRate ~ Light + Nitrogen + Temperature +
             Species + Humidity, data = mushroom_data)

# Model 5
mod5 <- lm(GrowthRate ~ Light * Humidity * Species + Nitrogen + 
             Temperature, data = mushroom_data)

### Step 4 Calculate and compare the Mean Squared Error of each model
mse_values <- data.frame(
  Model = c("mod1", "mod2", "mod3", "mod4", "mod5"),
  MSE = c(mean(mod1$residuals^2),
          mean(mod2$residuals^2),
          mean(mod3$residuals^2),
          mean(mod4$residuals^2),
          mean(mod5$residuals^2))
)
mse_values

### Step 5 and 6: Select the best model and add predictions based on new hypothetical values
###               for the independent variables used in my model

# I'm selecting model 5 becuase it has the lowest MSE value.
# Making this new data frame to compare the actuall Growth Rate and the Predicted Growth Rate
pred_mod5 <- mushroom_data %>% 
  add_predictions(mod5) 
pred_mod5 %>% dplyr::select("GrowthRate","pred")
summary(mod5)
view(pred_mod5)

# Add new hypothetical values to test predicitons.
new_mushroom_data <- data.frame(
  Light = c(30, 30, 40, 40, 30, 30, 40, 40),
  Humidity = c("High", "Low", "High", "Low", "High","Low", "High", "Low"),
  Species = c("P.ostreotus", "P.ostreotus", "P.ostreotus", "P.ostreotus", 
              "P.cornucopiae", "P.cornucopiae", "P.cornucopiae", "P.cornucopiae"),
  Nitrogen = c(25, 25, 25, 25, 25, 25, 25, 25),
  Temperature = c(30, 30, 30, 30, 30, 30, 30, 30)
)

# Make predictions
predictions_mod5 = predict(mod5, newdata = new_mushroom_data)

# Combine hypothetical input data with hypothetical predictions into one new data frame
hypothetical_preds <- data.frame(
  new_mushroom_data,
  pred = predictions_mod5)

# Generate predictions for real observations
mushroom_data$pred <- predict(mod5, newdata = mushroom_data)

# Add new column showing whether a data point is real or hypothetical
mushroom_data$PredictionType <- "Real"
hypothetical_preds$PredictionType <- "Hypothetical"

# Combine and full join the data sets
fullpredictions <- full_join(mushroom_data, hypothetical_preds)

# Check the new data frame to see if it worked
head(fullpredictions)
tail(fullpredictions)
table(fullpredictions$PredictionType)

### Step 7: Make a Plot with new hypothetical data
# plot those predictions on our original graph
ggplot(fullpredictions,aes(x=Light,y=pred,color=PredictionType)) +
  geom_point() +
  geom_point(aes(y=GrowthRate),color="Black") +
  geom_smooth(method = "lm") +
  theme_minimal()

ggplot(fullpredictions,aes(x=Temperature,y=pred,color=PredictionType)) +
  geom_point() +
  geom_point(aes(y=GrowthRate),color="Black") +
  geom_smooth(method = "lm") +
  theme_minimal()

### End of Assignment 8
