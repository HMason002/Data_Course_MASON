    #### Exam 2 ####
    
### Part 1: Read in the uniced data
u5mr_full = read.csv("unicef-u5mr.csv")

# Examine data and open libraries
head(u5mr_full)
summary(u5mr_full)
names(u5mr_full)
View(u5mr_full)
library(tidyverse)

### Part 2: Get into tidy (long) format
u5mr_long = u5mr_full |> 
  pivot_longer(
    cols = starts_with("U5MR"),
    names_to = "Year",
    values_to = "U5MR"
  )

# Examine data to check previous code
dim(u5mr_long)
names(u5mr_long)
str(u5mr_long)
view(u5mr_long)

## Mutate the U5MR.1950 etc to be just the year, mutate with as.integer, and rename a countryname
u5mr_tidy = u5mr_long |> 
  mutate(Year = str_remove(Year, "U5MR\\.")) |> 
  mutate(Year = as.integer(Year)) |> 
  rename(
    Country = CountryName
  )

view(u5mr_tidy)
str(u5mr_tidy)
head(u5mr_tidy)

### Step 3: Plot each countries U5MR over time and facet by country
plot_1 = u5mr_tidy |> 
  filter(!is.na(U5MR)) |> 
  ggplot(aes(x = Year,
             y = U5MR,
             group = Country)) +
  geom_line() +
  facet_wrap(~ Continent, ncol = 3) +
  labs(
    title = "Global U5MR over time",
    x = "Year",
    y = "U5MR"
  ) +
  theme_bw()
plot_1

### Step 4: Save the plot as MASON_Plot_1.png
ggsave("MASON_Plot_1.png", plot = plot_1, width = 10, height = 7, dpi = 300)

### Step 5: Create another plot that shows the mean U5MR for all the countries within a given continent at each year.

## Calculate the means for all countries as a new df
u5mr_continent_mean = u5mr_tidy |> 
  group_by(Continent, Year) |> 
  summarize(
    mean_U5MR = mean(U5MR, na.rm = TRUE),
  )

head(u5mr_continent_mean)

plot_2 = u5mr_continent_mean |> 
  ggplot(aes(x = Year,
             y = mean_U5MR,
             color = Continent)) +
  geom_line(linewidth = 1.5) +
  labs(
    title = "Continent Mean U5MR over Time",
    x = "Year",
    y = "Mean U5MR",
    color = "Continent"
  ) + 
  theme_linedraw()
plot_2

### Step 6: Save this plot as MASON_Plot_2.png
ggsave("MASON_Plot_2.png", plot = plot_2, width = 10, height = 7, dpi = 300)

### Step 7: Create three models of U5MR

## Create new df without NA values for modeling
u5mr_model_data = u5mr_tidy |> 
  filter(!is.na(U5MR))

## Create the three models
mod1 = lm(U5MR ~ Year, data = u5mr_model_data)
mod2 = lm(U5MR ~ Year + Continent, data = u5mr_model_data)
mod3 = lm(U5MR ~ Year * Continent, data = u5mr_model_data)

# Check to see if models worked
summary(mod1)
summary(mod2)
summary(mod3)

### Step 8: Compare the three models with respect to their performance

## Compare models with easy stats
library(easystats)

check_model(mod1)
check_model(mod2)
check_model(mod3)

compare_performance(mod1, mod2, mod3) |>  
  plot()

# When looking at the summary of each model, mod1 has a multiple R2 value of 0.2218 which is terrible
# mod2 has a multiple R2 value of 0.6004 which is significantly better. The
# multiple R2 value for mod3 is slightly better at a value of 0.6402 and shows the best promise.
# A final test to compare the models is using easystats and the functions check_model and compare_performance.
# These final two comparison functions show that of the three models mod3 does the best at predicting the outcome.

### Step 9: Plot the 3 models’ predictions
# Make a new data frame
u5mr_model_data_full = u5mr_model_data

# Add columns for each prediction model's values
u5mr_model_data_full$pred1 = predict(mod1, u5mr_model_data_full)
u5mr_model_data_full$pred2 = predict(mod2, u5mr_model_data_full)
u5mr_model_data_full$pred3 = predict(mod3, u5mr_model_data_full)

# Check to make sure it worked
head(u5mr_model_data_full, 10)

# Now convert into long format
u5mr_long = u5mr_model_data_full |> 
  pivot_longer(
    cols = pred1:pred3,
    names_to = "prediction_model",
    values_to = "predicted_U5MR"
  )

# Generate new plot with prediction values
plot_3 = u5mr_long |> 
  ggplot(aes(x = Year, 
             y = predicted_U5MR, 
             color = Continent)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~prediction_model) +
  labs(
    title = "Predicted U5MR by Model",
    x = "Year",
    y = "Predicted U5MR",
    color = "Continent"
  ) +
  theme_bw()
plot_3

# Save image as a .png 
ggsave("MASON_Plot_3.png", plot = plot_3, width = 10, height = 7, dpi = 300)

