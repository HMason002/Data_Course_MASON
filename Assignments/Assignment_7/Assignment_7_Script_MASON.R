    #### Assignment 7 ####

## Step 1: Import data as new data frame
utreligions = read.csv("Utah_Religions_by_County.csv")

# Load tidyverse package
library(tidyverse)

## Step 2: Examine the Data
dim(utreligions)
summary(utreligions)
head(utreligions)
names(utreligions)
str(utreligions)
view(utreligions)
### I used every way that I could remember to examine the data so I could see how to best make
### the data set tidy

## Step 3: Change to long (tidy) format and save as new df
utreligions_long = utreligions |> 
  pivot_longer(
    cols = c(Religious, Non.Religious, Assemblies.of.God, Episcopal.Church, Pentecostal.Church.of.God, 
              Greek.Orthodox, LDS, Southern.Baptist.Convention, United.Methodist.Church,
              Buddhism.Mahayana, Catholic, Evangelical, Muslim, Non.Denominational, Orthodox),
    names_to = "Religion",
    values_to = "Proportion"
  )
### I included all the proportion calculations in the pivot longer so all the proportions would be under one column.
### What I didn't pivot longer was county and pop_2010 because county is the identifier and pop is not a proportion.
### The Religious and Non.Religious data can be excluded in future analysis if needed bc they aren't a specific religion.

#Examine new df with tidy format
dim(utreligions_long)
head(utreligions_long)
view(utreligions_long)

## Step 4: Make Exploratory Figures to Analyze data

# First exploritory figure to see the population of each county and ordering it from least to greatest.
ggplot(utreligions, aes(x = reorder(County, Pop_2010),
                        y = Pop_2010)) +
  geom_col(fill = "darkolivegreen") +
  labs(
    title = "Population of Utah Counties in 2010",
    x = "County",
    y = "Population") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) 

# Second figure to compare the religious and non-religious proportions in each county.
ggplot(utreligions, aes(x = reorder(County, Non.Religious),
                        y = Non.Religious)) +
  geom_col(fill = "darkorchid4") +
  labs(
    title = "Proportion of Non-Religous by County",
    x = "County",
    y = "Proportion Non-Religous") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
### I reordered the graph to be from least to greatest of non religious by county
### so I could read and understand the data better.

# Third figure that compares the percentages by county of 
# non religious and religious in separate graphs.

ggplot(utreligions_long |>
    filter(Religion %in% c("Religious", "Non.Religious")),
  aes(x = reorder(County, Proportion),
      y = Proportion)) +
  geom_col(fill = "darkorchid4") +
  facet_wrap(~Religion) +
  labs(
    title = "Religious and Non-Religious Proportions by County",
    x = "County",
    y = "Proportion"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
### I didn't reorder the counties and just left them in alphabetical order to compare easier
### because ordering it from least to greatest would have put the counties in different spots 
### with the two graphs displaying Religious and Non-Religious due to the facet wrap.

# Fourth figure to see each county as its own facet wrap graph, and then the proportions 
# of each religion in that county. Percentage religious and non religious are also included.
ggplot(utreligions_long,aes(x = Religion,
                            y = Proportion)) +
  geom_col(fill = "bisque4") +
  facet_wrap(~County, ncol = 5) +
  labs(
    title = "Proportions of Religion by County",
    x = "Religion",
    y = "Proportion"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
### I wanted to have a visual graph for each county and the percentages of each religious group including
### the numbers of Religious and Non-Religious. I could then visually compare the change in religion percentage
### on each county graph.

## Step 5: Compare the data and address the following two questions
  # Q.1: Does population of a county correlate with the proportion of any specific religious group in that county?
  # Q.2: Does proportion of any specific religion in a given county correlate with the proportion of non-religious people?

# Create new df and remove the data for religious and non religious so we can compare 
# the individual religious groups for Q1.

religion_groups = utreligions_long |> 
  filter(!Religion %in% c("Religious", "Non.Religious"))

# build a glm model to answer Q1 and analyze the correlation between population and any specific religion.
religion_model = religion_groups |> 
  group_by(Religion) |> 
  summarize(
    slope = coef(glm(Proportion ~ Pop_2010))[2],
    correlation = cor(Proportion, Pop_2010),
    .groups = "drop"
  ) |> 
  arrange(desc(abs(correlation)))
religion_model
### The best way I could think to do this was to use the summarize command and include a 
### glm model inside that compares the slopes and their correlations for population and religious group
### this kept giving errors until I added the [2] part at the end to make the slope section work.

# build a second glm model to answer Q2 and analyze the correlation between a specific religion
# and its correlation to non religious people.
nonreligious_model = religion_groups |> 
  group_by(Religion) |> 
  summarize(
    slope = coef(glm(Proportion ~ utreligions$Non.Religious))[2],
    correlation = cor(Proportion, utreligions$Non.Religious),
    .groups = "drop"
  ) |> 
  arrange(desc(abs(correlation)))
nonreligious_model
### Almost identical analysis as the first glm model but had to link in the proportions for the utreligions
### data frame bc I had filtered them out in the religion_groups data frame.

# Create a graph to visually see this new correlation data
ggplot(nonreligious_model,
       aes(x = reorder(Religion, correlation),
           y = correlation)) +
  geom_col(fill = "cadetblue") +
  labs(
    title = "Correlation of Religious Groups and Non-Religious Residents",
    x = "Religious Group",
    y = "Correlation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
### Made sure to order this from least to greatest so its easier to understand the correlation for each religion.

### From the figures and correlation models, as population increases in Utah counties there is good correlation data
### that more Muslim residents are found in that county. With correlations to each religion and its potential impact 
### on increased rates of non religious residents, The Episcopal Church was found to have the greatest correlation 
### that showed increased non religious residents and the LDS church had a distinct correlation showing lower decreased
### non religious residents.



