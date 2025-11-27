## Arbeitsverzeichnis
getwd()
setwd("/Users/ra/Documents/practice_coding/PracticeR")

## Packages
library(tidyverse)
library(readr)

## Read-in
study_data <- read_csv("data/study_data.csv")

## Inspect
# a) first 10 rows
# b) structure
# c) summary
head(study_data, 10)
str(study_data)
summary(study_data)

  
# Missing values
# 
# For each numeric variable (stress_score, performance_score, hours_studied),
# calculate how many NAs there are.
# 
# Hint: summarise(across(...))

study_na <- study_data %>% summarise(across(everything(),~sum(is.na(.))))
numeric_na <- study_data %>% summarise(across(c(stress_score, performance_score, hours_studied),~sum(is.na(.))))
print(study_na)
print(numeric_na)

# Create a “complete cases” dataset
# 
# Create data_complete that:
#   
#   removes rows with any missing values in stress, performance, or hours
# 
# keeps all other columns
study_complete <- study_data %>% drop_na(c(stress_score, performance_score, hours_studied))
na <- study_complete %>% summarise(across(everything(),~sum(is.na(.))))
print(na)

# B. Core dplyr / tidyverse Logic
# Filter
# Keep only:
# participants in the intervention group
# with age >= 22
# Save as data_int22.

data_int22 <- study_data %>% filter(group == "intervention", age >= 22)
head(data_int22)

# 5️⃣ Mutate & conditional recode
# In data_complete, create:
#   stress_level:
#
#   "high" if stress_score > 55
# 
# "medium" if stress_score between 45 and 55
# 
# "low" if stress_score < 45
# 
# Hint: case_when().
?case_when
study_complete <- study_complete %>%
  mutate(stress_level = case_when(
    stress_score > 55 ~ "high",
    stress_score >= 45 & stress_score <= 55 ~ "medium",
    stress_score < 45 ~ "low",
    TRUE ~ NA_character_  # Optional: for cases that don't meet any condition
  ))

# 6️⃣ Group and summarise
# 
# Using data_complete:
#   
#   Compute mean performance_score and mean stress_score
# by group and session.
# 
# Add n = n() to know how many participants per cell.

means <- study_complete %>% 
  group_by(group, session) %>% 
  summarise(mean_performance = mean(performance_score), mean_stress = mean(stress_score))

print(means)

#### Practice ----
# Key Steps to Practice:
#   
# Experiment with Histograms:
# Try geom_histogram() with different binwidths and alpha levels.
# Facet by session and group.
head(study_complete)
?geom_histogram
hist1 <- ggplot(study_complete, aes(x= stress_score)) 
+ geom_histogram(binwidth = 5)
print(hist1)

hist2 <- ggplot(study_complete, aes(x= performance_score)) +
 geom_histogram(binwidth = 5, alpha = 0.5) +
  facet_wrap(~group) +
  theme_minimal()
print(hist2)

# Boxplots:
#   
# Experiment with geom_boxplot() and try adjusting position_dodge() for grouped comparisons.
# Faceting and Color:
#   
#   Use facet_wrap() and facet_grid() to break plots into smaller, informative plots.
boxplot1 <- ggplot(study_complete, aes(x= gender, y= hours_studied, fill = group)) +
  geom_boxplot() +
  labs(title = "Boxplots by Gender and Group")+
  theme_minimal() 
print(boxplot1)

# Scatterplots and Regression Lines:
#   Practice plotting scatterplots with geom_point() and add regression lines with geom_smooth().
scatterplot1 <- ggplot(study_complete, aes(x= stress_score, y= performance_score)) +
  geom_point(alpha = 0.3)+
  geom_smooth(method = lm)+
  labs(title = "Scatterplot")+
  theme_minimal()

print(scatterplot1)

# C. More Advanced Plots (Things an interviewer might ask)
# 
# Use ggplot2 for all of these.


# Histogram with facet
# 
# Plot a histogram of stress_score.
# Use:
#   fill = group
# alpha = 0.5 (transparency)

histogram <- ggplot(study_complete, aes(x= stress_score, fill = group))+
  geom_histogram(alpha = 0.5)+
  labs(title = "Histogram of Stress Score")+
  theme_minimal()

print(histogram)

# Then create a second version where you facet by session:
#   one panel for pre
# one panel for post

histogram3 <- ggplot(study_complete, aes(x=stress_score, fill = session))+
  geom_histogram(alpha = 0.7)+
  labs(title = "Histogram")+
  theme_minimal()
print(histogram3)

histogram4 <- ggplot(study_complete, aes(x=stress_score))+
  geom_histogram(alpha = 0.7)+
  facet_wrap(~session)+
  labs(title = "Histogram")+
  theme_minimal()
print(histogram4)

# Boxplot by group and session
# Create a boxplot of performance_score:
# x-axis: group
# y-axis: performance_score
# color or fill by session
# use position_dodge() so the pre/post boxes are side by side

boxplot3 <- ggplot(study_complete, aes(x= group, y= performance_score, fill = session))+
  geom_boxplot(alpha= 0.5, position = position_dodge(width = 0.8))+
  labs(title = "Boxplot")+
  theme_minimal()
print(boxplot3)


# Scatterplot with regression line
# 
# Scatterplot: hours_studied (x) vs performance_score (y).
# 
# Color points by group.
# 
# Add a smooth linear regression line per group.
# 
# Hint: geom_smooth(method = "lm", se = FALSE).

scatterplot2 <- ggplot(study_complete, aes(x= hours_studied, y = performance_score, color = group))+
  geom_point()+
  geom_smooth(method = "lm", se = FALSE)+
  labs(title = "Scatterplot")+
  theme_minimal()
print(scatterplot2)


# 10️⃣ Facet grid
# 
# Create a plot that shows the relationship between stress_score and performance_score:
#   
#   x-axis: stress_score
# 
# y-axis: performance_score
# 
# color by gender
# 
# facet by group and session (2x2 grid)
# 
# This shows you understand facet_grid(group ~ session) or similar.
# 
# D. Reshaping for Plotting / Analysis
# 
# 1️⃣1️⃣ Wide → long for scores
# 
# Create a long version of the data that has:
#   
#   Columns:
#   
#   id, group, session, gender, age
# 
# measure (with values "stress" or "performance")
# 
# score (numeric)
# 
# Hint: pivot_longer(cols = c(stress_score, performance_score), names_to = "measure", values_to = "score").
# 
# 1️⃣2️⃣ Plot long data
# 
# Using this long data:
#   
#   draw a boxplot of score by measure
# 
# facet by group
# 
# color by session
# 
# E. Things they might explicitly ask you to do
# 
# I’ve baked these ideas into the assignments above:
#   
#   Show first rows (head(), slice_head())
# 
# Count missing values per column
# 
# Filter by multiple conditions
# 
# Create a new variable with mutate() (including conditions with case_when())
# 
# Grouped summaries (group_by() + summarise(), using n())
# 
# Basic plots +:
#   
#   fill/color by group
# 
# faceting (by group, session, etc.)
# 
# regression line in a scatterplot
# 
# Reshaping with pivot_longer()