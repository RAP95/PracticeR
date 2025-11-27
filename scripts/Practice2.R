
## Arbeitsverzeichnis
getwd()
setwd("/Users/ra/Documents/practice_coding/PracticeR")

## Packages
library(tidyverse)
library(readr)

## Read-in
students <- read_csv("data/students.csv")

## Inspect Data
head(students)
summary(students)

# Load a dataset called students.csv.
# Keep only rows where:
#   
#   age is greater than 15
# 
# math_score is not missing
# 
# Show the first 10 rows of the filtered dataset.

age_over15 <- students %>% filter(age > 15, !is.na(age))
head(age_over15, 10)

# Using the filtered dataset:
# Create a new variable total_score which is the average of math_score and reading_score.

students <- students %>% filter(!is.na(math_score), !is.na(reading_score)) %>% 
  mutate(total_score = (math_score + reading_score) /2)

head(students)

# 3. Grouped Summary
# 
# Compute:
# the mean total_score
# 
# for each gender
# 
# removing missing values properly.

summary_gender <- students %>% group_by(gender) %>% 
  summarise(mean_gender = mean(total_score), na.rm = TRUE)

# 4. Count Rows per Group
# 
# Count how many students there are in each grade level (grade variable).
# Hint: use summarise(n = n()).

grade_count <- students %>% group_by(grade) %>% 
  summarise(n = n())
View(grade_count)

# 5. Sort the Data
# 
# Sort the dataset in descending order by total_score.
# Show the top 5 rows.

students_sort <- students %>% arrange(desc(total_score))
View(students_sort)
head(students_sort, 5)

# 6. Missing Value Check
# 
# For each variable, calculate how many missing values there are.
# Hint: across() + ~sum(is.na(.)).

students_missing <- students %>% summarise(across(everything(),~sum(is.na(.))))
print(students_missing)  

# 7. Remove All Rows with Any Missing Values
# 
# Create students_complete containing only complete cases.  

students_complete <- students %>% drop_na()

# 8. Recode a Variable
# 
# Recode the variable gender so that:
#   
#   "m" → "male"
# 
# "f" → "female"
# 
# Hint: mutate() + recode().
head(students)
students <- students %>% mutate(gender = recode(gender, "m" = "male",
                                               "f" = "female"))
head(students)

# 9. Wide → Long
# 
# Convert the dataset from wide format:
#   
#   | id | math_score | reading_score |
#   
#   into a long format with:
#   
#   | id | subject | score |
#   
#   Using pivot_longer().

students_long <- students %>%
  pivot_longer(
    cols = c(math_score, reading_score),
    names_to = "subject",
    values_to = "score"
  )

# 10. Make a Histogram
# 
# Plot a histogram of total_score using ggplot2:
#   
#   Add a title
# 
# Use reasonable bin widths (default is fine)

?geom_histogram

ggplot_hist <- ggplot(data = students) +
  geom_histogram(aes(x = total_score), binwidth = 5)

print(ggplot_hist)

histogram <- hist(students$total_score)
  
  