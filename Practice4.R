## Arbeitsverzeichnis
getwd()
setwd("/Users/ra/Documents/practice_coding/PracticeR")

## Packages
library(tidyverse)
library(readr)

## Read-in
study_data <- read_csv("data/study_data.csv")

## Inspect
head(study_data)
summary(study_data)

# 1. Data Cleaning and Transformation
# 
# 1️⃣ Remove Rows with Missing Values in Specific Columns
# Given a dataset with multiple columns, 
# remove all rows where stress_score or performance_score have missing values, 
# but leave other columns unaffected.

data_clean <- study_data %>% drop_na(c(stress_score, performance_score))
data_clean %>% summarise(across(everything(), ~sum(is.na(.))))

# 
# 2️⃣ Filter and Create New Dataset
# 
# Create a new dataset, intervention_data, that contains:
#   
#   Only rows where the group is "intervention"
# 
# The session is "post"
# 
# age is greater than or equal to 25

intervention_data <- study_data %>% filter(group == "intervention"
                                           , session== "post",
                                           age >= 25) 
head(intervention_data)


# 3️⃣ Create and Recode a New Variable
# 
# Add a new variable, study_category, that categorizes hours_studied into:
#   
#   "low" if hours_studied is less than or equal to 3
# 
# "medium" if between 3 and 6
# 
# "high" if greater than 6
# 
# Hint: Use mutate() + case_when().

?case_when

study_data <- study_data %>% mutate(study_category = case_when(hours_studied <= 3 ~ "low",
                                                               hours_studied >=3 & hours_studied <= 6 ~ "medium",
                                                               hours_studied > 6 ~ "high"))
head(study_data)

# 2. Grouping and Summarizing
# 
# 4️⃣ Group and Summarize
# Using the dataset:
#   Group by group and session.
# For each group/session combination, compute:
#   The mean stress_score
# The median performance_score
# The count of participants (n)
# 

study_score <- study_data  %>% 
           group_by(group, session) %>% 
  summarise(mean_stress = mean(stress_score, na.rm = TRUE),
            mean_performance = mean(performance_score, na.rm = TRUE),
                                    n=n())
  
print(study_score)            

# 5️⃣ Find the Top 5 Participants by Performance Score
# Create a new dataset, top_performers, which contains the top 5 participants based on their performance_score (in descending order).
# Hint: Use arrange() and head().

top_performers <- study_data %>% arrange(desc(performance_score)) %>% 
  head(5)
print(top_performers)


# 6️⃣ Calculate Percentage Change in Scores
# Calculate the percentage change in performance_score from pre to post for each participant.
# Add this as a new column, performance_change, in the dataset.
# Formula: ((post_score - pre_score) / pre_score) * 100

study_wide <-  study_data %>% pivot_wider(names_from = session, values_from = performance_score)
head(study_wide)
study_wide <- study_wide %>% mutate(performance_change = ((post - pre) / pre) * 100, na.rm = TRUE)

head(study_wide)

# 3. Data Reshaping
# 7️⃣ Pivot Data from Wide to Long Format
# Given the following wide format dataset with multiple score columns (e.g., stress_score, performance_score):
#   
#   id	group	session	stress_score	performance_score
# 1	A	pre	50	70
# 1	A	post	45	75
# 
# Reshape this into a long format with measure and score columns. Use pivot_longer().
study_long <- study_data %>% pivot_longer()


# 8️⃣ Pivot Data from Long to Wide Format
# 
# Convert the reshaped dataset (long format) back into a wide format, 
# so that stress_score and performance_score are separate columns again.
# 
# Use pivot_wider().
# 
# 4. Combining Data
# 
# 9️⃣ Join Two Dataframes
# 
# Suppose you have two datasets:
#   
#   students_data: Contains id, name, and age.
# 
# scores_data: Contains id, performance_score, and stress_score.
# 
# Use a left join to merge these datasets based on the id column. The result should contain all columns from students_data with matching data from scores_data.
# 
# 10️⃣ Handling Missing Data After Merging
# 
# After joining the two datasets (students_data and scores_data), some rows might have missing stress_score or performance_score.
# 
# Create a new dataset where rows with any missing score are removed.
# 
# 5. Data Exploration and Visualization
# 
# 11️⃣ Histogram of Scores
# 
# Create a histogram of stress_score with:
#   
#   Custom number of bins (use binwidth)
# 
# A title: "Distribution of Stress Scores"
# 
# Color by group
# 
# 12️⃣ Boxplot with Multiple Groups
# 
# Create a boxplot of performance_score grouped by group and colored by session.
# 
# Add a title: "Performance Score by Group and Session".
# 
# 13️⃣ Scatterplot with Regression Line
# 
# Create a scatterplot of hours_studied vs performance_score:
#   
#   Use a regression line to show the relationship
# 
# Color points by group
# 
# Add appropriate axis labels
# 
# 14️⃣ Facet Plot
# 
# Create a facet plot of stress_score vs performance_score:
#   
#   Use group for faceting (i.e., separate plots for control and intervention groups)
# 
# Color by session
# 
# Bonus: More Complex Tasks
# 
# 15️⃣ Create a Pivot Table
# 
# Create a pivot table using pivot_wider() that shows the average stress_score for each session and group. The columns should represent session (pre/post), and rows should represent group.
# 
# 16️⃣ Create a Multi-Faceted Plot
# 
# Create a multi-faceted plot where:
#   
#   The x-axis is stress_score
# 
# The y-axis is performance_score
# 
# Facet by both group and session (2x2 grid).
# 
# 💡 Bonus Tasks for Advanced Wrangling
# 
# Work with multiple conditions for filtering and transformation.
# 
# Nested summarizations: E.g., summarize by both group and session, then find overall averages.
# 
# Use mutate() with ifelse() or case_when() for complex transformations.