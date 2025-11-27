## Working Directory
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


# 1. Filtering
# 
# Filter the dataset to keep:
#   participants in the intervention group
# who completed the post session
# are at least 23 years old
# Save it as int_post_23.

int_post_23 <- study_data %>% filter(session == "post", age >= 23, group == "intervention")
head(int_post_23)

# 2. Mutate with Conditions
# Create a new variable effort_level based on hours_studied:
#   < 3 → "low"
# 
# 3 to 6 → "moderate"
# 
# > 6 → "high"

study_data <- study_data %>% mutate(effort_level = case_when(hours_studied <3 ~ "low",
                                                             hours_studied >= 3 & hours_studied <= 6 ~ "moderate",
                                                             hours_studied > 6 ~ "high"))
head(study_data)


# 3. Rename Columns
# Rename:
#   stress_score to stress
# performance_score to performance

study_renamed <- study_data %>% rename(stress = stress_score, performance = performance_score)
colnames(study_renamed)

# 4. Summaries by Group
# Compute for each group and session:
#   mean stress
# sd stress
# number of participants
# Use na.rm = TRUE properly.

study_statistic <- study_data %>% group_by(group, session) %>% 
  summarise(sd_stress = sd(stress_score, na.rm = TRUE), mean_stress = mean(stress_score, na.rm = TRUE), n = n())

print(study_statistic)

# 5. Sorting
# Show the top 5 participants with the highest performance score.
head(study_data)
top_5 <- study_data %>% arrange(desc(performance_score)) %>% 
  head(5)
print(top_5)

# 6. Count Missing Values
# Count missing values per column using summarise() + across().
missings <- study_data %>% summarise(across(everything(),~ sum(is.na(.))))
print(missings)


# 7. Distinct Values
# How many unique ages are in the dataset?
#   How many unique combinations of gender × group are there?
??unique

distinct(study_data, age) #13 unique ages
study_combo <- study_data %>% count(gender, group)

print(study_combo)

#   🔥 PART 2 — Joins & Merging
# 8. Left Join
# You have:
# df_scores
# df_background
head(study_data)
df_scores <- study_data %>% select(id, stress_score, performance_score)
df_background <- study_data %>% select(id, age, gender, group)

# Both have an id column.
# 
# Perform a left join so all rows in df_scores stay.
?left_join
new_df <- left_join(df_scores, df_background, by = "id")

# 9. Anti Join
# Find all participants who appear in df_background but not in df_scores.
?anti_join
anti_join(df_background, df_scores, by = "id")

# 10. Semi Join
# Find all participants in df_scores who have a corresponding entry in df_background
# (but without adding columns).

?semi_join
semi_join(df_scores, df_background, by = "id")


# 🔥 PART 3 — Pivoting (Reshaping Data)
# 11. Pivot Longer: Two Columns
# Pivot the dataset so that:
#   
#   stress_score and performance_score
# become one column: measure
# and a second column: score.



# 12. Pivot Longer: All Numeric Columns
# 
# Pivot all numeric columns except ID into long format.
# 
# 13. Pivot Wider
# 
# Given long data with:
# measure
# score
# convert it back to wide format.


# 14. Summaries After Pivot
# 
# After pivoting to long:
#   
#   Compute mean score by:
#   
#   measure
# 
# group
# 
# session
# 
# 🔥 PART 4 — Plotting (ggplot2)
# 15. Histogram
# 
# Create a histogram of stress_score:
#   
#   fill by gender
# 
# with transparency alpha = 0.4
# 
# title: “Distribution of Stress Scores”
# 
# 16. Boxplot
# 
# Make a boxplot of performance_score:
#   
#   x = group
# 
# y = performance_score
# 
# fill = session
# 
# use position_dodge()
# 
# 17. Scatterplot With Regression Line
# 
# Plot:
#   
#   x = hours_studied
# 
# y = performance_score
# 
# color by group
# 
# add geom_smooth(method = "lm", se = FALSE)
# 
# 18. Facet Grid
# 
# Plot stress vs performance:
#   
#   color by gender
# 
# facet by group and session (2×2 grid)
# 
# 🔥 PART 5 — Coding Logic & Interpretation
# 19. Predict the Output (easy)
# 
# What does this return?
#   
#   df %>% 
#   filter(!is.na(stress_score)) %>%
#   summarise(mean_stress = mean(stress_score))
# 
# 20. Predict the Output (intermediate)
# 
# Explain what this code does:
#   
#   df %>%
#   group_by(group) %>%
#   summarise(
#     mean_perf = mean(performance_score, na.rm = TRUE),
#     sd_stress = sd(stress_score, na.rm = TRUE),
#     n = n()
#   )
# 
# 21. Identify the Error
# 
# What is wrong with this code?
#   
#   df %>% 
#   summarise(mean_stress = mean(stress_score))
# group_by(group)
# 
# 22. Fix the Code
# 
# Fix this:
#   
#   df %>% 
#   mutate(level = ifelse(hours_studied > 5, "high", "low", "medium"))
# 
# 🔥 PART 6 — More Advanced Wrangling
# 23. Window Functions
# 
# Add a column ranking participants by their performance score within each group.
# 
# Hint: dense_rank() or min_rank().
# 
# 24. Cumulative Sum
# 
# For each group, calculate cumulative hours studied.
# 
# 25. Lagged Values
# 
# Add a column:
#   change_stress = stress_score - lag(stress_score)
# (per participant).
# 
# 26. Two-step filtering
# 
# Filter:
#   
#   Keep participants above the median performance score
# 
# From those, keep only those whose stress_score < 50
# 
# 27. Group-Wise Normalization
# 
# Within each group, transform performance:
#   
#   z = (score - group_mean) / group_sd
# 
# 28. Multiple Summaries
# 
# Summarise all numeric columns using:
#   
#   mean
# 
# sd
# 
# min
# 
# max
# 
# Hint: across() with a list of functions.
# 
# 29. Identify Outliers
# 
# Create a new variable:
#   
#   stress_outlier = TRUE if stress_score > mean + 2*sd
# 
# 
# within each group.
# 
# 30. Compare Pre vs Post
# 
# Compute the difference between pre and post
# (per participant) in performance_score.