library(dplyr)
library(ggplot2)
library(janitor)   # for clean column names

# Import dataset
df <- read.csv("/Users/alysharaihana/Desktop/R LAB DATA SCIENCE/22011377_EDA_LAB/academic Stress level - maintainance 1.csv",
               stringsAsFactors = FALSE)

# Clean column names (VERY IMPORTANT)
df <- clean_names(df)

# Check structure
head(df)
str(df)
summary(df)

#HANDLE MISSING VALUES
colSums(is.na(df))

# Replace missing study environment with most frequent value
df$study_environment[is.na(df$study_environment)] <- 
  names(sort(table(df$study_environment), decreasing = TRUE))[1]


# 2. CONVERT DATA TYPES
# Numeric columns
df$peer_pressure <- as.numeric(df$peer_pressure)
df$academic_pressure_from_your_home <- as.numeric(df$academic_pressure_from_your_home)
df$what_would_you_rate_the_academic_competition_in_your_student_life <- 
  as.numeric(df$what_would_you_rate_the_academic_competition_in_your_student_life)
df$rate_your_academic_stress_index <- 
  as.numeric(df$rate_your_academic_stress_index)

# Factor columns
df$your_academic_stage <- factor(df$your_academic_stage)
df$study_environment <- factor(df$study_environment)
df$do_you_have_any_bad_habits_like_smoking_drinking_on_a_daily_basis <- 
  factor(df$do_you_have_any_bad_habits_like_smoking_drinking_on_a_daily_basis)


# 3. VISUALS
# Average stress by academic stage
df %>%
  group_by(your_academic_stage) %>%
  summarise(avg_stress = mean(rate_your_academic_stress_index, na.rm = TRUE)) %>%
  ggplot(aes(x = your_academic_stage, y = avg_stress, fill = your_academic_stage)) +
  geom_col() +
  scale_fill_brewer(palette = "Pastel1") +
  labs(title = "Average Stress by Academic Stage",
       x = "Academic Stage",
       y = "Average Stress Level") +
  theme_minimal()

cor(numeric_df, use = "complete.obs")
