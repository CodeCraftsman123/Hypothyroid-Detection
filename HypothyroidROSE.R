# Load required libraries
setwd("D:/Data Science Lab and CP")
library(dplyr)

# Read the dataset
df <- read.csv("preProcessed_Hypothyroid.csv")

# Check class distribution
table(df$Class)

# Separate the classes
df_negative <- df %>% filter(Class == "negative")
df_sick <- df %>% filter(Class == "sick")

# Random oversample the minority class to match the majority class
set.seed(42)
df_sick_oversampled <- df_sick %>% 
  slice_sample(n = nrow(df_negative), replace = TRUE)

# Combine the two to get the balanced dataset
df_balanced <- bind_rows(df_negative, df_sick_oversampled)

# Shuffle the rows
df_balanced <- df_balanced %>% slice_sample(n = nrow(df_balanced))

# Check new class distribution
table(df_balanced$Class)

# Save to CSV if needed
write.csv(df_balanced, "HypothyroidROSE.csv", row.names = FALSE)
