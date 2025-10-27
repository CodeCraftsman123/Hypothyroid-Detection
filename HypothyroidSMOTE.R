setwd("D:/Data Science Lab and CP")
library(dplyr)
library(smotefamily)

# Read your dataset
df <- read.csv("preProcessed_Hypothyroid.csv")

# Separate target column
target <- df$Class

# Convert all non-numeric predictors to numeric (except Class)
df_features <- df %>%
  select(-Class) %>%
  mutate(across(.cols = everything(), 
                .fns = ~ as.numeric(as.factor(.))))

# Apply SMOTE
set.seed(42)
smote_output <- SMOTE(X = df_features, target = target, K = 5)

# Extract balanced data
df_smote <- smote_output$data
colnames(df_smote)[ncol(df_smote)] <- "Class"

# Check new class distribution
table(df_smote$Class)

# Save to CSV
write.csv(df_smote, "HypothyroidSMOTE.csv", row.names = FALSE)

