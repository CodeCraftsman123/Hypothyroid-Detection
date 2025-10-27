setwd("D:/Data Science Lab and CP")
library(caret)
library(kernlab)

df <- read.csv("hypothyroid.csv", na.strings = "?")

col_na_counts <- colSums(is.na(df))
print(col_na_counts)
cat("Total Number Of Columns (Features + 1 target variable):", ncol(df), "\n")
cat("Total Number Of DataPoints:", nrow(df), "\n")
cat("Total number of na values:", sum(is.na(df)) , "\n")
cat("Total number of datapoints of class sick:",sum(df$Class == "sick"),"\n")
cat("Total number of datapoints of class negative:",sum(df$Class == "negative"))

if ("TBG" %in% names(df)) {
  df <- df[, !(names(df) %in% c("TBG"))]
}

# Remove rows where 'sex' column has NA values
df <- df[!is.na(df$sex), ]

# Function to perform mean imputation
mean_impute <- function(column, round_digits = NULL) {
  if (all(is.na(column))) {
    return(column)  # Return as is if all values are NA
  }
  mean_value <- mean(column, na.rm = TRUE)
  if (!is.null(round_digits)) {
    mean_value <- round(mean_value, round_digits)
  } else {
    mean_value <- round(mean_value)  # Round to nearest integer
  }
  column[is.na(column)] <- mean_value
  return(column)
}

# Apply mean imputation
numeric_cols <- c("TSH", "T3", "T4U")
integer_cols <- c("age", "TT4", "FTI")

for (col in numeric_cols) {
  if (col %in% names(df)) {
    df[[col]] <- mean_impute(df[[col]], 2)  # Round to 2 decimals
  }
}

for (col in integer_cols) {
  if (col %in% names(df)) {
    df[[col]] <- mean_impute(df[[col]])  # Round to nearest integer
  }
}

#Remove TBG_measured as it has only 1 value and thus, doesn't affect 'y' variable at all.
df <- subset(df, select = -TBG_measured)


# Save the cleaned dataset
write.csv(df, "preProcessed_Hypothyroid.csv", row.names = FALSE)

# Print confirmation
cat("\nDataset cleaned and saved as preProcessed_Hypothyroid.csv\n")