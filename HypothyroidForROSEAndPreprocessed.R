setwd("D:/Data Science Lab and CP")
library(caret)
library(kernlab)

allAlgorithm <- function(df){
  dfTrain <- df[trainIndex,]
  dfTest <- df[-trainIndex,]
  
  actualAnswers <- dfTest$Class
  dfTest <- subset(dfTest, select = -Class)
  
  #Random Forest Algorithm here!
  
  rfTrain <- train(
    Class ~ .,
    data = dfTrain,
    method = "rf",
    trControl = trainControl(method = "cv", number = 10),
    tuneGrid = data.frame(mtry = 5),
    ntree = 500
  )
  print(rfTrain)
  
  
  
  predictedValues1 <- predict(rfTrain, newdata = dfTest)
  predictedValues1 <- as.factor(predictedValues1)
  
  confusionMatrix1 <- confusionMatrix(predictedValues1, actualAnswers)
  cat("\nConfusion Matrix of Random Forest on test dataset:\n")
  print(confusionMatrix1)
  
  accuracy1 <- confusionMatrix1$overall['Accuracy']
  precision1 <- confusionMatrix1$byClass['Pos Pred Value']
  recall1 <- confusionMatrix1$byClass['Sensitivity']
  f1_score1 <- confusionMatrix1$byClass['F1']
  specificity1 <- confusionMatrix1$byClass['Specificity']
  cat("\nAccuracy:", accuracy1)
  cat("\nPrecision:", precision1)
  cat("\nRecall:", recall1)
  cat("\n Score:", f1_score1)
  cat("\nSpecificity:", specificity1)
  cat("\n\n\n\n\n")
  
  #Weighted k-NN
  knnTrain <- train(
    Class ~ ., 
    data = dfTrain, 
    method = "kknn",#Kernel K Nearest Neighbors 
    trControl = trainControl(method = "cv", number = 10), 
    tuneGrid = expand.grid(kmax = 3, distance = 1, kernel = 'inv') # kmax=3, distance=1 (Manhattan distance to be calculated), kernel = 'inv' Applies inverse distance weighting, giving more influence to closer neighbors.
  )
  print(knnTrain)
  
  predictedValues2 <- predict(knnTrain, newdata = dfTest)
  predictedValues2 <- as.factor(predictedValues2)
  
  confusionMatrix2 <- confusionMatrix(predictedValues2, actualAnswers)
  cat("\nConfusion Matrix of k-nn on test dataset:\n")
  print(confusionMatrix2)
  
  accuracy2 <- confusionMatrix2$overall['Accuracy']
  precision2 <- confusionMatrix2$byClass['Pos Pred Value']
  recall2 <- confusionMatrix2$byClass['Sensitivity']
  f1_score2 <- confusionMatrix2$byClass['F1']
  specificity2 <- confusionMatrix2$byClass['Specificity']
  cat("\nAccuracy:", accuracy2)
  cat("\nPrecision:", precision2)
  cat("\nRecall:", recall2)
  cat("\n Score:", f1_score2)
  cat("\nSpecificity:", specificity2)
  cat("\n\n\n\n")
  
  #SVM with Radial Kernel here!
  
  svmTrain <- train(
    Class ~ .,
    data = dfTrain,
    method = "svmRadial",
    trControl = trainControl(method = "cv", number = 10)
  )
  print(svmTrain)
  
  predictedValues3 <- predict(svmTrain, newdata = dfTest)
  predictedValues3 <- as.factor(predictedValues3)
  
  confusionMatrix3 <- confusionMatrix(predictedValues3, actualAnswers)
  cat("\nConfusion Matrix of SVM with radial Kernel on test dataset:\n")
  print(confusionMatrix3)
  
  accuracy3 <- confusionMatrix3$overall['Accuracy']
  precision3 <- confusionMatrix3$byClass['Pos Pred Value']
  recall3 <- confusionMatrix3$byClass['Sensitivity']
  f1_score3 <- confusionMatrix3$byClass['F1']
  specificity3 <- confusionMatrix3$byClass['Specificity']
  cat("\nAccuracy:", accuracy3)
  cat("\nPrecision:", precision3)
  cat("\nRecall:", recall3)
  cat("\n Score:", f1_score3)
  cat("\nSpecificity:", specificity3)
  cat("\n\n\n\n\n")
}



df <- read.csv("preProcessed_Hypothyroid.csv")

col_na_counts <- colSums(is.na(df))
print(col_na_counts)
cat("Total Number Of Columns (Features + 1 target variable):", ncol(df), "\n")
cat("Total Number Of DataPoints:", nrow(df), "\n")
cat("Total number of na values:", sum(is.na(df)) , "\n")
cat("Total number of datapoints of class sick:",sum(df$Class == "sick"),"\n")
cat("Total number of datapoints of class negative:",sum(df$Class == "negative"))


categorical_cols <- c(
  "sex", "on_thyroxine", "query_on_thyroxine", "on_antithyroid_medication",
  "sick", "pregnant", "thyroid_surgery", "I131_treatment",
  "query_hypothyroid", "query_hyperthyroid", "lithium",
  "goitre", "tumor", "hypopituitary", "psych",
  "TSH_measured", "TT4_measured",
  "T4U_measured", "FTI_measured", "TBG_measured",
  "referral_source", "Class"
)


# Factor each categorical column
for (col in categorical_cols) {
  if (col %in% names(df)) {
    df[[col]] <- as.factor(df[[col]])
  }
}


set.seed(123)

trainIndex <- createDataPartition(df$Class, p=0.7, list = FALSE)

allAlgorithm(df)