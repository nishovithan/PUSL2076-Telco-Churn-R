library(tidyverse)
library(caret)
library(pROC)

df <- readRDS("data/clean.rds")
set.seed(123)

idx   <- createDataPartition(df$churn, p = 0.8, list = FALSE)
train <- df[idx, ]
test  <- df[-idx, ]

ctrl <- trainControl(method = "cv", number = 5, classProbs = TRUE,
                     summaryFunction = twoClassSummary)

# Model A: Logistic Regression
glm_fit <- train(churn ~ ., data = train, method = "glm", family = "binomial",
                 metric = "ROC", trControl = ctrl)

# Model B: Random Forest (mtry tuning)
rf_fit <- train(churn ~ ., data = train, method = "rf", metric = "ROC",
                trControl = ctrl, tuneGrid = expand.grid(mtry = c(3, 5, 7)),
                ntree = 200)
print(rf_fit)

evaluate <- function(model, name) {
  pred <- predict(model, test)
  prob <- predict(model, test, type = "prob")[, "Yes"]
  cm   <- confusionMatrix(pred, test$churn, positive = "Yes", mode = "everything")
  cat("\n=====", name, "=====\n")
  print(cm)
  roc_obj <- roc(test$churn, prob, levels = c("No", "Yes"))
  cat("AUC:", auc(roc_obj), "\n")
  roc_obj
}

roc_glm <- evaluate(glm_fit, "Logistic Regression")
roc_rf  <- evaluate(rf_fit,  "Random Forest")

png("outputs/09_roc_comparison.png", width = 700, height = 600)
plot(roc_glm, col = "blue", main = "ROC Curve Comparison")
plot(roc_rf, col = "red", add = TRUE)
legend("bottomright", legend = c("Logistic Regression", "Random Forest"),
       col = c("blue", "red"), lwd = 2)
dev.off()

png("outputs/10_variable_importance.png", width = 800, height = 600)
plot(varImp(rf_fit), top = 15, main = "Random Forest: Top 15 Variables")
dev.off()
get_metrics <- function(model, name) {
  pred <- predict(model, test)
  prob <- predict(model, test, type = "prob")[, "Yes"]
  cm   <- confusionMatrix(pred, test$churn, positive = "Yes", mode = "everything")
  data.frame(Model     = name,
             Accuracy  = round(unname(cm$overall["Accuracy"]), 3),
             Precision = round(unname(cm$byClass["Precision"]), 3),
             Recall    = round(unname(cm$byClass["Recall"]), 3),
             F1        = round(unname(cm$byClass["F1"]), 3),
             AUC       = round(as.numeric(auc(roc(test$churn, prob, levels = c("No", "Yes")))), 3))
}

results <- rbind(get_metrics(glm_fit, "Logistic Regression"),
                 get_metrics(rf_fit,  "Random Forest"))
print(results)
write_csv(results, "outputs/model_comparison.csv")