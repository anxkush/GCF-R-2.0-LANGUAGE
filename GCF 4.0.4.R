install.packages("ggplot2")
install.packages("caret")

# 1. Load dataset
dataset <- read.csv(file.choose())
head(dataset)
str(dataset)

# 2. Convert target column to factor
dataset$Disease_Status <- factor(
  dataset$Disease_Status,
  levels = c("Healthy", "Diseased")
)
levels(dataset$Disease_Status)

# 3. Check for missing values and duplicates
colSums(is.na(dataset))
sum(duplicated(dataset))

# 4. Split data into training (80%) and testing (20%) using Base R
set.seed(100)
train_index <- sample((nrow(dataset)), size = 0.8 * nrow(dataset))

train_data <- dataset[train_index, ]
dim(train_data)
test_data <- dataset[-train_index, ]
dim(test_data)

# 5. Train the logistic regression model
model <- glm(
  Disease_Status ~ Leaf_Moisture + Soil_Moisture + Soil_pH +
    Average_Temperature + Humidity,
  data = train_data,
  family = binomial
)

summary(model)

# 6. Predict probabilities and classes on test_data
pred_probs <- predict(model, newdata = test_data, type = "response")

pred_class <- factor(
  ifelse(pred_probs > 0.5, "Diseased", "Healthy"),
  levels = c("Healthy", "Diseased")
)

# 7. Confusion Matrix & Accuracy (Base R)
conf_matrix <- table(Predicted = pred_class, Actual = test_data$Disease_Status)
print(conf_matrix)

accuracy <- sum(diag(conf_matrix)) / sum(conf_matrix)
print(paste("Accuracy:", round(accuracy * 100, 2), "%"))



