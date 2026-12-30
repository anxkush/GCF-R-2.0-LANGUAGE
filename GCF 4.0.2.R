dataset <- read.csv("C:/Users/padeh/Downloads/industrial_energy_consumption.csv")



# check missing values
colSums(is.na(dataset))
sum(duplicated(dataset))

# Separate features and target
X <- dataset[,
        c("Operating_Hours", "Temperature", "Production_Volume")]
Head(X)

y <- dataset$Energy_Consumption
head(y)


train_index <- sample(
  1:nrow(dataset),
  size = 0.8 * nrow(dataset)
)

train_data <- dataset[train_index, ]
train_data

# To create the remaining 20% testing data:
test_data <- dataset[-train_index, ]
dim(train_data)


dim(test_data)

# Build Multiple linear regression model
# lm(formula, data)
model <- lm(
  Energy_Consumption ~ Operating_Hours +
    Temperature + Production_Volume,
  data = train_data
)
summary(model)


dataset <- read.csv("C:/Users/padeh/Downloads/manufacturing_cost.csv")
print(dataset)
# or simply:
dataset





# 1. Read the dataset
dataset <- read.csv("C:/Users/padeh/Downloads/manufacturing_cost.csv")

# Inspect structure and exact column names
head(dataset)
str(dataset)
colnames(dataset)

# 2. Check missing values and duplicates
colSums(is.na(dataset))   
sum(duplicated(dataset))

# Optional: uncomment if missing values or duplicates show up
# dataset <- na.omit(dataset)
# dataset <- dataset[!duplicated(dataset), ]

# 3. Separate features (X) and target (y)
# Replace these placeholders with exact names from colnames(dataset)
feature_cols <- c("Feature_1", "Feature_2", "Feature_3")
target_col <- "Manufacturing_Cost"

X <- dataset[, feature_cols, drop = FALSE]
head(X)

y <- dataset[[target_col]]
head(y)

# 4. Train / test split (80% train, 20% test)
set.seed(42) # keeps the random split reproducible
train_index <- sample(
  1:nrow(dataset),
  size = floor(0.8 * nrow(dataset))
)

train_data <- dataset[train_index, ]
test_data  <- dataset[-train_index, ]

dim(train_data)
dim(test_data)

model <- lm(formula_obj, data = train_data)
summary(model)


# 6. Test the model on the 20% testing sample
predictions <- predict(model, newdata = test_data)

comparison <- data.frame(
  Actual = test_data[[target_col]],
  Predicted = predictions,
  Error = test_data[[target_col]] - predictions
)
head(comparison)



#mean
mae <- mean(abs(result$Residual))
mae

# MSE
mse <- mean(result$Residual ^ 2)
mse

#RMSE
rmse <- sqrt(mse)
rmse


