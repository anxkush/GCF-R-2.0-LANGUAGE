install.packages("caret")
install.packages("rpart")
install.packages("rpart.plot")
install.packages("ggplot2")
install.packages("shiny")
install.packages("tidyverse")

library(caret)
library(rpart)
library(rpart.plot)
library(ggplot2)
library(shiny)
library(tidyverse)

dataset <- read.csv("food_delivery_dataset.csv")
str(dataset)

colSums(is.na(dataset))
sum(is.na(dataset))

sum(duplicated(dataset))

unique(dataset$Traffic_Level)
unique(dataset$Weather)
unique(dataset$Vehicle_Type)
unique(dataset$Order_Priority)
unique(dataset$Delivery_Status)

clean_data <- dataset

# Remove duplicates
clean_data <- clean_data[!duplicated(clean_data), ]
sum(duplicated(clean_data))

clean_data <- clean_data %>%
  mutate(
    across(
      c(Traffic_Level, Weather, Vehicle_Type,
        Order_Priority, Delivery_Status),
      ~ toupper(trimws(.x))
    )
  )

unique(clean_data$Traffic_Level)
# Low, Medium, High

clean_data <- clean_data %>%
  mutate(
    recode(
      Traffic_Level,
      "LOW" = "Low",
      "MEDIUM" = "Medium",
      "HIGH" = "High"
    ),
      Weather = recode(
        Weather,
        "CLOUDY" = "Low",
        "RAINY" = "Rainy",
        "SUNNY" = "Sunny"
      ),
        Vehicle_Type = recode(
          Vehicle_Type,
          "BIKE" = "Bike",
          "SCOOTER" = "Scooter",
          "CAR" = "Car"
        ),
         Order_Priority = recode(
          Order_Priority,
           "EXPRESS" = "Express",
            "NORMAL" = "Normal",
       ),
           
    Delivery_Status = recode(
             Delivery_Status,
             "ON_TIME" = "On_Time",
             "DELAYED" = "Delayed"
           ),
    )

colSums(is.na(clean_data))

# Handle Missing values
clean_data$Distance_km[is.na(clean_data$Distance_km)] <-
  median(clean_data$Distance_km, na.rm = TRUE)

clean_data$Preparation_Time[is.na(clean_data$Preparation_Time)] <-
  median(clean_data$Preparation_Time, na.rm = TRUE)

clean_data$Partner_Experience[is.na(clean_data$Partner_Experience)] <-
  median(clean_data$Partner_Experience, na.rm = TRUE)

str(clean_data)

clean_data$Traffic_Level <- factor(clean_data$Traffic_Level)
clean_data$Vehicle_Type <- factor(clean_data$Vehicle_Type)
clean_data$Weather <- factor(clean_data$Weather)
clean_data$Order_Priority <- factor(clean_data$Order_Priority)
clean_data$Delivery_Status <- factor(clean_data$Delivery_Status,
                                     levels = c("On_Time", "Delayed"))


write.csv(clean_data, "food_delivery_cleaned.csv",
          row.names = FALSE)

colnames(clean_data)

model_data <- clean_data[, c(
  "Distance_km", "Traffic_Level", "Weather",
  "Vehicle_Type", "Preparation_Time", "Partner_Experience",
  "Order_Priority", "Delivery_Status"
)]

# Split into training and testing
set.seed(120)
train_index <- createDataPartition(
  model_data$Delivery_Status,
  p = 0.8,
  list = FALSE
)

train_data <- model_data[train_index, ]
dim(train_data)
test_data <- model_data[-train_index, ]
dim(test_data)

# Train Decision Tree
decision_model <- rpart(
  Delivery_Status ~ .,
  data = train_data,
  method = "class",
  control = rpart.control(
    maxdepth = 4
  )
)

rpart.plot(
  decision_model,
  type = 3,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Food Delivery Delay Prediction Tree"
)

predictions <- predict(
  decision_model, newdata = test_data ,
  type = "class"
)
head(predictions)

results <- data.frame(
  Actual = test_data$Delivery_Status,
  Predicted = predictions
)
head(results, 10)

conf_matrix <- confusionMatrix(
  data = predictions,
  reference = test_data$Delivery_Status,
  positive = "Delayed",
  mode = "prec_recall"
)

conf_matrix

saveRDS(decision_model, "decision_model.rds")