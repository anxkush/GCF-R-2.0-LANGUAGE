library(ggplot2)
student_dataset <- read.csv("student_study_performance.csv")



# Verify it loaded properly
head(student_dataset)

# Check missing values and duplicates
colSums(is.na(student_dataset))
sum(duplicated(student_dataset))


# split train and test
train_index <- sample(
  1:nrow(student_dataset),
  size = 0.8 * nrow(student_dataset)
)

train_data <- student_dataset[train_index, ]
dim(train_data)
 
test_data <- student_dataset[-train_index, ]
 dim(test_data)
 
 ggplot(student_dataset, aes(x = Study_Hours, y = Exam_Score)) +
   geom_point() +
   labs(
     title = "Study Hours vs Exam Score",
     x = "Study Hours",
     y = "Exam Score"
   )
 
 
# lm(formula, data)
linear_model <- lm(
Exam_Score ~ Study_Hours + Attendance_Percentage +
  Previous_Score,
data = train_data
)
 
# Train Polynomial Regression
model_poly <- lm(
  Exam_Score ~
    poly(Study_Hours, 2) +
    Attendance_Percentage +
    Previous_Score,
  data = train_data
)

pred_linear <- predict(linear_model, newData = test_data)

pred_poly <- predict(model_poly, newData = test_data)

results <- data.frame(
  Actual = test_data$Exam_Score,
  Linear_Prediction = pred_linear,
  Poly_Prediction = pred_poly
)

head(results, 10)

















