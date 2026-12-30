# 1. Load the dataset using forward slashes
dataset <- read.csv("C:/Users/padeh/Downloads/archive/ai4i2020.csv")

# 2. Inspect the data
head(dataset, 10)
tail(dataset, 5)
dim(dataset)
str(dataset)

# 3. Check exact column names before running calculations
names(dataset)

# 4. Calculate summary stats (using the standard AI4I column name)
mean(dataset$Air.temperature..K., na.rm = TRUE)
range(dataset$Air.temperature..K., na.rm = TRUE)
min(dataset$Air.temperature..K., na.rm = TRUE)
max(dataset$Air.temperature..K., na.rm = TRUE)

failure_counts <- table(dataset$Failure_Status)
prop.table(failure_counts) * 100

colSums(is.na(dataset))
sum(is.na(dataset))

library(dplyr)
# %>% - pipe operator
dataset %>%
  group_by(Type) %>%
  summarise(avg_temp = mean(Temperature, na.rm = TRUE),
            no = n())
names(dataset)

# 1. Remove missing rows
clean_df <- na.omit(dataset)
dim(clean_df)



warehouse_data <- read.csv(file.choose())
importIntoEnv("warehouse_operations.csv")
warehouse_data <- read.csv("C:\Users\padeh\Downloads\warehouse_operations.csv")
head(warehouse_data, 5)
dim(warehouse_data)
str(warehouse_data)
colSums(is.na(warehouse_data))

