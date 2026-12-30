# e-commerce order dataset
install.packages("dplyr")
library(dplyr)

customer_orders <- data.frame(
  Customer = c("A", "B", "C", "D", "E"),
  City = c("City_1", "City_2", "City_3", "City_4", "City_5"),
  Amount = c(2500, 4000, 5000, 3700, 4800)
)


# customer_orders

high_value_order <- filter(customer_orders, Amount > 3500)
high_value_order


  install.packages("tidyr")
  library(tidyr)
  
  data.frame(
    Product = c("Tablet", "Laptop"),
    Jan = c(10, 20),
    Feb = c(25, 35),
    Mar = c(18, 20)
  )

  # install.packages("ggplot2")
  library(ggplot2)
  
  revenue_df <- data.frame(
    region = c("North", "East", "South", "West"),
    revenue = c(45000, 54000, 35000, 70000)
  )
  
  ggplot(revenue_df, aes(x = region, y = revenue)) +
    geom_col(fill = "#256fe2") +
    labs(
      title = "Revenue by Region",
      x = "Region",
      y = "Revenue"
    )
  

  dataset <- read.csv("C:/Users/padeh/Downloads/archive/ai4i2020.csv")
  head(dataset, 10)
  dim(dataset)
  str(dataset)
  
