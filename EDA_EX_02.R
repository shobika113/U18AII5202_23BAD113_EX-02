print("NAME: K SHOBIKA")
print("ROLL NUMBER: 23BAD113")
library(ggplot2)
library(dplyr)
data <- read.csv("/content/2.ecommerce_transactions.csv")
head(data)
data <- na.omit(data)
data$Transaction_Date <- as.Date(data$Transaction_Date, format = "%m/%d/%Y")
data$Month <- format(data$Transaction_Date, "%b")
data$Product_Category <- as.factor(data$Product_Category)
data$Payment_Mode <- as.factor(data$Payment_Mode)
data$Region <- as.factor(data$Region)
ggplot(data, aes(x = Transaction_Amount)) +
  geom_histogram(bins = 10, fill = "skyblue", color = "black") +
  labs(
    title = "Distribution of Transaction Amounts",
    x = "Transaction Amount",
    y = "Frequency"
  ) +
  theme_minimal()
ggplot(data, aes(y = Transaction_Amount)) +
  geom_boxplot(fill = "lightgreen") +
  labs(
    title = "Outlier Detection using Boxplot",
    y = "Transaction Amount"
  ) +
  theme_minimal()
monthly_sales <- data %>%
  group_by(Month, Product_Category) %>%
  summarise(Total_Sales = sum(Transaction_Amount))
ggplot(monthly_sales, aes(x = Month, y = Product_Category, fill = Total_Sales)) +
  geom_tile(color = "white") +
  labs(
    title = "Monthly Sales Intensity Heatmap",
    x = "Month",
    y = "Product Category"
  ) +
  theme_minimal()