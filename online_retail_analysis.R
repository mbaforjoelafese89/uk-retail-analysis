# ============================================================
# UK Online Retail - Portfolio Analysis
# Dataset: UCI Online Retail Dataset
# ============================================================

# ============================================================
# LIBRARIES
# ============================================================
if (!require(dplyr))    install.packages("dplyr")
if (!require(ggplot2))  install.packages("ggplot2")
if (!require(lubridate))install.packages("lubridate")
if (!require(arules))   install.packages("arules")
if (!require(forecast)) install.packages("forecast")
if (!require(shiny))    install.packages("shiny")

library(dplyr)
library(ggplot2)
library(lubridate)
library(arules)
library(forecast)
library(shiny)

# ============================================================
# 1. INSPECT DATA
# ============================================================
head(online_retail)
str(online_retail)
summary(online_retail)

# ============================================================
# 2. DATA CLEANING
# ============================================================

# Convert date column
online_retail$InvoiceDate <- as.POSIXct(online_retail$InvoiceDate,
                                        format = "%m/%d/%Y %H:%M")

# Remove missing CustomerIDs, cancelled invoices, bad values
retail_clean <- online_retail %>%
  filter(!is.na(CustomerID),
         !grepl("^C", InvoiceNo),
         Quantity > 0,
         UnitPrice > 0) %>%
  mutate(
    Revenue = Quantity * UnitPrice,
    Date    = as.Date(InvoiceDate),
    Year    = format(InvoiceDate, "%Y"),
    Month   = format(InvoiceDate, "%m"),
    Day     = format(InvoiceDate, "%d")
  )

# ============================================================
# 3. KEY BUSINESS METRICS
# ============================================================
total_revenue       <- sum(retail_clean$Revenue)
total_customers     <- length(unique(retail_clean$CustomerID))
total_transactions  <- length(unique(retail_clean$InvoiceNo))
average_order_value <- total_revenue / total_transactions

cat("Total Revenue:       £", round(total_revenue, 2), "\n")
cat("Total Customers:     ",  total_customers, "\n")
cat("Total Transactions:  ",  total_transactions, "\n")
cat("Average Order Value: £", round(average_order_value, 2), "\n")

# ============================================================
# 4. REVENUE BY COUNTRY
# ============================================================
revenue_country <- retail_clean %>%
  group_by(Country) %>%
  summarise(TotalRevenue = sum(Revenue, na.rm = TRUE)) %>%
  arrange(desc(TotalRevenue))

top_countries <- revenue_country %>% slice_max(TotalRevenue, n = 10)

ggplot(top_countries,
       aes(x = reorder(Country, TotalRevenue), y = TotalRevenue)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 Countries by Revenue",
       x = "Country", y = "Total Revenue (£)") +
  theme_minimal()

# ============================================================
# 5. PRODUCT PERFORMANCE
# ============================================================
product_sales <- retail_clean %>%
  group_by(Description) %>%
  summarise(
    TotalQuantity = sum(Quantity),
    TotalRevenue  = sum(Revenue),
    Transactions  = n()
  ) %>%
  arrange(desc(TotalRevenue))

top_products <- product_sales %>% slice_max(TotalRevenue, n = 10)

ggplot(top_products,
       aes(x = reorder(Description, TotalRevenue), y = TotalRevenue)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 10 Products by Revenue",
       x = "Product", y = "Revenue (£)") +
  theme_minimal()

# ============================================================
# 6. SALES TREND ANALYSIS
# ============================================================

# Monthly revenue
monthly_revenue <- retail_clean %>%
  group_by(Year, Month) %>%
  summarise(MonthlyRevenue = sum(Revenue), .groups = "drop") %>%
  arrange(Year, Month)

ggplot(monthly_revenue,
       aes(x = interaction(Month, Year), y = MonthlyRevenue, group = 1)) +
  geom_line(color = "blue", lwd = 1) +
  geom_point(color = "blue") +
  labs(title = "Monthly Revenue Trend",
       x = "Month", y = "Revenue (£)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Daily revenue
daily_sales <- retail_clean %>%
  group_by(Date) %>%
  summarise(DailyRevenue = sum(Revenue, na.rm = TRUE))

ggplot(daily_sales, aes(x = Date, y = DailyRevenue)) +
  geom_line(color = "steelblue") +
  labs(title = "Daily Revenue Trend",
       x = "Date", y = "Revenue (£)") +
  theme_minimal()

# ============================================================
# 7. TOP CUSTOMERS
# ============================================================
customer_summary <- retail_clean %>%
  group_by(CustomerID) %>%
  summarise(
    TotalSpent     = sum(Revenue, na.rm = TRUE),
    TotalPurchases = n(),
    TotalItems     = sum(Quantity, na.rm = TRUE)
  ) %>%
  arrange(desc(TotalSpent))

head(customer_summary, 10)

top_customers <- customer_summary %>% slice_max(TotalSpent, n = 10)

ggplot(top_customers,
       aes(x = reorder(as.factor(CustomerID), TotalSpent), y = TotalSpent)) +
  geom_bar(stat = "identity", fill = "purple") +
  coord_flip() +
  labs(title = "Top 10 Customers by Total Spending",
       x = "Customer ID", y = "Total Spending (£)") +
  theme_minimal()

# ============================================================
# 8. MARKET BASKET ANALYSIS
# ============================================================
transactions_list <- split(retail_clean$Description, retail_clean$InvoiceNo)
transactions      <- as(transactions_list, "transactions")

summary(transactions)

rules <- apriori(
  transactions,
  parameter = list(support = 0.01, confidence = 0.3, minlen = 2)
)

inspect(sort(rules, by = "lift")[1:10])

# ============================================================
# 9. RFM ANALYSIS + K-MEANS CLUSTERING
# ============================================================
max_date <- max(retail_clean$InvoiceDate)

rfm_table <- retail_clean %>%
  group_by(CustomerID) %>%
  summarise(
    Recency   = as.numeric(difftime(max_date, max(InvoiceDate), units = "days")),
    Frequency = n_distinct(InvoiceNo),
    Monetary  = sum(Revenue, na.rm = TRUE)
  ) %>%
  na.omit()

# Scale and cluster
rfm_scaled   <- scale(rfm_table[, 2:4])
set.seed(123)
kmeans_model        <- kmeans(rfm_scaled, centers = 4, nstart = 25)
rfm_table$Cluster   <- as.factor(kmeans_model$cluster)

# Cluster summary
aggregate(rfm_table[, 2:4], by = list(Cluster = rfm_table$Cluster), mean)

# Plot
ggplot(rfm_table, aes(x = Frequency, y = Monetary, color = Cluster)) +
  geom_point(alpha = 0.7) +
  labs(title = "Customer Segmentation (K-Means Clustering)",
       x = "Purchase Frequency", y = "Total Spending (£)") +
  theme_minimal()

# ============================================================
# 10. SALES FORECASTING
# ============================================================
sales_ts       <- ts(daily_sales$DailyRevenue, frequency = 7)
forecast_model <- HoltWinters(sales_ts)
sales_forecast <- forecast(forecast_model, h = 30)

plot(sales_forecast,
     main = "Sales Forecast (Next 30 Days)",
     xlab = "Time",
     ylab = "Revenue (£)")

# ============================================================
# 11. SHINY DASHBOARD
# ============================================================
country_sales <- retail_clean %>%
  group_by(Country) %>%
  summarise(Revenue = sum(Revenue, na.rm = TRUE)) %>%
  arrange(desc(Revenue))

product_dash <- retail_clean %>%
  group_by(Description) %>%
  summarise(Revenue = sum(Revenue, na.rm = TRUE)) %>%
  arrange(desc(Revenue)) %>%
  head(10)

ui <- fluidPage(
  titlePanel("Retail Business Intelligence Dashboard"),
  fluidRow(
    column(6, plotOutput("countryPlot")),
    column(6, plotOutput("productPlot"))
  ),
  fluidRow(
    column(12, plotOutput("salesTrend"))
  )
)

server <- function(input, output) {

  output$countryPlot <- renderPlot({
    ggplot(head(country_sales, 10),
           aes(x = reorder(Country, Revenue), y = Revenue)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      coord_flip() +
      labs(title = "Top Countries by Revenue", x = "Country", y = "Revenue (£)") +
      theme_minimal()
  })

  output$productPlot <- renderPlot({
    ggplot(product_dash,
           aes(x = reorder(Description, Revenue), y = Revenue)) +
      geom_bar(stat = "identity", fill = "darkgreen") +
      coord_flip() +
      labs(title = "Top Products", x = "Product", y = "Revenue (£)") +
      theme_minimal()
  })

  output$salesTrend <- renderPlot({
    ggplot(daily_sales, aes(x = Date, y = DailyRevenue)) +
      geom_line(color = "purple") +
      labs(title = "Daily Revenue Trend", x = "Date", y = "Revenue (£)") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
