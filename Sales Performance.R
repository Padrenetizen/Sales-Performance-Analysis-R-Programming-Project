#Loading the libraries that will be used for this project
library(datasets)
library(tidyverse)
library(lubridate)

#loading in the dataset
sales <- read.csv("train.csv")
head(sales)
str(sales)

# removing missing values
sales <- sales %>% drop_na(Row.ID, Order.ID, Order.Date, Ship.Date, Ship.Mode,
                           Customer.ID, Customer.Name, Segment, Country, City, 
                           State, Postal.Code, Region, Product.ID, Category,
                           Sub.Category, Product.Name, Sales)

#filtering out negative sales
sales <- sales %>% filter(Sales > 0)

#removing junk rows in order date column
sales$Order.Date <- trimws(sales$Order.Date)
sales$Order.Date[sales$Order.Date == ""] <- NA
sales$Order.Date[sales$Order.Date == "Order Date"] <- NA

#fixing order date column
sales$Order.Date <- lubridate::parse_date_time(
  sales$Order.Date,
  orders = c(
    "mdy",
    "dmy",
    "ymd",
    "mdy HM",
    "mdy HMS"
  )
)
sum(is.na(sales$Order.Date))
head(sales$Order.Date)                        

# fixing ship date column
## removing junk rows
sales$Ship.Date <- trimws(sales$Ship.Date)
sales$Ship.Date[sales$Ship.Date == ""] <- NA
sales$Ship.Date[sales$Ship.Date == "Ship Date"] <- NA

# changing ship date column to real date column
sales$Ship.Date <- lubridate::parse_date_time(
  sales$Ship.Date,
  orders = c(
    "mdy",
    "dmy",
    "ymd",
    "mdy HM",
    "mdy HMS"
  )
)
sum(is.na(sales$Ship.Date))
head(sales$Ship.Date)

# removing excess spacing from character columns
sales$Ship.Mode <- str_trim(sales$Ship.Mode)
sales$Customer.Name <- str_trim(sales$Customer.Name)
sales$Segment <- str_trim(sales$Segment)
sales$Country <- str_trim(sales$Country)
sales$City <- str_trim(sales$City)
sales$State <- str_trim(sales$State)
sales$Region <- str_trim(sales$Region)
sales$Category <- str_trim(sales$Category)
sales$Sub.Category <- str_trim(sales$Sub.Category)

# Adding anew column
# Extracting month & year
sales <- sales %>% mutate(Month = month(Order.Date, label = TRUE),
                          YEAR = year(Order.Date))

# Exploratory analysis
## total sales by region
top_orders <- sales %>%
  group_by(Region) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales)) %>%
  slice_head(n = 4)
top_orders
# west made the most sales

## total sales by country
sales_by_country <- sales %>%
  group_by(Country) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales))
sales_by_country
  
## sales by category
sales_by_category <- sales %>%
  group_by(Category) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales))
sales_by_category
#Technology made the most sales

## sales by product name
sales_by_product_name <- sales %>%
  group_by(Product.Name) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales))
head(10)
sales_by_product_name
# this shows the top 10 products that made the most sales

## sales by product name
sales_by_product_id <- sales %>%
  group_by(Product.ID) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales))
head(10)
sales_by_product_id
# this shows the top 10 products that made the most sales

# sales by month
sales_by_month <- sales %>%
  group_by(Month) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales))
head(10)
sales_by_month

# sales by year
sales_by_year <- sales %>%
  group_by(YEAR) %>%
  summarise(Total.Sales = sum(Sales, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(Total.Sales))
head(10)
sales_by_year



# kpi's
kpi_summary <- sales %>%
  summarise(
    Total.Revenue = sum(Sales, na.rm = TRUE),
    Total.Customers = n_distinct(Customer.ID),
    Total.Orders = n_distinct(Order.ID),
    Average.Order.Value = Total.Revenue / Total.Orders
  )
kpi_summary



## VISUALIZATIONS
library(ggplot2)
ggplot(top_orders, aes(x = Region, y = Total.Sales)) +
  geom_col() +
  labs(title = "Total Sales By Region",
       x = "Region",
       y = "Total Sales")

# sales by category
ggplot(sales_by_category,aes(x = Category, y = Total.Sales)) +
  geom_col() +
  labs(title = "Total Sales By Category",
       x = "Category",
       y = "Total Sales")

# sales by product id
ggplot(sales_by_product_id, aes(x = Product.ID, y = Total.Sales)) +
  geom_col() +
  labs(title = "Top Selling Products By Product ID",
       x = "Product ID",
       y = "Total Sales")

# sales by product name
ggplot(sales_by_product_name, aes(x = Product.Name, y = Total.Sales)) +
  geom_col() +
  labs(title = "Best Selling Products By Product Name",
       x = "Product Name",
       y = "Total Sales")

# sales by month
ggplot(sales_by_month, aes(x = Month, y = Total.Sales)) +
  geom_col() +
  labs(title = "Sales By Month",
       x = "Month",
       y = "Sales")

#yearly sales
ggplot(sales_by_year, aes(x = YEAR, y = Total.Sales)) +
  geom_col() +
  labs(title = "Yearly Sales",
       x = "Year",
       y = "Sales")
