# Step 2: Install required packages (only installs ones you don't already have)
required_packages <- c("dplyr", "ggplot2", "scales", "lubridate")
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages)
}

# Load the packages into your current R session
library(dplyr)
library(ggplot2)
library(scales)
library(lubridate)
# ==============================================================================
# QUESTION 3: Importing & Inspecting the Dataset in R
# ==============================================================================

# 1. Import dataset (latin1 encoding prevents errors on international names)
dataco <- read.csv("DataCoSupplyChainDataset.csv",
                   skip = 1,
                   fileEncoding = "latin1",
                   comment.char = "",
                   stringsAsFactors = FALSE)

# 2. Check dimensions (rows and columns) and variable structure
dim(dataco)
str(dataco)

# 3. Preview first 6 rows (first 7 columns) and summary of key numeric variables
head(dataco[, 1:7])
summary(dataco[, c("Days.for.shipping..real.",
                   "Days.for.shipment..scheduled.",
                   "Benefit.per.order",
                   "Sales",
                   "Order.Item.Discount.Rate",
                   "Late_delivery_risk")])

# 4. Identify missing values (only show columns with NA > 0)
na_counts <- colSums(is.na(dataco))
na_counts[na_counts > 0]

# 5. Identify exact duplicate records
sum(duplicated(dataco))

# 6. Check for data quality anomalies (country labels & column-shifted ZIPs)
table(dataco$Customer.Country, useNA = "ifany")
tail(sort(table(dataco$Customer.State), decreasing = TRUE), 5)
dataco[dataco$Customer.State %in% c("95758", "91732"),
       c("Customer.City", "Customer.State", "Customer.Zipcode", "Customer.Country")]
readLines("DataCoSupplyChainDataset.csv", n = 3)

# ==============================================================================
# QUESTION 4: Data Preprocessing in R
# ==============================================================================

# Make a working copy so the raw dataset stays intact
clean_df <- dataco

# 1. Remove exact duplicate records
rows_before <- nrow(clean_df)
clean_df <- distinct(clean_df)
cat("Duplicate rows removed:", rows_before - nrow(clean_df), "\n")

# 2. Repair the 3 column-shifted rows in Customer.City / Customer.State / Customer.Zipcode
shift_idx <- clean_df$Customer.State %in% c("95758", "91732")
clean_df$Customer.Zipcode[shift_idx] <- as.numeric(clean_df$Customer.State[shift_idx])
clean_df$Customer.State[shift_idx]   <- "CA"
clean_df$Customer.City[shift_idx]    <- ifelse(
  clean_df$Customer.Zipcode[shift_idx] == 95758, "Elk Grove", "El Monte"
)

# 3. Impute remaining missing values in Customer.Lname with "Unknown"
clean_df$Customer.Lname[is.na(clean_df$Customer.Lname)] <- "Unknown"

# 4. Standardize inconsistent country text ("EE. UU." -> "United States")
clean_df$Customer.Country[clean_df$Customer.Country == "EE. UU."] <- "United States"

# 5. Convert date strings into proper POSIXct date-time objects
clean_df$Order.Date <- as.POSIXct(clean_df$order.date..DateOrders.,
                                  format = "%m/%d/%Y %H:%M",
                                  tz = "UTC")
clean_df$Shipping.Date <- as.POSIXct(clean_df$shipping.date..DateOrders.,
                                     format = "%m/%d/%Y %H:%M",
                                     tz = "UTC")

# 6. Select relevant analytical variables (drop 100% missing, >86% missing,
#    masked PII, constant columns, and redundant duplicate columns)
clean_df <- clean_df %>%
  select(
    Order.Id, Order.Date, Shipping.Date,
    Type, Shipping.Mode, Delivery.Status, Late_delivery_risk,
    Days.for.shipping..real., Days.for.shipment..scheduled.,
    Order.Status, Market, Order.Region, Order.Country,
    Customer.Segment, Customer.Country, Customer.State, Customer.Zipcode,
    Department.Name, Category.Name, Product.Name,
    Order.Item.Quantity, Order.Item.Product.Price,
    Order.Item.Discount, Order.Item.Discount.Rate,
    Sales, Sales.per.customer, Benefit.per.order, Order.Item.Profit.Ratio
  )

# 7. Verify the cleaned dataset
dim(clean_df)
sum(is.na(clean_df))
table(clean_df$Customer.Country)
sum(grepl("^[0-9]+$", clean_df$Customer.State))

# ==============================================================================
# QUESTION 5: Data Transformation in R
# ==============================================================================

# 1. Attribute Construction (Feature Engineering)
# Calculate exact shipping delay in days (positive = late, negative = early)
# and create a binary profitability flag
clean_df <- clean_df %>%
  mutate(
    Shipping_Delay_Days = Days.for.shipping..real. - Days.for.shipment..scheduled.,
    Is_Profitable = ifelse(Benefit.per.order > 0, "Profitable", "Loss_or_BreakEven")
  )

# 2. Normalization (Min-Max Scaling) & Z-Score Standardization
# (a) Min-Max normalization of Sales to [0, 1]
min_max_norm <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}
clean_df$Sales_Norm <- min_max_norm(clean_df$Sales)

# (b) Z-score standardization of Benefit.per.order (mean = 0, sd = 1)
clean_df$Benefit_Z <- as.numeric(scale(clean_df$Benefit.per.order))

# 3. Discretization (Binning Discount Rate into 4 Business Tiers)
clean_df$Discount_Tier <- cut(
  clean_df$Order.Item.Discount.Rate,
  breaks = c(-Inf, 0, 0.05, 0.15, Inf),
  labels = c("None (0%)", "Low (1-5%)", "Medium (6-15%)", "High (>15%)")
)

# ==============================================================================
# QUESTION 6: Exploratory Data Analysis (EDA) & Univariate Analysis
# ==============================================================================

# Helper function for statistical mode (base R's mode() returns data type, not statistical mode)
get_mode <- function(x) {
  ux <- unique(na.omit(x))
  ux[which.max(tabulate(match(x, ux)))]
}

# 1. Summary statistics for key numerical variables
num_vars <- c("Sales",
              "Benefit.per.order",
              "Order.Item.Quantity",
              "Order.Item.Discount.Rate",
              "Days.for.shipping..real.",
              "Days.for.shipment..scheduled.",
              "Shipping_Delay_Days")

eda_summary <- data.frame(
  Variable = num_vars,
  Mean     = sapply(clean_df[num_vars], function(x) round(mean(x, na.rm = TRUE), 2)),
  Median   = sapply(clean_df[num_vars], function(x) round(median(x, na.rm = TRUE), 2)),
  Mode     = sapply(clean_df[num_vars], function(x) round(get_mode(x), 2)),
  Min      = sapply(clean_df[num_vars], function(x) round(min(x, na.rm = TRUE), 2)),
  Max      = sapply(clean_df[num_vars], function(x) round(max(x, na.rm = TRUE), 2)),
  Range    = sapply(clean_df[num_vars], function(x) round(diff(range(x, na.rm = TRUE)), 2)),
  SD       = sapply(clean_df[num_vars], function(x) round(sd(x, na.rm = TRUE), 2)),
  IQR      = sapply(clean_df[num_vars], function(x) round(IQR(x, na.rm = TRUE), 2)),
  row.names = NULL
)
print(eda_summary)

# 2. Univariate frequency tables (counts and percentages) for key categorical variables
cat_vars <- c("Shipping.Mode", "Delivery.Status", "Market", "Customer.Segment", "Type")
for (v in cat_vars) {
  cat("\n---", v, "---\n")
  tbl <- sort(table(clean_df[[v]]), decreasing = TRUE)
  pct <- round(prop.table(tbl) * 100, 2)
  print(cbind(Count = tbl, Percent = pct))
}
# 4. Inspect the transformed variables
summary(clean_df[, c("Shipping_Delay_Days", "Sales_Norm", "Benefit_Z")])
table(clean_df$Is_Profitable)
table(clean_df$Discount_Tier)

# ==============================================================================
# QUESTION 7: Data Visualizations Using ggplot2
# ==============================================================================

# --- Plot 1: Histogram of Order-Item Sales ---
mean_sales   <- mean(clean_df$Sales, na.rm = TRUE)
median_sales <- median(clean_df$Sales, na.rm = TRUE)

p1 <- ggplot(clean_df, aes(x = Sales)) +
  geom_histogram(bins = 40, fill = "#2C7BB6", color = "white", alpha = 0.85) +
  geom_vline(xintercept = mean_sales, color = "#D7191C", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = median_sales, color = "#1A9641", linetype = "dotted", linewidth = 1.1) +
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = comma_format()) +
  labs(
    title = "Distribution of Order-Item Sales (DataCo Supply Chain)",
    subtitle = paste0("Red dashed = Mean ($", round(mean_sales, 2),
                      ") | Green dotted = Median ($", round(median_sales, 2), ")"),
    x = "Sales ($ USD)",
    y = "Number of Order Items"
  ) +
  theme_minimal(base_size = 12)

print(p1)
ggsave("plot1_sales_histogram.png", plot = p1, width = 8, height = 4.5, dpi = 150)

# --- Plot 2: Bar Chart of Late Delivery Rate by Shipping Mode ---
mode_summary <- clean_df %>%
  group_by(Shipping.Mode) %>%
  summarise(Late_Rate = mean(Late_delivery_risk, na.rm = TRUE) * 100, .groups = "drop") %>%
  arrange(desc(Late_Rate))

overall_late <- mean(clean_df$Late_delivery_risk, na.rm = TRUE) * 100

p2 <- ggplot(mode_summary,
             aes(x = reorder(Shipping.Mode, -Late_Rate), y = Late_Rate, fill = Shipping.Mode)) +
  geom_col(show.legend = FALSE) +
  geom_hline(yintercept = overall_late, color = "black", linetype = "dashed", linewidth = 0.9) +
  geom_text(aes(label = paste0(round(Late_Rate, 2), "%")),
            vjust = -0.5, fontface = "bold", size = 4) +
  scale_fill_manual(values = c(
    "First Class"    = "#D7191C",
    "Second Class"   = "#FDAE61",
    "Same Day"       = "#ABD9E9",
    "Standard Class" = "#2C7BB6"
  )) +
  scale_y_continuous(limits = c(0, 108), labels = function(x) paste0(x, "%")) +
  labs(
    title = "Late Delivery Rate (%) by Shipping Mode",
    subtitle = paste0("Dashed line indicates overall average (", round(overall_late, 2), "%)"),
    x = "Shipping Mode",
    y = "Late Delivery Rate (%)"
  ) +
  theme_minimal(base_size = 12)

print(p2)
ggsave("plot2_late_delivery_by_mode.png", plot = p2, width = 8, height = 4.5, dpi = 150)

# --- Plot 3: Box Plot of Profit per Order by Discount Tier ---
p3 <- ggplot(clean_df, aes(x = Discount_Tier, y = Benefit.per.order, fill = Discount_Tier)) +
  geom_boxplot(outlier.alpha = 0.15, show.legend = FALSE) +
  geom_hline(yintercept = 0, color = "#D7191C", linetype = "dashed", linewidth = 0.9) +
  coord_cartesian(ylim = c(-200, 250)) +
  scale_fill_brewer(palette = "Blues") +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Order Profit Distribution by Discount Tier (Zoomed to -$200 to $250)",
    subtitle = "Red dashed line indicates break-even ($0 profit)",
    x = "Discount Tier",
    y = "Benefit per Order ($ USD)"
  ) +
  theme_minimal(base_size = 12)

print(p3)
ggsave("plot3_profit_by_discount_boxplot.png", plot = p3, width = 8, height = 4.5, dpi = 150)

# --- Plot 4: Line Plot of Monthly Total Sales Trend (Jan 2015 - Jan 2018) ---
monthly_sales <- clean_df %>%
  mutate(Order_Month = floor_date(Order.Date, unit = "month")) %>%
  group_by(Order_Month) %>%
  summarise(
    Total_Sales  = sum(Sales, na.rm = TRUE),
    Total_Profit = sum(Benefit.per.order, na.rm = TRUE),
    Order_Items  = n(),
    .groups = "drop"
  )

p4 <- ggplot(monthly_sales, aes(x = Order_Month, y = Total_Sales)) +
  geom_line(color = "#2C7BB6", linewidth = 1.1) +
  geom_point(color = "#2C7BB6", size = 1.8) +
  scale_y_continuous(labels = function(x) paste0("$", formatC(x / 1e6, format = "f", digits = 2), "M")) +
  labs(
    title = "Monthly Total Sales Trend (Jan 2015 - Jan 2018)",
    x = "Order Month",
    y = "Total Sales ($ USD)"
  ) +
  theme_minimal(base_size = 12)

print(p4)
ggsave("plot4_monthly_sales_trend.png", plot = p4, width = 8.5, height = 4.5, dpi = 150)

# ==============================================================================
# QUESTION 8: Supporting Business Decision-Making Tables
# ==============================================================================

# 1. Shipping Mode Performance Summary
shipping_perf <- clean_df %>%
  group_by(Shipping.Mode) %>%
  summarise(
    Order_Items    = n(),
    Late_Rate_Pct  = round(mean(Late_delivery_risk) * 100, 2),
    Avg_Real_Days  = round(mean(Days.for.shipping..real.), 2),
    Avg_Sched_Days = round(mean(Days.for.shipment..scheduled.), 2),
    Avg_Delay_Days = round(mean(Shipping_Delay_Days), 2),
    Avg_Profit     = round(mean(Benefit.per.order), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(Late_Rate_Pct))
print(shipping_perf)

# 2. Profitability by Discount Tier
discount_perf <- clean_df %>%
  group_by(Discount_Tier) %>%
  summarise(
    Order_Items   = n(),
    Avg_Sales     = round(mean(Sales), 2),
    Avg_Profit    = round(mean(Benefit.per.order), 2),
    Median_Profit = round(median(Benefit.per.order), 2),
    Loss_Rate_Pct = round(mean(Benefit.per.order < 0) * 100, 2),
    .groups = "drop"
  )
print(discount_perf)

# 3. Market Revenue, Profit, and Late Delivery Summary
market_perf <- clean_df %>%
  group_by(Market) %>%
  summarise(
    Order_Items   = n(),
    Total_Sales   = round(sum(Sales), 2),
    Avg_Sales     = round(mean(Sales), 2),
    Total_Profit  = round(sum(Benefit.per.order), 2),
    Avg_Profit    = round(mean(Benefit.per.order), 2),
    Late_Rate_Pct = round(mean(Late_delivery_risk) * 100, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Sales))
print(market_perf)

# 4. Late-2017 Monthly Sales Contraction Check (Last 6 Months)
print(tail(monthly_sales, 6))
