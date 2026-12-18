###########################################################
### PART 1:
# Importing Required Packages and Dataset
##############################################################
##------------------------------------------------------------
## 1. Loading Required Packages
##------------------------------------------------------------
library(readxl)
library(dplyr)
library(lubridate)
library(ggplot2)
library(tidyr)
library(scales)
library(extraDistr)
library(stats)
##------------------------------------------------------------
## 3. Import Dataset
##------------------------------------------------------------
data <- read_excel("Namujustjustjust.xlsx")
##------------------------------------------------------------
## 4. Display Dataset Information
##------------------------------------------------------------
cat("=========================================\n")
cat("DATASET INFORMATION\n")
cat("=========================================\n")
# Dimensions of Dataset
dim(data)
cat("\n")
# Structure of Dataset
str(data)
cat("\n")
# Variable names
names(data)
cat("\n")
##------------------------------------------------------------
## 5. Summary Statistics
##------------------------------------------------------------
summary(data)
##------------------------------------------------------------
## 6. Check Data Types
##------------------------------------------------------------
sapply(data, class)
##------------------------------------------------------------
## 7. Count Missing Values
##------------------------------------------------------------
missing_values <- colSums(is.na(data))
missing_values	
##------------------------------------------------------------
## 8. Total Missing Values
##------------------------------------------------------------
cat("\nTotal Missing Values =",
    sum(is.na(data)),"\n")
##------------------------------------------------------------
## 9. Number of Duplicate Records
##------------------------------------------------------------
duplicates <- sum(duplicated(data))
cat("Duplicate Records =", duplicates,"\n")
##------------------------------------------------------------
## 10. Save Imported Dataset
##------------------------------------------------------------
save(data,file = "Part1_Imported_Data.RData")
###########################################################
## PART 2
# DATA CLEANING AND PRE-PROCESSING
#############################################################
##------------------------------------------------------------
## 1. Load Imported Dataset
##------------------------------------------------------------
load("Part1_Imported_Data.RData")
##------------------------------------------------------------
## 2. Display Initial Dataset Size
##------------------------------------------------------------
cat("=========================================\n")
cat("INITIAL DATASET\n")
cat("=========================================\n")
cat("Rows :", nrow(data), "\n")
cat("Columns :", ncol(data), "\n\n")
##------------------------------------------------------------
## 3. Convert Date Variables
##------------------------------------------------------------
data$TransactionDate   <- as.Date(data$TransactionDate)
data$FirstPurchaseDate <- as.Date(data$FirstPurchaseDate)
data$LastPurchaseDate  <- as.Date(data$LastPurchaseDate)
##------------------------------------------------------------
## 4. Remove Missing Customer IDs
##------------------------------------------------------------
retail_clean <- data %>%
  filter(!is.na(CustomerID))
cat("After removing missing Customer IDs:",
    nrow(retail_clean), "rows\n")
##------------------------------------------------------------
## 5. Remove Negative or Zero Quantities
##------------------------------------------------------------
retail_clean <- retail_clean %>%
  filter(Quantity > 0)
cat("After removing invalid quantities:",
    nrow(retail_clean), "rows\n")
##------------------------------------------------------------
## 6. Remove Non-positive Unit Prices
##------------------------------------------------------------
retail_clean <- retail_clean %>%
  filter(UnitPrice > 0)
cat("After removing invalid Unit Prices:",
    nrow(retail_clean), "rows\n")
##------------------------------------------------------------
## 7. Remove Non-positive Total Amounts
##------------------------------------------------------------
retail_clean <- retail_clean %>%
  filter(TotalAmount > 0)
cat("After removing invalid Total Amounts:",
    nrow(retail_clean), "rows\n")
##------------------------------------------------------------
## 8. Remove Duplicate Transactions
##------------------------------------------------------------
retail_clean <- retail_clean %>%
  distinct()
cat("After removing duplicates:",
    nrow(retail_clean), "rows\n")
##------------------------------------------------------------
## 9. Check Missing Values Again
##------------------------------------------------------------
cat("\n")
cat("Remaining Missing Values\n")
colSums(is.na(retail_clean))
##------------------------------------------------------------
## 10. Number of Customers
##------------------------------------------------------------
customers <- n_distinct(retail_clean$CustomerID)
cat("\n")
cat("Number of Customers =", customers, "\n")
##------------------------------------------------------------
## 11. Number of Transactions
##------------------------------------------------------------
transactions <- nrow(retail_clean)
cat("Number of Transactions =", transactions, "\n")
##------------------------------------------------------------
## 12. Total Revenue
##------------------------------------------------------------
total_revenue <- sum(retail_clean$TotalAmount)
cat("Total Revenue =", total_revenue, "\n")
##------------------------------------------------------------
## 13. Average Transaction Value
##------------------------------------------------------------
average_transaction <- mean(retail_clean$TotalAmount)
cat("Average Transaction Value =", average_transaction, "\n")
##------------------------------------------------------------
## 14. Save Clean Dataset
##------------------------------------------------------------
save(retail_clean,file = "Part2_Clean_Data.RData")
##------------------------------------------------------------
## 15. Preview Clean Dataset
##------------------------------------------------------------
head(retail_clean)
summary(retail_clean)
##############################################################
## PART 3
# EXPLORATORY DATA ANALYSIS (EDA)
##############################################################
##-----------------------------------------------------------
## 1. Load Clean Dataset
##------------------------------------------------------------
load("Part2_Clean_Data.RData")
library(dplyr)
library(ggplot2)
library(lubridate)
library(scales)
##------------------------------------------------------------
## 2. General Dataset Summary
##------------------------------------------------------------
cat("=========================================\n")
cat("EXPLORATORY DATA ANALYSIS\n")
cat("=========================================\n")
cat("Number of Customers:",
    n_distinct(retail_clean$CustomerID), "\n")
cat("Number of Transactions:",
    nrow(retail_clean), "\n")
cat("Study Period:\n")
range(retail_clean$TransactionDate)
##------------------------------------------------------------
## 3. Purchase Frequency per Customer
##------------------------------------------------------------
purchase_frequency <-
  retail_clean %>%
  group_by(CustomerID) %>%
  summarise(
    Purchases = n())
summary(purchase_frequency$Purchases)
##------------------------------------------------------------
## 4. Distribution of Customer Purchases
##------------------------------------------------------------
ggplot(purchase_frequency,aes(x = Purchases)) +
  geom_histogram(bins = 30,fill = "steelblue",
                 color = "black") +scale_x_continuous(
                   breaks = seq(0,max(purchase_frequency$Purchases),
                                by = 2)) +labs(title = "Distribution of Customer Purchase Frequency",
                                               x = "Number of Purchases",
                                               y = "Number of Customers") + theme_minimal()
##------------------------------------------------------------
## 5. Monthly Sales 
##------------------------------------------------------------
monthly_sales <-retail_clean %>%
  mutate(Month = floor_date(TransactionDate, "month")
  ) %>%group_by(Month) %>%
  summarise(Revenue = sum(TotalAmount))
monthly_sales
ggplot(monthly_sales,aes(x = Month, y = Revenue)) +
  geom_line(linewidth = 1.2,
            colour = "blue") +geom_point(size = 2,
                                         colour = "red") +scale_x_date(date_breaks = "1 month",
                                                                       date_labels = "%Y-%m") +scale_y_continuous(
                                                                         labels = comma) +labs(
                                                                           title = "Monthly Sales Revenue",
                                                                           x = "Month",y = "Revenue (UGX)") +
  theme_minimal() +theme(axis.text.x = element_text(
    angle = 90,vjust = 0.5,hjust = 1))
##------------------------------------------------------------
## 6. Customer Revenue Summary
##------------------------------------------------------------
customer_summary <-retail_clean %>%
  group_by(CustomerID) %>%
  summarise(Purchases = n(),Revenue = sum(TotalAmount),
            AveragePurchase = mean(TotalAmount))
summary(customer_summary)
##------------------------------------------------------------
## 7. Save EDA
##------------------------------------------------------------
save(purchase_frequency,monthly_sales,customer_summary,
     file = "Part3_EDA.RData")
##############################################################
## PART 4
# CREATE CALIBRATION AND VALIDATION DATASETS
##############################################################
##-----------------------------------------------------------
## 1. Load Clean Dataset
##------------------------------------------------------------
load("Part2_Clean_Data.RData")
library(dplyr)
library(lubridate)
##------------------------------------------------------------
## 2. Study Period
##------------------------------------------------------------
cat("=========================================\n")
cat("CALIBRATION AND VALIDATION PERIODS\n")
cat("=========================================\n")
range(retail_clean$TransactionDate)
##------------------------------------------------------------
## 3. Define Split Date
##------------------------------------------------------------
split.date <- as.Date("2022-06-30")
cat("\nSplit Date:", split.date, "\n")
##------------------------------------------------------------
## 4. Create Calibration Dataset
##------------------------------------------------------------
calibration <-retail_clean %>%
  filter(TransactionDate <= split.date)
##------------------------------------------------------------
## 5. Create Validation Dataset
##------------------------------------------------------------
validation <-retail_clean %>%
  filter(TransactionDate > split.date)
##------------------------------------------------------------
## 6. Dataset Sizes
##------------------------------------------------------------
cat("\n")
cat("Calibration Transactions:",nrow(calibration), "\n")
cat("Validation Transactions:",nrow(validation), "\n")
##------------------------------------------------------------
## 7. Number of Customers
##------------------------------------------------------------
cat("\n")
cat("Calibration Customers:",
    n_distinct(calibration$CustomerID), "\n")
cat("Validation Customers:",
    n_distinct(validation$CustomerID), "\n")
##------------------------------------------------------------
## 8. Date Ranges
##------------------------------------------------------------
cat("\nCalibration Period\n")
range(calibration$TransactionDate)
cat("\nValidation Period\n")
range(validation$TransactionDate)
##------------------------------------------------------------
## 9. Revenue Comparison
##------------------------------------------------------------
calibration_revenue <- sum(calibration$TotalAmount)
validation_revenue <- sum(validation$TotalAmount)
cat("\nCalibration Revenue:",calibration_revenue, "\n")
cat("Validation Revenue:",validation_revenue, "\n")
##------------------------------------------------------------
## 10. Customer Overlap
##------------------------------------------------------------
common_customers <-
  intersect(calibration$CustomerID,validation$CustomerID)
cat("\nCustomers appearing in both periods:",
    length(common_customers), "\n")
##------------------------------------------------------------
## 11. Summary Tables
##------------------------------------------------------------
summary(calibration)
summary(validation)
##------------------------------------------------------------
## 12. Save 
##------------------------------------------------------------
save(calibration, validation,split.date,
     file ="Part4_Calibration_Validation.RData")
cat("\nDatasets successfully saved.\n")	
##############################################################
## PART 5
# PREPARE BG/BB RECENCY-FREQUENCY MATRIX
##############################################################
##---------------------------------------------------------
## 1. Load Calibration Data
##------------------------------------------------------------
load("Part4_Calibration_Validation.RData")
library(dplyr)
library(lubridate)
##------------------------------------------------------------
## 2. Create Event Log
##------------------------------------------------------------
elog <- calibration %>%
  transmute(cust = CustomerID,
            date = as.Date(TransactionDate))
##------------------------------------------------------------
## 3. Calibration Start Date
##------------------------------------------------------------
start.date <- min(elog$date)
##------------------------------------------------------------
## 4. Convert Dates to Monthly Periods
##------------------------------------------------------------
elog <- elog %>%mutate(
  month = interval(start.date, date) %/% months(1) + 1)
##------------------------------------------------------------
## 5. One Purchase per Customer per Month
##------------------------------------------------------------
elog <- elog %>%distinct(cust, month)
##------------------------------------------------------------
## 6. Number of Calibration Periods
##------------------------------------------------------------
n.cal <- max(elog$month)
cat("Calibration periods =", n.cal, "\n")
##------------------------------------------------------------
## 7. Customer Summary
##------------------------------------------------------------
customer.summary <- elog %>%
  group_by(cust) %>%summarise(x = n() - 1,
                              t.x = ifelse(n()==1,0,max(month)-1),
                              n.cal = n.cal,.groups="drop")
head(customer.summary)
##------------------------------------------------------------
## 8. Aggregate into RF Matrix
##------------------------------------------------------------
rf.matrix <- customer.summary %>%
  group_by(x,t.x,n.cal) %>%
  summarise(custs = n(),.groups="drop")
summary(rf.matrix)
##------------------------------------------------------------
## 9. Save 
##------------------------------------------------------------
save(elog, customer.summary,
     rf.matrix,	file="Part5_BG_BB_Preparation.RData")
cat("\nPart 5 completed successfully.\n")
##############################################################
## PART 6
# BG/BB PARAMETER ESTIMATION USING MAXIMUM LIKELIHOOD ESTIMATION
##############################################################
###-----------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------
load("Part5_BG_BB_Preparation.RData")
library(BTYD)
##------------------------------------------------------------
## 2. Display RF Matrix
##------------------------------------------------------------
cat("=========================================\n")
cat("BG/BB PARAMETER ESTIMATION\n")
cat("=========================================\n\n")
head(rf.matrix)
summary(rf.matrix)
##------------------------------------------------------------
## 3. Convert RF Matrix to Numeric Matrix
##------------------------------------------------------------
rf.mat <- as.matrix(rf.matrix)
storage.mode(rf.mat) <- "numeric"
##------------------------------------------------------------
## 4. Starting Values
##------------------------------------------------------------
start.params <- c(alpha = 1,beta  = 1,gamma = 1, delta = 1)
##------------------------------------------------------------
## 5. Estimate BG/BB Parameters
##------------------------------------------------------------
bgbb.params <- bgbb.EstimateParameters(
  rf.matrix = rf.mat,par.start = start.params)
##------------------------------------------------------------
## 6. Display Estimated Parameters
##------------------------------------------------------------
cat("\nEstimated BG/BB Parameters\n")
cat("---------------------------------\n")
parameter.table <- data.frame(
  Parameter = c("Alpha", "Beta","Gamma", "Delta"),
  Estimate = round(bgbb.params,6))
print(parameter.table)
##------------------------------------------------------------
## 7. Save Estimated Parameters
##------------------------------------------------------------
save(bgbb.params,file="Part6_BG_BB_Parameters.RData")
cat("\nParameter estimation completed successfully.\n")
###############################################################
## PART 7
## CUSTOMER PURCHASE ACTIVITY PROBABILITY
## (BG/BB MODEL)
###############################################################
##------------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------
load("Part5_BG_BB_Preparation.RData")
load("Part6_BG_BB_Parameters.RData")
library(BTYD)
library(dplyr)
##------------------------------------------------------------
## 2. Display Estimated Parameters
##------------------------------------------------------------
cat("=========================================\n")
cat("CUSTOMER PURCHASE ACTIVITY PROBABILITY\n")
cat("=========================================\n\n")
cat("Estimated BG/BB Parameters\n")
print(round(bgbb.params, 6))
##------------------------------------------------------------
## 3. Calculate Probability of Customer Activity
##------------------------------------------------------------
customer.summary$PActive <-bgbb.PAlive(
  params = bgbb.params,x = customer.summary$x,
  t.x = customer.summary$t.x,n.cal = customer.summary$n.cal)
##------------------------------------------------------------
## 4. Display Results
##------------------------------------------------------------
cat("\nFirst Ten Customers\n")
cat("---------------------------------\n")
print(
  head(customer.summary, 10))
##------------------------------------------------------------
## 5. Summary Statistics
##------------------------------------------------------------
cat("\nSummary of Probability of Customer Activity\n")
cat("---------------------------------\n")
print(
  summary(customer.summary$PActive))
##------------------------------------------------------------
## 6. Plot Distribution
##------------------------------------------------------------
hist(customer.summary$PActive,breaks = 20,
     col = "skyblue",border = "white",
     main = "Distribution of Customer Activity Probability",
     xlab = "Probability of Customer Activity")
##------------------------------------------------------------
## 7. Save Results
##------------------------------------------------------------
save(customer.summary,file = "Part7_PActive.RData")
cat("\nCustomer activity probability successfully computed.\n")
##############################################################
## PART 8
# EXPECTED FUTURE TRANSACTIONS (BG/BB MODEL)
##############################################################
###-----------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------
load("Part7_PActive.RData")
load("Part6_BG_BB_Parameters.RData")
library(BTYD)
library(dplyr)
##------------------------------------------------------------
## 2. Display Model Information
##------------------------------------------------------------
cat("=========================================\n")
cat("EXPECTED FUTURE TRANSACTIONS\n")
cat("=========================================\n\n")
cat("Estimated BG/BB Parameters\n")
print(round(bgbb.params,6))
##------------------------------------------------------------
## 3. Define Forecast Horizon
##------------------------------------------------------------
# Future period = 6 months
n.future <- 6
##------------------------------------------------------------
## 4. Calculate Expected Future Transactions
##------------------------------------------------------------
customer.summary$ExpectedTransactions <-
  bgbb.ConditionalExpectedTransactions(
    params = bgbb.params,
    n.cal = customer.summary$n.cal,
    n.star = n.future,x = customer.summary$x,
    t.x = customer.summary$t.x)
##------------------------------------------------------------
## 6. Summary Statistics
##------------------------------------------------------------
cat("\nSummary of Expected Transactions\n")
cat("---------------------------------\n")
print(summary(customer.summary$ExpectedTransactions))
##------------------------------------------------------------
## 7. Plot Distribution
##------------------------------------------------------------
hist(customer.summary$ExpectedTransactions,breaks = 20,
     main = "Distribution of Expected Future Transactions",
     xlab = "Expected Transactions (Next 6 Months)")
##------------------------------------------------------------
## 8. Save Results
##------------------------------------------------------------
save(customer.summary,
     file = "Part8_ExpectedTransactions.RData")
cat("\nExpected future transactions successfully calculated.\n")
##############################################################
## PART 9 
# GAMMA-GAMMA (SPEND) MODEL FOR MONETARY VALUE ESTIMATION
# USING CALIBRATION DATA AND CALIBRATION PERIOD
##############################################################

##------------------------------------------------------------
## 1. Load Calibration Dataset
##------------------------------------------------------------

load("Part4_Calibration_Validation.RData")

library(BTYD)
library(dplyr)
library(lubridate)

##------------------------------------------------------------
## 2. Display Calibration Period
##------------------------------------------------------------

cat("=========================================\n")
cat("GAMMA-GAMMA SPEND MODEL ESTIMATION\n")
cat("=========================================\n\n")

cat("Calibration Period:\n")
print(range(calibration$TransactionDate))

cat("\nNumber of Calibration Transactions:",
    nrow(calibration), "\n")

cat("Number of Calibration Customers:",
    n_distinct(calibration$CustomerID), "\n")

##------------------------------------------------------------
## 3. Prepare Monetary Data Using Calibration Data
##------------------------------------------------------------

# Calculate purchase frequency and average transaction
# value for each customer during the calibration period.

spend.data <- calibration %>%
  group_by(CustomerID) %>%
  summarise(
    Purchases = n(),
    AveragePurchase = mean(TotalAmount),
    .groups = "drop"
  )

##------------------------------------------------------------
## 4. Retain Repeat Customers Only
##------------------------------------------------------------

# Gamma-Gamma requires customers with more than
# one purchase during the calibration period.

spend.data <- spend.data %>%
  filter(Purchases > 1) %>%
  select(CustomerID, Purchases, AveragePurchase)

cat("\nNumber of Repeat Customers Used:",
    nrow(spend.data), "\n\n")

print(head(spend.data, 10))

##------------------------------------------------------------
## 5. Estimate Gamma-Gamma Parameters Using MLE
##------------------------------------------------------------

spend.params <- spend.EstimateParameters(
  m.x.vector = spend.data$AveragePurchase,
  x.vector = spend.data$Purchases
)

##------------------------------------------------------------
## 6. Display Estimated Parameters
##------------------------------------------------------------

cat("\nEstimated Gamma-Gamma Parameters\n")
cat("---------------------------------\n")

parameter.table <- data.frame(
  Parameter = c("k", "w", "y"),
  Estimate = round(spend.params, 6)
)

print(parameter.table)

##------------------------------------------------------------
## 7. Calculate Expected Monetary Value
##------------------------------------------------------------

spend.data$ExpectedMonetaryValue <-
  spend.expected.value(
    params = spend.params,
    m.x = spend.data$AveragePurchase,
    x = spend.data$Purchases
  )

##------------------------------------------------------------
## 8. Display Monetary Predictions
##------------------------------------------------------------

cat("\nCustomer Monetary Predictions\n")
cat("---------------------------------\n")

print(head(spend.data, 10))

##------------------------------------------------------------
## 9. Summary Statistics
##------------------------------------------------------------

cat("\nSummary of Expected Monetary Value\n")
cat("---------------------------------\n")

print(summary(spend.data$ExpectedMonetaryValue))

##------------------------------------------------------------
## 10. Save Results
##------------------------------------------------------------

save(
  spend.params,
  spend.data,
  file = "Part9_GammaGamma_Results.RData"
)

cat("\nGamma-Gamma model completed successfully.\n")

##############################################################
## PART 10
# CUSTOMER LIFETIME VALUE (CLV) CALCULATION
# BG/BB + GAMMA-GAMMA + DISCOUNTING
##############################################################
###-----------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------
load("Part7_PActive.RData")
load("Part8_ExpectedTransactions.RData")
load("Part9_GammaGamma_Results.RData")
library(dplyr)
##------------------------------------------------------------
## 2. Prepare BG/BB Customer Data
##------------------------------------------------------------
bgbb.data <- customer.summary %>%
  rename(CustomerID = cust) %>%
  select(CustomerID, PActive, ExpectedTransactions)
##------------------------------------------------------------
## 3. Prepare Gamma-Gamma Monetary Data
##------------------------------------------------------------
gg.data <- spend.data %>%
  select(CustomerID, ExpectedMonetaryValue)
##------------------------------------------------------------
## 4. Merge Purchase and Monetary Models
##------------------------------------------------------------
clv.data <-bgbb.data %>%
  inner_join(gg.data, by = "CustomerID")
##------------------------------------------------------------
## 5. Define Discount Rate
##------------------------------------------------------------
discount_rate <- 0.10
forecast_months <- 6
discount_factor <-
  1 / ((1 + discount_rate)^(forecast_months/12))
cat("Discount Factor:", discount_factor, "\n")
##------------------------------------------------------------
## 6. Calculate 6-Month CLV
##------------------------------------------------------------
clv.data <- clv.data %>%
  mutate(
    CLV_6Months =
      ExpectedTransactions * ExpectedMonetaryValue * discount_factor
  )
##------------------------------------------------------------
## 7. Summary of CLV
##------------------------------------------------------------
cat("\nSummary of 6-Month CLV\n")
cat("---------------------------------\n")
print(summary(clv.data$CLV_6Months))
##############################################################
## PART 11
# CLV VALIDATION USING HOLDOUT PERIOD
# PREDICTED CLV VS ACTUAL DISCOUNTED CLV
##############################################################
###-----------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------
load("Part10_Final_CLV_Results.RData")
load("Part5_BG_BB_Preparation.RData")
library(dplyr)
library(lubridate)
cat("=========================================\n")
cat("CLV VALIDATION\n")
cat("=========================================\n\n")
##----------------------------------------------------------
## 2. Check Holdout Data
##------------------------------------------------------------
cat("Holdout Data Summary\n")
cat("---------------------------------\n")
summary(validation)
##------------------------------------------------------------
## 3. Calculate Actual Holdout Customer Revenue
##------------------------------------------------------------
actual.revenue <-validation %>%
  group_by(CustomerID) %>%
  summarise(ActualTransactions = n(),
            ActualRevenue = sum(TotalAmount),.groups = "drop")
cat("\nActual Holdout Revenue Summary\n")
cat("---------------------------------\n")
print(summary(actual.revenue$ActualRevenue))
##------------------------------------------------------------
## 4. Discount Actual CLV Using 10%
##------------------------------------------------------------
discount_rate <- 0.10
forecast_months <- 6
discount_factor <-
  1 / ((1 + discount_rate)^(forecast_months/12))
cat("\nDiscount Factor Used:\n")
print(discount_factor)
actual.revenue <-
  actual.revenue %>%mutate( ActualCLV_6Months =
                              ActualRevenue * discount_factor)
##------------------------------------------------------------
## 5. Merge Predicted and Actual CLV
##------------------------------------------------------------
validation.clv <-clv.data %>%
  select(CustomerID, CLV_6Months) %>%
  inner_join(actual.revenue, by="CustomerID")
cat("\nValidation Dataset\n")
cat("---------------------------------\n")
print(summary(validation.clv,10))

##------------------------------------------------------------
## 6. Validation Statistics
##------------------------------------------------------------
RMSE <-
  sqrt(mean((validation.clv$CLV_6Months -
               validation.clv$ActualCLV_6Months)^2))
MAE <-
  mean(abs(validation.clv$CLV_6Months -
             validation.clv$ActualCLV_6Months))
cat("\nCLV Validation Metrics\n")
cat("---------------------------------\n")
cat("RMSE:", RMSE,"\n")
cat("MAE:", MAE,"\n")
##------------------------------------------------------------
## 7. Decile Validation
##------------------------------------------------------------
validation.clv <-validation.clv %>%
  mutate(CLV_Decile = ntile(CLV_6Months,10))
decile.performance <-validation.clv %>%
  group_by(CLV_Decile) %>%
  summarise(MeanPredictedCLV = mean(CLV_6Months),
            MeanActualCLV =
              mean(ActualCLV_6Months), Customers=n(),.groups="drop")
cat("\nDecile Validation Results\n")
cat("---------------------------------\n")
print(decile.performance)
##------------------------------------------------------------
## 8. Save Validation Results
##------------------------------------------------------------
save(validation.clv, decile.performance,
     RMSE,MAE,file="Part11_CLV_Validation.RData")
cat("\nCLV Validation Completed Successfully.\n")
###############################################################
# PART 12
# ADVANCED CLV VALIDATION USING RANKING PERFORMANCE,
# CUSTOMER CAPTURE RATES AND SCATTER PLOTS
###############################################################

##------------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------

load("Part11_CLV_Validation.RData")

library(dplyr)
library(ggplot2)
library(scales)

cat("=========================================\n")
cat("PART 12: ADVANCED CLV VALIDATION\n")
cat("=========================================\n\n")


##------------------------------------------------------------
## 2. Rank Customers by Predicted and Actual CLV
##------------------------------------------------------------

rank.validation <- validation.clv %>%
  mutate(
    Predicted_Rank = rank(-CLV_6Months, ties.method = "average"),
    Actual_Rank = rank(-ActualCLV_6Months, ties.method = "average")
  )

cat("\nCUSTOMER RANKING EXAMPLE\n")
cat("---------------------------------\n")

print(head(rank.validation, 10))


##------------------------------------------------------------
## 3. Calculate Top 10% Customer Capture Rate
##------------------------------------------------------------

top10.cutoff <- quantile(
  rank.validation$CLV_6Months,
  0.90,
  na.rm = TRUE
)

actual.top10.cutoff <- quantile(
  rank.validation$ActualCLV_6Months,
  0.90,
  na.rm = TRUE
)

rank.validation <- rank.validation %>%
  mutate(
    Predicted_Top10 = ifelse(
      CLV_6Months >= top10.cutoff, 1, 0
    ),
    Actual_Top10 = ifelse(
      ActualCLV_6Months >= actual.top10.cutoff, 1, 0
    )
  )

top10.capture <- rank.validation %>%
  summarise(
    Predicted_Top10_Customers = sum(Predicted_Top10),
    Actual_Top10_Customers = sum(Actual_Top10),
    Correctly_Captured = sum(
      Predicted_Top10 == 1 & Actual_Top10 == 1
    ),
    Capture_Rate = ifelse(
      Actual_Top10_Customers == 0,
      NA_real_,
      Correctly_Captured / Actual_Top10_Customers * 100
    )
  )

cat("\nTOP 10% CUSTOMER CAPTURE RATE\n")
cat("---------------------------------\n")

print(top10.capture)


##------------------------------------------------------------
## 4. Calculate Top 20% Customer Capture Rate
##------------------------------------------------------------

top20.cutoff <- quantile(
  rank.validation$CLV_6Months,
  0.80,
  na.rm = TRUE
)

actual.top20.cutoff <- quantile(
  rank.validation$ActualCLV_6Months,
  0.80,
  na.rm = TRUE
)

rank.validation <- rank.validation %>%
  mutate(
    Predicted_Top20 = ifelse(
      CLV_6Months >= top20.cutoff, 1, 0
    ),
    Actual_Top20 = ifelse(
      ActualCLV_6Months >= actual.top20.cutoff, 1, 0
    )
  )

top20.capture <- rank.validation %>%
  summarise(
    Predicted_Top20_Customers = sum(Predicted_Top20),
    Actual_Top20_Customers = sum(Actual_Top20),
    Correctly_Captured = sum(
      Predicted_Top20 == 1 & Actual_Top20 == 1
    ),
    Capture_Rate = ifelse(
      Actual_Top20_Customers == 0,
      NA_real_,
      Correctly_Captured / Actual_Top20_Customers * 100
    )
  )

cat("\nTOP 20% CUSTOMER CAPTURE RATE\n")
cat("---------------------------------\n")

print(top20.capture)


##------------------------------------------------------------
## 5. Calculate Top 30% Customer Capture Rate
##------------------------------------------------------------

top30.cutoff <- quantile(
  rank.validation$CLV_6Months,
  0.70,
  na.rm = TRUE
)

actual.top30.cutoff <- quantile(
  rank.validation$ActualCLV_6Months,
  0.70,
  na.rm = TRUE
)

rank.validation <- rank.validation %>%
  mutate(
    Predicted_Top30 = ifelse(
      CLV_6Months >= top30.cutoff, 1, 0
    ),
    Actual_Top30 = ifelse(
      ActualCLV_6Months >= actual.top30.cutoff, 1, 0
    )
  )

top30.capture <- rank.validation %>%
  summarise(
    Predicted_Top30_Customers = sum(Predicted_Top30),
    Actual_Top30_Customers = sum(Actual_Top30),
    Correctly_Captured = sum(
      Predicted_Top30 == 1 & Actual_Top30 == 1
    ),
    Capture_Rate = ifelse(
      Actual_Top30_Customers == 0,
      NA_real_,
      Correctly_Captured / Actual_Top30_Customers * 100
    )
  )

cat("\nTOP 30% CUSTOMER CAPTURE RATE\n")
cat("---------------------------------\n")

print(top30.capture)


##------------------------------------------------------------
## 6. Create Validation Summary Table
##------------------------------------------------------------

validation.summary <- data.frame(
  Metric = c(
    "Top 10% Capture Rate",
    "Top 20% Capture Rate",
    "Top 30% Capture Rate"
  ),
  Value = c(
    top10.capture$Capture_Rate,
    top20.capture$Capture_Rate,
    top30.capture$Capture_Rate
  )
)

cat("\nADVANCED VALIDATION SUMMARY\n")
cat("---------------------------------\n")

print(validation.summary)


##------------------------------------------------------------
## 7. Scatter Plot: Predicted Rank vs Actual Rank
##------------------------------------------------------------

rank.plot <- ggplot(
  rank.validation,
  aes(x = Predicted_Rank, y = Actual_Rank)
) +
  geom_point(
    alpha = 0.6,
    size = 2
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    colour = "red",
    linewidth = 1
  ) +
  labs(
    title = "Predicted CLV Rank versus Actual CLV Rank",
    x = "Predicted CLV Rank",
    y = "Actual CLV Rank"
  ) +
  theme_minimal()

print(rank.plot)

##------------------------------------------------------------
## 8. Display Top 10 Customers by Predicted CLV
##------------------------------------------------------------

top.customers <- rank.validation %>%
  arrange(desc(CLV_6Months)) %>%
  select(
    CustomerID,
    CLV_6Months,
    ActualCLV_6Months,
    Predicted_Rank,
    Actual_Rank
  ) %>%
  slice_head(n = 10)

cat("\nTOP 10 CUSTOMERS BY PREDICTED CLV\n")
cat("---------------------------------\n")

print(top.customers)


##------------------------------------------------------------
## 9. Customer CLV Deciles and Quartiles
##------------------------------------------------------------

clv.data <- rank.validation %>%
  mutate(
    CLV_Decile = ntile(CLV_6Months, 10),
    CLV_Quartile = ntile(CLV_6Months, 4)
  )

cat("\nCUSTOMER CLV DECILES AND QUARTILES CREATED.\n")

##------------------------------------------------------------
## 10. Save Advanced CLV Validation Results
##------------------------------------------------------------

save(
  rank.validation,
  validation.summary,
  top10.capture,
  top20.capture,
  top30.capture,
  top.customers,
  clv.data,
  rank.plot,
  file = "Part12_Advanced_CLV_Validation.RData"
)

cat("\n=========================================\n")
cat("PART 12 COMPLETED SUCCESSFULLY\n")
cat("=========================================\n")

###############################################################
# PART 13
# CUSTOMER SEGMENTATION
###############################################################

##------------------------------------------------------------
## 1. Load Required Objects
##------------------------------------------------------------

load("Part11_CLV_Validation.RData")

library(dplyr)
library(ggplot2)
library(scales)

cat("=========================================\n")
cat("PART 13: CUSTOMER SEGMENTATION\n")
cat("=========================================\n\n")


##------------------------------------------------------------
## 2. Create Customer Segments
##------------------------------------------------------------

customer.segment <- validation.clv %>%
  mutate(
    Quartile = ntile(CLV_6Months, 4),
    Decile = ntile(CLV_6Months, 10),
    Segment = case_when(
      Decile == 10 ~ "Champions",
      Decile %in% c(8, 9) ~ "High Value",
      Decile %in% c(5, 6, 7) ~ "Medium Value",
      TRUE ~ "Low Value"
    )
  )

cat("Customer Segments Created.\n\n")


##------------------------------------------------------------
## 3. Segment Summary
##------------------------------------------------------------

segment.summary <- customer.segment %>%
  group_by(Segment) %>%
  summarise(
    Customers = n(),
    Average_CLV = mean(CLV_6Months, na.rm = TRUE),
    Median_CLV = median(CLV_6Months, na.rm = TRUE),
    Average_Actual_CLV = mean(ActualCLV_6Months, na.rm = TRUE),
    Average_Revenue = mean(ActualRevenue, na.rm = TRUE),
    Average_Transactions = mean(ActualTransactions, na.rm = TRUE),
    .groups = "drop"
  )

cat("CUSTOMER SEGMENT SUMMARY\n")
cat("-----------------------------------------\n")
print(segment.summary)


##------------------------------------------------------------
## 4. Arrange Customer Segments
##------------------------------------------------------------

segment.levels <- c(
  "Champions",
  "High Value",
  "Medium Value",
  "Low Value"
)

customer.segment <- customer.segment %>%
  mutate(
    Segment = factor(Segment, levels = segment.levels)
  )

segment.summary <- segment.summary %>%
  mutate(
    Segment = factor(Segment, levels = segment.levels)
  ) %>%
  arrange(Segment)

print(segment.summary)


##------------------------------------------------------------
## 5. Number of Customers per Segment
##------------------------------------------------------------

plot1 <- ggplot(
  customer.segment,
  aes(x = Segment, fill = Segment)
) +
  geom_bar() +
  labs(
    title = "Number of Customers per Segment",
    x = "Customer Segment",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(plot1)


##------------------------------------------------------------
## 6. Average Predicted CLV by Segment
##------------------------------------------------------------

plot2 <- ggplot(
  segment.summary,
  aes(x = Segment, y = Average_CLV, fill = Segment)
) +
  geom_col() +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Average Predicted CLV by Segment",
    x = "Customer Segment",
    y = "Average Predicted CLV (UGX)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(plot2)
##------------------------------------------------------------
## 7. Top 20 Customers Based on Predicted CLV
##------------------------------------------------------------

top.customers <- customer.segment %>%
  arrange(desc(CLV_6Months)) %>%
  slice_head(n = 20)

cat("\nTOP 20 CUSTOMERS\n")
cat("-----------------------------------------\n")
print(top.customers)


##------------------------------------------------------------
## 8. Percentage of Customers in Each Segment
##------------------------------------------------------------

segment.percent <- customer.segment %>%
  count(Segment) %>%
  mutate(
    Percentage = 100 * n / sum(n)
  )

cat("\nCUSTOMER SEGMENT PERCENTAGES\n")
cat("-----------------------------------------\n")
print(segment.percent)


##------------------------------------------------------------
## 9. Revenue Contribution by Segment
##------------------------------------------------------------

revenue.segment <- customer.segment %>%
  group_by(Segment) %>%
  summarise(
    Revenue = sum(ActualRevenue, na.rm = TRUE),
    .groups = "drop"
  )

plot3 <- ggplot(
  revenue.segment,
  aes(x = Segment, y = Revenue, fill = Segment)
) +
  geom_col() +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Revenue Contribution by Customer Segment",
    x = "Customer Segment",
    y = "Revenue (UGX)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(plot3)


##------------------------------------------------------------
## 10. Save Customer Segmentation Results and Plots
##------------------------------------------------------------

save(
  customer.segment,
  segment.summary,
  segment.percent,
  top.customers,
  revenue.segment,
  plot1,
  plot2,
  plot3,
  file = "Part13_Customer_Segmentation.RData"
)

cat("\n=========================================\n")
cat("PART 13 COMPLETED SUCCESSFULLY\n")
cat("All segmentation results saved.\n")
cat("=========================================\n")

##############################################################
## PART 14
# MODEL DIAGNOSTICS AND GOODNESS-OF-FIT (ERROR ANALYSIS)
##############################################################
###-----------------------------------------------------------
## 1. Load Objects
##------------------------------------------------------------
load("Part13_Customer_Segmentation.RData")
load("Part11_CLV_Validation.RData")
library(dplyr)
library(ggplot2)
library(scales)
cat("=========================================\n")
cat("PART 14: MODEL DIAGNOSTICS\n")
cat("=========================================\n\n")
##------------------------------------------------------------
## 2. Create Residuals
##------------------------------------------------------------
diagnostics <-validation.clv %>%
  mutate(Residual = ActualCLV_6Months - CLV_6Months,
         Absolute_Error = abs(Residual), Squared_Error = Residual^2,
         Percentage_Error =ifelse(ActualCLV_6Months==0, 
                                  NA, Residual/ActualCLV_6Months*100))
cat("Residuals calculated.\n\n")
##------------------------------------------------------------
## 3. Calculate Accuracy Measures
##------------------------------------------------------------
MAE <-mean(diagnostics$Absolute_Error,na.rm=TRUE)
RMSE <-sqrt(mean(diagnostics$Squared_Error,na.rm=TRUE))
MAPE <-mean(abs(diagnostics$Percentage_Error), na.rm=TRUE)
Bias <-mean(diagnostics$Residual, na.rm=TRUE)
ME <- mean(diagnostics$Residual,na.rm = TRUE)
MPE <- mean(diagnostics$Percentage_Error,na.rm = TRUE)
cat("=================================\n")
cat("MODEL ACCURACY\n")
cat("=================================\n")
cat("MAE :", round(MAE,2),"\n")
cat("RMSE:", round(RMSE,2),"\n")
cat("MAPE:", round(MAPE,2),"%\n")
cat("Bias:", round(Bias,2),"\n\n")
cat("ME :", round(ME,2),"\n")
cat("MPE:", round(MPE,2),"\n")
##------------------------------------------------------------
## 3. Diagnostic Summary Table
##------------------------------------------------------------
diagnostic.summary <-data.frame(
  Metric=c("MAE", "RMSE", "MAPE", "ME", "MPE", "Bias"), 
  Value=c(MAE, RMSE, MAPE, ME, MPE, Bias))
cat("\nDiagnostic Summary\n")
cat("---------------------------------\n")
print(diagnostic.summary)

##------------------------------------------------------------
## 4. Distribution of Residuals
##------------------------------------------------------------
ggplot(diagnostics,
       aes(x = Residual)) +
  geom_histogram(bins = 30,
                 fill = "steelblue",
                 colour = "black") +
  geom_vline(xintercept = 0,
             colour = "red",linewidth = 1
  ) +scale_x_continuous(
    labels = comma) +
  labs(title = "Distribution of CLV Residuals",
       x = "Residual (Actual CLV - Predicted CLV)",
       y = "Number of Customers"
  ) +theme_minimal()
##------------------------------------------------------------
## 5. Save Results
##------------------------------------------------------------
save(
  diagnostics,
  diagnostic.summary,
  file = "Part14_Model_Diagnostics.RData"
)
cat("\n=========================================\n")
cat("PART 14 COMPLETED SUCCESSFULLY\n")
cat("=========================================\n")
#############################################################

###############################################################
## PART 15: FINAL RESULTS
###############################################################

##------------------------------------------------------------
## 1. Load Objects
##------------------------------------------------------------

load("Part14_Model_Diagnostics.RData")
load("Part13_Customer_Segmentation.RData")
load("Part11_CLV_Validation.RData")

library(dplyr)
library(ggplot2)
library(scales)

cat("=========================================\n")
cat("PART 15: FINAL RESULTS\n")
cat("=========================================\n\n")


##------------------------------------------------------------
## 2. Overall CLV Statistics
##------------------------------------------------------------

overall.summary <- validation.clv %>%
  summarise(
    Customers = n(),
    Minimum_CLV = min(CLV_6Months),
    Maximum_CLV = max(CLV_6Months),
    Mean_CLV = mean(CLV_6Months),
    Median_CLV = median(CLV_6Months),
    SD_CLV = sd(CLV_6Months)
  )

cat("Overall CLV Summary\n")
print(overall.summary)


##------------------------------------------------------------
## 3. Validation Statistics
##------------------------------------------------------------

validation.results <- data.frame(
  Measure = diagnostic.summary$Metric,
  Value = diagnostic.summary$Value
)

cat("\nValidation Results\n")
print(validation.results)


##------------------------------------------------------------
## 4. Segment Performance
##------------------------------------------------------------

segment.performance <- customer.segment %>%
  group_by(Segment) %>%
  summarise(
    Customers = n(),
    AveragePredictedCLV = mean(CLV_6Months),
    AverageActualCLV = mean(ActualCLV_6Months),
    Revenue = sum(ActualRevenue)
  )

cat("\nSegment Performance\n")
print(segment.performance)

##------------------------------------------------------------
## 5. Actual vs Predicted by Segment
##------------------------------------------------------------

segment.compare <- customer.segment %>%
  group_by(Segment) %>%
  summarise(
    Predicted = mean(CLV_6Months),
    Actual = mean(ActualCLV_6Months)
  )

print(segment.compare)


##-----------------------------------------------------------

cat("\n=========================================\n")
cat("PART 15 COMPLETED SUCCESSFULLY\n")
cat("=========================================\n")