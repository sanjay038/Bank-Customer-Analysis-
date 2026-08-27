options(repos = c(CRAN = "https://cloud.r-project.org"))

install.packages(c(
  "tidyverse",
  "lubridate",
  "readr",
  "ggplot2",
  "dplyr",
  "cluster"
))

library(tidyverse)
library(lubridate)
library(readr)
library(ggplot2)
library(dplyr)
library(cluster)

set.seed(123)

num_customers <- 500
num_months <- 12

customer_ids <- paste0("C", sprintf("%04d", 1:num_customers))

dates <- seq(
  from = as.Date("2025-01-01"),
  to = as.Date("2025-12-01"),
  by = "month"
)

bank_data <- expand.grid(
  Customer_ID = customer_ids,
  Date = dates
)

customer_age <- sample(18:70, num_customers, replace = TRUE)

customer_gender <- sample(
  c("Male", "Female"),
  num_customers,
  replace = TRUE
)

customer_account_type <- sample(
  c("Savings", "Current", "Salary"),
  num_customers,
  replace = TRUE,
  prob = c(0.50, 0.25, 0.25)
)

customer_income <- round(
  rnorm(num_customers, mean = 60000, sd = 20000)
)

customer_income[customer_income < 15000] <- 15000

customer_credit_score <- round(
  rnorm(num_customers, mean = 700, sd = 70)
)

customer_credit_score[customer_credit_score < 300] <- 300
customer_credit_score[customer_credit_score > 850] <- 850

customer_tenure <- sample(
  1:15,
  num_customers,
  replace = TRUE
)

bank_data$Age <- customer_age[
  match(bank_data$Customer_ID, customer_ids)
]

bank_data$Gender <- customer_gender[
  match(bank_data$Customer_ID, customer_ids)
]

bank_data$Account_Type <- customer_account_type[
  match(bank_data$Customer_ID, customer_ids)
]

bank_data$Annual_Income <- customer_income[
  match(bank_data$Customer_ID, customer_ids)
]

bank_data$Credit_Score <- customer_credit_score[
  match(bank_data$Customer_ID, customer_ids)
]

bank_data$Tenure_Years <- customer_tenure[
  match(bank_data$Customer_ID, customer_ids)
]

bank_data$Account_Balance <- round(
  bank_data$Annual_Income * runif(
    nrow(bank_data),
    0.05,
    0.50
  ) +
    rnorm(nrow(bank_data), 0, 5000)
)

bank_data$Account_Balance[
  bank_data$Account_Balance < 500
] <- 500

bank_data$Transactions <- round(
  10 +
    bank_data$Annual_Income / 10000 +
    bank_data$Credit_Score / 100 +
    rnorm(nrow(bank_data), 0, 5)
)

bank_data$Transactions[
  bank_data$Transactions < 1
] <- 1

bank_data$Monthly_Spending <- round(
  bank_data$Annual_Income / 12 *
    runif(nrow(bank_data), 0.15, 0.45) +
    rnorm(nrow(bank_data), 0, 500)
)

bank_data$Monthly_Spending[
  bank_data$Monthly_Spending < 100
] <- 100

bank_data$Loan_Amount <- round(
  ifelse(
    bank_data$Credit_Score > 600,
    bank_data$Annual_Income * runif(
      nrow(bank_data),
      0.2,
      1.5
    ),
    bank_data$Annual_Income * runif(
      nrow(bank_data),
      0.1,
      0.5
    )
  )
)

bank_data$Loan_Amount[
  bank_data$Loan_Amount < 0
] <- 0

bank_data <- bank_data %>%
  mutate(
    Year = year(Date),
    Month = month(Date),
    Month_Name = month(Date, label = TRUE)
  )

large_transaction_idx <- which(
  bank_data$Customer_ID == "C0010" &
    bank_data$Date >= as.Date("2025-06-01") &
    bank_data$Date <= as.Date("2025-06-30")
)

bank_data$Transactions[large_transaction_idx] <-
  bank_data$Transactions[large_transaction_idx] * 5

bank_data$Monthly_Spending[large_transaction_idx] <-
  bank_data$Monthly_Spending[large_transaction_idx] * 4

high_balance_idx <- which(
  bank_data$Customer_ID == "C0020" &
    bank_data$Date >= as.Date("2025-08-01") &
    bank_data$Date <= as.Date("2025-08-31")
)

bank_data$Account_Balance[high_balance_idx] <-
  bank_data$Account_Balance[high_balance_idx] * 6

high_spending_idx <- which(
  bank_data$Customer_ID == "C0030" &
    bank_data$Date >= as.Date("2025-10-01") &
    bank_data$Date <= as.Date("2025-10-31")
)

bank_data$Monthly_Spending[high_spending_idx] <-
  bank_data$Monthly_Spending[high_spending_idx] * 5

write.csv(
  bank_data,
  "bank_customer_data.csv",
  row.names = FALSE
)

bank_data <- read.csv(
  "bank_customer_data.csv"
)

bank_data <- bank_data %>%
  drop_na() %>%
  distinct()

bank_data$Date <- as.Date(bank_data$Date)

bank_data <- bank_data %>%
  mutate(
    Year = year(Date),
    Month = month(Date),
    Month_Name = month(Date, label = TRUE),
    Age_Group = case_when(
      Age < 25 ~ "18-24",
      Age < 35 ~ "25-34",
      Age < 45 ~ "35-44",
      Age < 55 ~ "45-54",
      TRUE ~ "55+"
    )
  )

customer_summary <- bank_data %>%
  group_by(Customer_ID) %>%
  summarise(
    Age = first(Age),
    Gender = first(Gender),
    Account_Type = first(Account_Type),
    Annual_Income = first(Annual_Income),
    Credit_Score = first(Credit_Score),
    Tenure_Years = first(Tenure_Years),
    Average_Balance = mean(Account_Balance),
    Maximum_Balance = max(Account_Balance),
    Average_Transactions = mean(Transactions),
    Total_Transactions = sum(Transactions),
    Average_Spending = mean(Monthly_Spending),
    Total_Spending = sum(Monthly_Spending),
    Average_Loan = mean(Loan_Amount)
  ) %>%
  arrange(desc(Total_Spending))

print(head(customer_summary, 10))

account_analysis <- bank_data %>%
  group_by(Account_Type) %>%
  summarise(
    Number_of_Customers = n_distinct(Customer_ID),
    Average_Balance = mean(Account_Balance),
    Average_Spending = mean(Monthly_Spending),
    Average_Transactions = mean(Transactions)
  )

print(account_analysis)

monthly_activity <- bank_data %>%
  group_by(Month_Name) %>%
  summarise(
    Total_Transactions = sum(Transactions),
    Total_Spending = sum(Monthly_Spending),
    Average_Balance = mean(Account_Balance)
  )

ggplot(
  monthly_activity,
  aes(
    x = Month_Name,
    y = Total_Transactions,
    group = 1
  )
) +
  geom_line(linewidth = 1, color = "blue") +
  geom_point(size = 3, color = "red") +
  labs(
    title = "Monthly Banking Transactions",
    x = "Month",
    y = "Total Transactions"
  ) +
  theme_minimal()

ggplot(
  monthly_activity,
  aes(
    x = Month_Name,
    y = Total_Spending,
    group = 1
  )
) +
  geom_line(linewidth = 1, color = "darkgreen") +
  geom_point(size = 3, color = "orange") +
  labs(
    title = "Monthly Customer Spending",
    x = "Month",
    y = "Total Spending"
  ) +
  theme_minimal()

ggplot(
  bank_data,
  aes(
    x = Account_Type,
    y = Account_Balance,
    fill = Account_Type
  )
) +
  geom_boxplot() +
  labs(
    title = "Account Balance by Account Type",
    x = "Account Type",
    y = "Account Balance"
  ) +
  theme_minimal()

ggplot(
  bank_data,
  aes(
    x = Annual_Income,
    y = Account_Balance
  )
) +
  geom_point(
    alpha = 0.4,
    color = "purple"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "red"
  ) +
  labs(
    title = "Annual Income vs Account Balance",
    x = "Annual Income",
    y = "Account Balance"
  ) +
  theme_minimal()

ggplot(
  bank_data,
  aes(
    x = Credit_Score,
    y = Loan_Amount
  )
) +
  geom_point(
    alpha = 0.4,
    color = "darkblue"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "red"
  ) +
  labs(
    title = "Credit Score vs Loan Amount",
    x = "Credit Score",
    y = "Loan Amount"
  ) +
  theme_minimal()

age_analysis <- bank_data %>%
  group_by(Age_Group) %>%
  summarise(
    Average_Balance = mean(Account_Balance),
    Average_Spending = mean(Monthly_Spending),
    Average_Transactions = mean(Transactions)
  )

print(age_analysis)

ggplot(
  age_analysis,
  aes(
    x = Age_Group,
    y = Average_Spending,
    fill = Age_Group
  )
) +
  geom_col() +
  labs(
    title = "Average Spending by Age Group",
    x = "Age Group",
    y = "Average Monthly Spending"
  ) +
  theme_minimal()

Q1_transactions <- quantile(
  bank_data$Transactions,
  0.25
)

Q3_transactions <- quantile(
  bank_data$Transactions,
  0.75
)

IQR_transactions <- Q3_transactions -
  Q1_transactions

upper_transaction_limit <-
  Q3_transactions +
  1.5 * IQR_transactions

lower_transaction_limit <-
  Q1_transactions -
  1.5 * IQR_transactions

Q1_spending <- quantile(
  bank_data$Monthly_Spending,
  0.25
)

Q3_spending <- quantile(
  bank_data$Monthly_Spending,
  0.75
)

IQR_spending <- Q3_spending -
  Q1_spending

upper_spending_limit <-
  Q3_spending +
  1.5 * IQR_spending

lower_spending_limit <-
  Q1_spending -
  1.5 * IQR_spending

Q1_balance <- quantile(
  bank_data$Account_Balance,
  0.25
)

Q3_balance <- quantile(
  bank_data$Account_Balance,
  0.75
)

IQR_balance <- Q3_balance -
  Q1_balance

upper_balance_limit <-
  Q3_balance +
  1.5 * IQR_balance

lower_balance_limit <-
  Q1_balance -
  1.5 * IQR_balance

bank_data <- bank_data %>%
  mutate(
    Anomaly = ifelse(
      Transactions < lower_transaction_limit |
        Transactions > upper_transaction_limit |
        Monthly_Spending < lower_spending_limit |
        Monthly_Spending > upper_spending_limit |
        Account_Balance < lower_balance_limit |
        Account_Balance > upper_balance_limit,
      "Unusual",
      "Normal"
    )
  )

unusual_customers <- bank_data %>%
  filter(Anomaly == "Unusual") %>%
  arrange(desc(Monthly_Spending))

print(head(unusual_customers, 20))

ggplot(
  bank_data,
  aes(
    x = Date,
    y = Monthly_Spending,
    color = Anomaly
  )
) +
  geom_point(alpha = 0.5) +
  geom_hline(
    yintercept = upper_spending_limit,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Banking Spending Anomaly Detection",
    x = "Date",
    y = "Monthly Spending",
    color = "Status"
  ) +
  theme_minimal()

anomaly_customers <- bank_data %>%
  filter(Anomaly == "Unusual") %>%
  group_by(Customer_ID) %>%
  summarise(
    Unusual_Months = n(),
    Average_Abnormal_Spending = mean(Monthly_Spending),
    Maximum_Abnormal_Spending = max(Monthly_Spending),
    Maximum_Transactions = max(Transactions),
    Maximum_Balance = max(Account_Balance)
  ) %>%
  arrange(desc(Unusual_Months))

print(head(anomaly_customers, 10))

write.csv(
  anomaly_customers,
  "bank_anomaly_report.csv",
  row.names = FALSE
)

write.csv(
  unusual_customers,
  "unusual_banking_activity.csv",
  row.names = FALSE
)

cluster_data <- customer_summary %>%
  select(
    Average_Balance,
    Average_Transactions,
    Average_Spending,
    Average_Loan,
    Credit_Score,
    Annual_Income
  )

cluster_data_scaled <- scale(cluster_data)

set.seed(123)

kmeans_result <- kmeans(
  cluster_data_scaled,
  centers = 3,
  nstart = 25
)

customer_summary$Cluster <-
  kmeans_result$cluster

cluster_summary <- customer_summary %>%
  group_by(Cluster) %>%
  summarise(
    Customers = n(),
    Average_Income = mean(Annual_Income),
    Average_Balance = mean(Average_Balance),
    Average_Spending = mean(Average_Spending),
    Average_Credit_Score = mean(Credit_Score),
    Average_Loan = mean(Average_Loan)
  )

print(cluster_summary)

ggplot(
  customer_summary,
  aes(
    x = Average_Spending,
    y = Average_Balance,
    color = factor(Cluster)
  )
) +
  geom_point(
    size = 4,
    alpha = 0.8
  ) +
  labs(
    title = "Bank Customer Segmentation",
    x = "Average Monthly Spending",
    y = "Average Account Balance",
    color = "Customer Cluster"
  ) +
  theme_minimal()

ggplot(
  customer_summary,
  aes(
    x = Annual_Income,
    y = Average_Spending,
    color = factor(Cluster)
  )
) +
  geom_point(
    size = 4,
    alpha = 0.7
  ) +
  labs(
    title = "Customer Income vs Spending by Cluster",
    x = "Annual Income",
    y = "Average Monthly Spending",
    color = "Cluster"
  ) +
  theme_minimal()

write.csv(
  customer_summary,
  "bank_customer_cluster_report.csv",
  row.names = FALSE
)

write.csv(
  cluster_summary,
  "bank_cluster_summary.csv",
  row.names = FALSE
)

cat("Script execution completed successfully!\n")
