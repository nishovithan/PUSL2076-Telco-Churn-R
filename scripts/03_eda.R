library(tidyverse)
library(corrplot)

dir.create("outputs", showWarnings = FALSE)   # outputs folder illana create pannum
df <- readRDS("data/clean.rds")

p1 <- ggplot(df, aes(churn, fill = churn)) + geom_bar() +
  labs(title = "Customer Churn Distribution", x = "Churn", y = "Customers")
ggsave("outputs/01_churn_distribution.png", p1, width = 7, height = 5)

p2 <- ggplot(df, aes(contract, fill = churn)) + geom_bar(position = "fill") +
  labs(title = "Churn Rate by Contract Type", y = "Proportion")
ggsave("outputs/02_contract_churn.png", p2, width = 7, height = 5)

p3 <- ggplot(df, aes(churn, monthly_charges, fill = churn)) + geom_boxplot() +
  labs(title = "Monthly Charges by Churn", y = "Monthly Charges")
ggsave("outputs/03_monthly_charges.png", p3, width = 7, height = 5)

p4 <- ggplot(df, aes(tenure, fill = churn)) + geom_histogram(bins = 30, alpha = 0.7) +
  labs(title = "Tenure Distribution by Churn", y = "Customers")
ggsave("outputs/04_tenure.png", p4, width = 7, height = 5)

p5 <- ggplot(df, aes(internet_service, fill = churn)) + geom_bar(position = "fill") +
  labs(title = "Churn Rate by Internet Service", y = "Proportion")
ggsave("outputs/05_internet_churn.png", p5, width = 7, height = 5)

p6 <- ggplot(df, aes(payment_method, fill = churn)) + geom_bar(position = "fill") +
  coord_flip() + labs(title = "Churn Rate by Payment Method", y = "Proportion")
ggsave("outputs/06_payment_churn.png", p6, width = 8, height = 5)

p7 <- ggplot(df, aes(tenure_group, fill = churn)) + geom_bar(position = "fill") +
  labs(title = "Churn Rate by Tenure Group", y = "Proportion")
ggsave("outputs/07_tenure_group.png", p7, width = 7, height = 5)

nums <- df |> select(tenure, monthly_charges, total_charges, avg_monthly_spend, num_services)
png("outputs/08_correlation.png", width = 700, height = 600)
corrplot(cor(nums), method = "color", addCoef.col = "black")
dev.off()

# Churn rate numbers (report-ku)
df |> group_by(contract) |> summarise(churn_rate = round(mean(churn == "Yes") * 100, 1))
df |> group_by(internet_service) |> summarise(churn_rate = round(mean(churn == "Yes") * 100, 1))
df |> group_by(tenure_group) |> summarise(churn_rate = round(mean(churn == "Yes") * 100, 1))