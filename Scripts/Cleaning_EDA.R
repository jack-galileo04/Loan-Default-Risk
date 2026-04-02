## ----setup, include=FALSE------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = FALSE)
library(tidyverse)
library(tidymodels)
library(flextable)
library(plotly)
library(readxl)
library(here)
library(gridExtra)

thm <- theme(
          legend.text = element_text(size = 14),
          axis.text = element_text(size = 11),       # tick labels
          axis.title = element_text(size = 14)       # axis labels
              )
cpal = c("#f28e2b", "#4e79a7")

variable_key <- read_excel(here("Data", "VariableKey.xlsx"))
loan_data_all <- read.csv(here("Data", "Loans.csv"))


## ----fig.cap ="Figure 1: Loan Data Variable Descriptions", message=FALSE-------------------------------------------------
variable_key |> 
  select(Variable, Description) |> 
  flextable() |> 
  theme_booktabs() |> 
  set_caption(caption = "Figure 1: Loan Data Variable Descriptions") |> 
  border_inner_v(border = fp_border_default(color = "black")) |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ----message=FALSE-------------------------------------------------------------------------------------------------------
df_nas <- loan_data_all |> 
  filter(if_any(everything(), is.na))

data.frame(
  Variable = names(colSums(is.na(df_nas))),
  Count = as.integer(colSums(is.na(df_nas)))
) |> 
  filter(Count != 0) |> 
  rbind(c("Missing Rows", nrow(df_nas))) |> 
  mutate("Proportion %" = as.integer(Count)/nrow(loan_data_all)*100) |> 
  flextable() |> 
  theme_booktabs() |> 
  set_caption(caption = "Figure 1.2: Missing Values in Each Variable") |> 
  border_inner_v(border = fp_border_default(color = "black")) |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ----Reasonability Checks, cache = TRUE, message=FALSE-------------------------------------------------------------------
# Found Negative Home Prices and NAs
# summary(loan_data_all)

# Negative Home Prices, 21 values out of 67000. Clearly an input error. Analyse Patterns
# loan_data_all |> 
#  filter(HomePrice < 0) |> 
#  nrow()/67015 

# NA's: Loan (12), Term (17), TotalInterest (11), out of 67000. Analyse Patterns
# loan_data_all |> 
#   filter(if_any(everything(), is.na)) |> 
#   nrow()/67015 

# 15 duplicates, same IDs.
# loan_data_all[duplicated(loan_data_all), ] 

# Clean data set, removing NA, duplicate and incorrect rows. Removing ID column.
loan_data_clean <- loan_data_all |> 
   drop_na() |> 
   distinct() |> 
   filter(HomePrice>=0) |> 
   mutate(LoanStatus = factor(LoanStatus, levels = c("default", "no_default")),
          Grade = factor(Grade)) |> 
   select(-ID)


## ----message=FALSE-------------------------------------------------------------------------------------------------------
loan_data_clean |> 
  select(-c(Home, LoanStatus, Grade)) |> 
  summarise_all(.funs = list("Mean" = mean,
                        "Median" = median,
                        "Standard Deviation" = sd,
                        "Minimum" = min,
                        "Maximum" = max)) |> 
  pivot_longer(cols = everything()) |> 
  separate(name, into = c("Variable", "Type"), sep = "_") |> 
  pivot_wider(names_from = Type) |>
  # Making Table
  flextable() |> 
  align(align = "center", part = "all") |> 
  set_caption(caption = "Figure 2.1.1: Spread and Central Tendencies of Numeric Predictors by Loan Status") |> 
  theme_booktabs() |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()

 loan_data_transformed <- loan_data_clean |> 
   mutate(log_HomePrice = log(HomePrice),
          log_TotalInterest = log(TotalInterest)) |> 
  select(-HomePrice, -TotalInterest)


## ----cach = TRUE---------------------------------------------------------------------------------------------------------
loan_data_clean |> # Positive class inbalance
  mutate(LoanStatus = case_when(
    LoanStatus == "default" ~ "Default",
    T ~ "No Default"
  )) |> 
  group_by(LoanStatus) |> summarise(n = n(), Percentage = n()/nrow(loan_data_all)) |> 
  mutate(Percentage = paste0(round(Percentage*100, 3), "%")) |> 
  flextable() |> 
  align(align = "center", part = "all") |> 
  set_caption(caption = "Figure 2.1.2: Loan Status Proportions") |> 
  theme_booktabs() |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ----message=FALSE-------------------------------------------------------------------------------------------------------
plot_Grade <- loan_data_clean |> 
  count(Grade) |> 
  ggplot(aes(Grade, n)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Grade Bar Plot",
       x = "Credit Rating",
       y = "Count")
plot_Home <- loan_data_clean |> 
  count(Home) |> 
  ggplot(aes(reorder(Home,-n), n)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Home Bar Plot",
       x = "Home Tenure",
       y = "Count")
plot_Term <- loan_data_clean |> 
  count(Term) |> 
  ggplot(aes(Term, n)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Term Bar Plot",
        x = "Term Length (Half Years)",
        y = "Count")
grid.arrange(plot_Home, plot_Term, plot_Grade, layout_matrix = rbind(c(1,3), c(2,3)), top = "Figure 2.1.3: Discrete Bar Plot Distributions")


## ----message=FALSE-------------------------------------------------------------------------------------------------------
loan_data_clean |> 
  group_by(PublicRecord) |> 
  summarise(Count = n(),
            Proportion = n()/nrow(loan_data_clean)) |> 
  flextable() |> 
  align(align = "center", part = "all") |> 
  set_caption(caption = "Figure 2.1.4: Loan Status Proportions") |> 
  theme_booktabs() |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ----message=FALSE-------------------------------------------------------------------------------------------------------
loan_data_clean |> 
  group_by(Delinquency) |> 
  summarise(Count = n(),
            Proportion = n()/nrow(loan_data_clean)) |> 
  flextable() |> 
  align(align = "center", part = "all") |> 
  set_caption(caption = "Figure 2.1.5: Loan Status Proportions") |> 
  theme_booktabs() |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ----fig.width=10, fig.height = 7, message=FALSE-------------------------------------------------------------------------
plot_Loan <- loan_data_clean |> # Histogram of Loan
  ggplot(aes(Loan)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 2000, fill = "#4e79a7") +
  scale_x_continuous(breaks = seq(0,40000,5000)) +
  labs(title = "Loan Distribution",
       x = "Loan Amount (000s FLD)", y = "Density")
plot_HomePrice <- loan_data_clean |> # Histograms of Home Price by Loan Status
  mutate(log_HomePrice = log(HomePrice)) |> 
  ggplot(aes(log_HomePrice)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
  labs(title = "Log HomePrice Distribution",
       x = "Log Home Price", y = "Density")
plot_DebtIncome <- loan_data_clean |> # Histogram of Loan
  ggplot(aes(DebtIncome)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
  scale_x_continuous(breaks = seq(0,40,5)) +
  labs(title = "DebtIncome Distribution",
       x = "Debt to Income Ratio", y = "Density")
plot_TotalInterest <- loan_data_clean |> # Histograms of Home Price by Loan Status
  mutate(log_TotalInterest = log(TotalInterest)) |> 
  ggplot(aes(log_TotalInterest)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
  labs(title = "Log TotalInterest Distribution",
       x = "Log Total Interest Paid", y = "Density")
# plot_TotalLateFee <- loan_data_clean |> # Histogram of Loan
#  ggplot(aes(TotalLateFee)) +
#  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
#  scale_x_continuous() +
#  labs(title = "DebtIncome Distribution",
#       x = "Debt to Income Ratio", y = "Density")
grid.arrange(plot_Loan, plot_HomePrice, plot_DebtIncome, plot_TotalInterest, top = "Figure 2.1.6: Continuous Histogram Distributions")


## ----fig.width=10, fig.height = 7, message=FALSE-------------------------------------------------------------------------
p1 <- loan_data_clean |> 
  filter(TotalLateFee < 1) |> 
  ggplot(aes(TotalLateFee)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
  labs(title = "TotalLateFee Less than 1",
       x = "Total Late Fees Paid (000s FLD)", y = "Density")
p2 <- loan_data_clean |> 
  filter(TotalLateFee > 1) |> 
  ggplot(aes(TotalLateFee)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
  labs(title = "TotalLateFee Greater than 1",
       x = "Total Late Fees Paid (000s FLD)", y = "Density")
p3 <- loan_data_clean |> 
  ggplot(aes(TotalLateFee)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#4e79a7") +
  labs(title = "TotalLateFee Overall",
       x = "Total Late Fees Paid (000s FLD)", y = "Density")
grid.arrange(p1,p2,p3, layout_matrix = rbind(c(1,3),c(2,3)), top = "Figure 2.1.7: TotalLateFee Histogram Distributions")


## ----Default Rate vs Categorical Variables, fig.width=10, fig.height = 7, message=FALSE----------------------------------
p1 <-loan_data_clean |> 
  group_by(Home) |> 
  summarise(default_rate = mean(LoanStatus == "default")) |> 
  ggplot(aes(reorder(Home,-default_rate), default_rate)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Home Bar Chart",
       x = "Home Tenure",
       y = "Default Rate")

p2 <-loan_data_clean |> 
  group_by(Delinquency) |> 
  summarise(default_rate = mean(LoanStatus == "default")) |> 
  ggplot(aes(Delinquency, default_rate)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Delinquency Bar Chart",
       x = "Number of Prior Delinquencies",
       y = "Default Rate")


p3 <-loan_data_clean |> 
  group_by(PublicRecord) |> 
  summarise(default_rate = mean(LoanStatus == "default")) |> 
  ggplot(aes(PublicRecord, default_rate)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "PublicRecord Bar Chart",
       x = "Number of Prior Public Records",
       y = "Default Rate")

p4 <- loan_data_clean |> 
  group_by(Grade) |> 
  summarise(default_rate = mean(LoanStatus == "default")) |> 
  ggplot(aes(Grade, default_rate)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Grade Bar Chart",
       x = "Credit Rating",
       y = "Default Rate")

p5 <-loan_data_clean |> 
  group_by(Term) |> 
  summarise(default_rate = mean(LoanStatus == "default")) |> 
  ggplot(aes(reorder(Term,-default_rate), default_rate)) +
  geom_col(fill = "#4e79a7") +
  labs(title = "Term Bar Chart",
       x = "Term Length (Half Years)",
       y = "Default Rate")

grid.arrange(p1,p2,p3,p4,p5, layout_matrix = rbind(c(1,4), c(2,4), c(3,5)), top = "Figure 2.2.2: Default Rates Across Categories")


## ----Bivariate Histograms, fig.width=10, fig.height = 7, message=FALSE---------------------------------------------------
p1 <- loan_data_clean |> # Histograms of Loan by Loan Status
  ggplot(aes(Loan, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 3000) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "Loan Amount Histograms by Default Status",
       x = "Loan Amount (000s FLD)", y = "Density") +
  theme(legend.position = "bottom")

p2 <- loan_data_clean |> # Histograms of Home Price by Loan Status
  mutate(log_HomePrice = log(HomePrice)) |> 
  ggplot(aes(log_HomePrice, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "Log HomePrice",
       x = "Log Home Price", y = "Density") +
  theme(legend.position = "none")

p3 <- loan_data_clean |> # Histograms of Home Price by Loan Status
  ggplot(aes(DebtIncome, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "DebtIncome",
       x = "Debt to Income Ratio", y = "Density") +
  theme(legend.position = "none")

p4 <- loan_data_clean |> # Histograms of Home Price by Loan Status
  mutate(log_TotalInterest = log(TotalInterest)) |> 
  ggplot(aes(log_TotalInterest, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "Log TotalInterest",
       x = "Log Interest Paid", y = "Density") +
  theme(legend.position = "none")

grid.arrange(p1,p2,p3,p4, top = "Figure 2.2.4: Continuous Variable Distributions by Default Status")


## ----fig.width=10, fig.height = 7, message=FALSE-------------------------------------------------------------------------
p1<- loan_data_clean |> 
  ggplot(aes(Delinquency, n, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density)), position = "dodge") +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  scale_x_continuous(breaks = 0:8) +
  labs(title = "Overall Delinquencies",
       x = "Prior Delinquencies", y = "Density") +
  theme(legend.position = "none")
p2<- loan_data_clean |> 
  filter(Delinquency > 1) |> 
  ggplot(aes(Delinquency, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density)), position = "dodge") +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  scale_x_continuous(breaks = 0:8) +
  labs(title = "More Than 1 Delinquency",
       x = "Prior Delinquencies", y = "Density") +
  theme(legend.position = "none")
p2<- loan_data_clean |> # Histograms of Home Price by Loan Status
  ggplot(aes(PublicRecord, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density)), position = "dodge") +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "Overall Public Records",
       x = "Public Records", y = "Density")
p3<- loan_data_clean |> # Histograms of Home Price by Loan Status
  filter(PublicRecord > 1) |> 
  ggplot(aes(PublicRecord, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density)), position = "dodge") +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  scale_x_continuous(breaks = 0:4) +
  labs(title = "More Than 1 Public Record",
       x = "Public Records", y = "Density") +
  theme(legend.position = "none")
grid.arrange(p1,p2,p3,p4, top = "Figure 2.2.5: Delinquency Distributions by Default Status")

loan_data_clean |> 
  filter(TotalLateFee < 1) |> 
  mutate(log_TotalLateFee = log1p(TotalLateFee)) |> 
  ggplot(aes(LoanStatus, TotalLateFee, fill = LoanStatus)) +
  geom_boxplot()
loan_data_clean |> 
  filter(TotalLateFee > 1) |> 
  mutate(log_TotalLateFee = log1p(TotalLateFee)) |> 
  ggplot(aes(LoanStatus, TotalLateFee, fill = LoanStatus)) +
  geom_boxplot()


## ----fig.width=10, fig.height = 7, message=FALSE-------------------------------------------------------------------------
p1<- loan_data_clean |> 
  filter(TotalLateFee < 1) |> 
  mutate(loglate = log1p(TotalLateFee)) |> 
  ggplot(aes(loglate, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "Overall TotalLateFee",
       x = "Log TotalLateFee < 1", y = "Density")
p2<- loan_data_clean |> 
  filter(TotalLateFee > 1) |> 
    mutate(loglate = log1p(TotalLateFee)) |> 
  ggplot(aes(loglate, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "TotalLateFee Greater Than 1",
       x = "Log TotalLateFee > 1", y = "Density") +
    theme(legend.position = "none")
grid.arrange(p1,p2, top = "Figure 2.2.6: TotalLateFee Distributions by Default Status")



## ----message=FALSE-------------------------------------------------------------------------------------------------------
# Wilcox test loop
df_numeric <- loan_data_transformed |> select(-Home,-LoanStatus, -Grade)

wilcox_pval <- numeric(8)
for(i in 1:length(loan_data_transformed |> select(-Home,-LoanStatus, -Grade))){
 res <- wilcox.test(df_numeric[[i]] ~ loan_data_transformed$LoanStatus)
 wilcox_pval[i] <- res$p.value
}

# t-test loop
t_pval <- numeric(8)
for(i in 1:length(loan_data_transformed |> select(-Home,-LoanStatus, -Grade))){
res <- t.test(df_numeric[[i]] ~ loan_data_transformed$LoanStatus)
t_pval[i] <- res$p.value
}

as.data.frame(t_pval, row.names = names(df_numeric)) |> 
cbind(as.data.frame(wilcox_pval, row.names = names(df_numeric))) |> 
  rownames_to_column(var = "Numeric Variable") |> 
  rename("t-test p Value" = t_pval, "Wilcox Test p Value" = wilcox_pval) |> 
    flextable() |> 
  theme_booktabs() |> 
  set_caption(caption = "Figure 2.6.1: Wilcox and t Test Results") |> 
  border_inner_v(border = fp_border_default(color = "black")) |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()



