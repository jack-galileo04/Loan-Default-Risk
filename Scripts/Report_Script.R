## ----setup, include=FALSE------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = FALSE)

library(tidyverse)
library(tidymodels)
library(flextable)
library(plotly)
library(readxl)
library(here)
library(gridExtra)
library(ISLR2)
library(themis)

thm <- theme(
          legend.text = element_text(size = 14),
          axis.text = element_text(size = 11),       # tick labels
          axis.title = element_text(size = 14)       # axis labels
              )
cpal = c("#f28e2b", "#4e79a7")
cpal2 = c("#f28e2b", "#4e79a7", "turquoise")

variable_key <- read_excel(here("Data", "VariableKey.xlsx"))
loan_data_all <- read.csv(here("Data", "Loans.csv"))


## ----fig.cap ="Figure 1: Loan Data Variable Descriptions", message=FALSE, warning = FALSE--------------------------------
variable_key |> 
  select(Variable, Description) |> 
  flextable() |> 
  theme_booktabs() |> 
  set_caption(caption = "Figure 1: Loan Data Variable Descriptions") |> 
  border_inner_v(border = fp_border_default(color = "black")) |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ----message=FALSE, warning = FALSE--------------------------------------------------------------------------------------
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


## ----Reasonability Checks, cache = TRUE, message=FALSE, warning = FALSE--------------------------------------------------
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


## ----message=FALSE, warning = FALSE, fig.width = 11----------------------------------------------------------------------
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
  set_caption(caption = "Figure 2.1.1: Summary Statistics") |> 
  theme_booktabs() |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()

 loan_data_transformed <- loan_data_clean |> 
   mutate(log_HomePrice = log(HomePrice),
          log_TotalInterest = log(TotalInterest)) |> 
  select(-HomePrice, -TotalInterest)


## ----cach = TRUE, warning = FALSE, warning = FALSE-----------------------------------------------------------------------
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


## ----message=FALSE, warning = FALSE, fig.height = 3----------------------------------------------------------------------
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


## ----fig.width=10, fig.height = 6, message=FALSE, warning = FALSE--------------------------------------------------------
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
grid.arrange(plot_Loan, plot_HomePrice, plot_DebtIncome, plot_TotalInterest, top = "Figure 2.1.4: Continuous Histogram Distributions")


## ----fig.width=10, fig.height = 6, message=FALSE, warning = FALSE--------------------------------------------------------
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
grid.arrange(p1,p2,p3, layout_matrix = rbind(c(1,3),c(2,3)), top = "Figure 2.1.5: TotalLateFee Histogram Distributions")


## ----Default Rate vs Categorical Variables, fig.width=10, fig.height = 6, message=FALSE, warning = FALSE-----------------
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


## ----Bivariate Histograms, fig.width=10, fig.height = 6, message=FALSE, warning = FALSE----------------------------------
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


## ----fig.width=10, fig.height = 5, message=FALSE, warning = FALSE--------------------------------------------------------
p1<- loan_data_clean |> 
  filter(TotalLateFee < 1) |> 
  ggplot(aes(TotalLateFee, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "Overall TotalLateFee",
       x = "Log TotalLateFee < 1", y = "Density")
p2<- loan_data_clean |> 
  filter(TotalLateFee > 1) |> 
  ggplot(aes(TotalLateFee, fill = LoanStatus)) +
  geom_histogram(aes(y = after_stat(density))) +
  facet_wrap(~LoanStatus) +
  scale_fill_manual(
    values = cpal,
    labels = c("Defaulted", "Not Defaulted")) +
  labs(title = "TotalLateFee Greater Than 1",
       x = "Log TotalLateFee > 1", y = "Density") +
    theme(legend.position = "none")
grid.arrange(p1,p2, top = "Figure 2.2.5: TotalLateFee Distributions by Default Status")



## ----message=FALSE, warning = FALSE--------------------------------------------------------------------------------------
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




## ----Model Set Up, cache = TRUE, message = FALSE, warning = FALSE--------------------------------------------------------
# Data used for modelling with transformations
data_full <- loan_data_clean |> 
  mutate(log_HomePrice = log(HomePrice),
         log_TotalInterest = log(TotalInterest)) |> 
  mutate(Home = case_when(
    Home == "MORTGAGE" ~ 1,
    Home == "RENT" ~ 2,
    Home == "OWN" ~ 3)
  ) |> 
  select(-HomePrice, -TotalInterest) |> 
  mutate(Grade = factor(Grade))

# Data Splitting using 80/20 splits.
set.seed(10)
data_split <- initial_split(data_full, strata = LoanStatus, prop = 0.8)
data_train <- training(data_split)
data_test <- testing(data_split)
data_val <- validation_split(data_train, prop = 0.8)

# Recipes for the 3 models
predictors <- "Delinquency + Term + PublicRecord + TotalLateFee"

rec1 <- recipe(LoanStatus ~ Delinquency + Term + PublicRecord + TotalLateFee, data = data_train) |> 
  step_normalize(all_numeric_predictors())
rec2 <- recipe(LoanStatus ~ Delinquency + Term + PublicRecord + TotalLateFee + Home, data = data_train) |> 
  step_normalize(all_numeric_predictors())
rec3 <- recipe(LoanStatus ~ ., data = data_train) |> 
  step_normalize(all_numeric_predictors())

# Metric selection
metrics_tune <- metric_set(roc_auc, precision, recall, f_meas)
metrics_final <- metric_set(roc_auc, precision, recall, accuracy)


## ----K Tuning, cache = TRUE, message = FALSE, warning = FALSE------------------------------------------------------------
# Setting up k tuning.
knn_tune <- nearest_neighbor(mode = "classification", neighbors = tune(), weight_func = "rectangular") |> set_engine("kknn")

# 3 workflows, tuning k for each model.
wfs_tune <- workflow_set(
  preproc = list(model1 = rec1, model2 = rec2, model3 = rec3),
  models = list(knn_tune)
)

# The k
k_grid <- tibble(neighbors = c(2,4,6,8))



grid_ctrl <- control_grid(
                          save_pred = TRUE,
                          parallel_over = "everything",
                          save_workflow = TRUE
                        )

grid_res_tuned <- wfs_tune |> workflow_map(seed = 123,
  fn = "tune_grid",
  resamples = data_val, 
  grid = k_grid,
  metrics = metrics_tune,
  control = grid_ctrl
)
ktune_results <- grid_res_tuned |> collect_metrics() |> 
  select(-n, -std_err, -.estimator, -model, -preproc) |> 
  arrange(.metric) |> 
  mutate(wflow_id = case_when(
    str_detect(wflow_id, "model1") ~ "Model 1",
    str_detect(wflow_id, "model2") ~ "Model 2",
    str_detect(wflow_id, "model3") ~ "Model 3",
    T ~ wflow_id)) |> 
  mutate(.config = case_when(
    str_detect(.config, "1") ~ 2,
    str_detect(.config, "2") ~ 4,
    str_detect(.config, "3") ~ 6,
    str_detect(.config, "4") ~ 8)) |> 
  rename(Model = wflow_id, neighbors = .config, Metric = .metric, Estimate = mean)


## ----Tuning Plots, fig.height=8, fig.width=10, message = FALSE, warning = FALSE------------------------------------------
p1<- ktune_results |> # 2 Higher f measure
  filter(Model == "Model 1") |> 
  ggplot(aes(neighbors, y = Estimate)) +
  geom_point(size = 3) +
  facet_wrap(~Metric, scale = "free") +
  labs(title = "Model 1")
p2<- ktune_results |> # 2 High Recall, Higher Precision
  filter(Model == "Model 2") |> 
  ggplot(aes(neighbors, y = Estimate)) +
  geom_point(size = 3) +
  facet_wrap(~Metric, scale = "free") +
  labs(title = "Model 2")
p3<- ktune_results |> # 2 High Recall, High Precision, Higher roc_auc
  filter(Model == "Model 3") |> 
  ggplot(aes(neighbors, y = Estimate)) +
  geom_point(size = 3) +
  facet_wrap(~Metric, scale = "free") +
  labs(title = "Model 3")
plotk <- grid.arrange(p1,p2,p3, top = "Figure 3.2.1: K Tuning, Metric Analysis")

ggsave(paste0(predictors, " Tuning.png"), plot = plotk, path = here("Outputs/Tuning"), width = 6, height = 10)

neighbors = c(2,2,2)


## ----cache = TRUE, message = FALSE, warning = FALSE----------------------------------------------------------------------
# Creating validation split object that uses original train test data, with test as "validation"
all_data <- bind_rows(data_train, data_test)
train_id <- seq_len(nrow(data_train))
split <- make_splits(list(analysis = train_id, assessment =(nrow(data_train) + 1):nrow(all_data)),
                          data = data_full)
traintest_resamples <- manual_rset(splits = list(split), ids = "original_split")


## ----Class Inbalance Sampling, cache = TRUE, warning = FALSE-------------------------------------------------------------
# Resampling recipes, with 1:1 over and under sampling ratios
rec1_over  <- rec1  |> step_upsample(LoanStatus, over_ratio = 0.5)  
rec1_under <- rec1  |> step_downsample(LoanStatus, under_ratio = 3)

rec2_over  <- rec2  |> step_upsample(LoanStatus, over_ratio = 0.5)
rec2_under <- rec2  |> step_downsample(LoanStatus, under_ratio = 2)

rec3_over  <- rec3  |> step_upsample(LoanStatus, over_ratio = 0.5)
rec3_under <- rec3  |> step_downsample(LoanStatus, under_ratio = 3)

knn1 <- nearest_neighbor(mode = "classification", neighbors = neighbors[1], weight_func = "rectangular") |> set_engine("kknn")
knn2 <- nearest_neighbor(mode = "classification", neighbors = neighbors[2], weight_func = "rectangular") |> set_engine("kknn")
knn3 <- nearest_neighbor(mode = "classification", neighbors = neighbors[3], weight_func = "rectangular") |> set_engine("kknn")

# Building workflows
preproc_resample <- list(
  model1  = rec1,  model1_over  = rec1_over,  model1_under  = rec1_under,
  model2  = rec2,  model2_over  = rec2_over,  model2_under  = rec2_under,
  model3  = rec3,  model3_over  = rec3_over,  model3_under  = rec3_under
)
models_resample <- list(
  model1 = knn1,
  model1_over = knn1,
  model1_under = knn1,
  model2 = knn2,
  model2_over = knn2,
  model2_under = knn2,
  model3 = knn3,
  model3_over = knn3,
  model3_under = knn3
)

wfs_resample <- workflow_set(
  preproc = preproc_resample,
  models = models_resample,
  cross = FALSE
)

# Running workflows over entire train test data split as requested.
grid_res_resample <- wfs_resample |> workflow_map(seed = 123,
  fn = "fit_resamples",
  resamples = traintest_resamples, 
  metrics = metrics_final,
  control = grid_ctrl
)

# Collecting test data
test_res <- grid_res_resample |> 
  collect_metrics() |> 
  select(wflow_id, .metric, mean) |> 
  mutate(data = "Test")

# Creates a training validation split, where validation = train data, in order to compare train metrics.
trainval_split <- traintest_resamples
trainval_split$splits[[1]] <- make_splits(list(analysis = 1:nrow(data_train), assessment = 1:nrow(data_train)), data_train)

# Running workflows over new train validation sets to get train metrics.
grid_res_train <- wfs_resample |> workflow_map(seed = 123,
  resamples = trainval_split,  
  metrics = metrics_final, 
  control = grid_ctrl
)

# Collecting train data
train_res <- grid_res_train |> 
  collect_metrics() |> 
  select(wflow_id, .metric, mean) |> 
  mutate(data = "Train")

# Combining Train and Validation Data
trainval_comparison_df <- rbind(test_res, train_res) |> 
  arrange(wflow_id, .metric) |> 
  pivot_wider(names_from = data, values_from = mean) |> 
  select(-Test, Test) |> 
  mutate(wflow_id = case_when(
    str_detect(wflow_id, "_over_") ~ str_c("Over ", str_extract(wflow_id, "model\\d+")),
    str_detect(wflow_id, "_under_") ~ str_c("Under ", str_extract(wflow_id, "model\\d+")),
    TRUE ~ str_replace_all(wflow_id, "_", " ") |>  str_to_title()
  )) |> 
  mutate(wflow_id = case_when(
    str_detect(wflow_id, "Model1 ") ~ "Model1",
    str_detect(wflow_id, "Model2 ") ~ "Model2",
    str_detect(wflow_id, "Model3 ") ~ "Model3",
    T ~ wflow_id
  )) |> 
  mutate(wflow_id = str_to_title(wflow_id)) |> 
  rename(Model = wflow_id, Metric = .metric)


## ----warning = FALSE, fig.width = 10, fig.height = 6---------------------------------------------------------------------
# Plots
resample_comparison_plot <- trainval_comparison_df |> 
  pivot_longer(cols = c("Train", "Test"),
               names_to = "Data",
               values_to = "Estimate") |> 
  mutate(Data = factor(Data, levels = c("Train","Test"))) |> 
  ggplot(aes(Metric, Estimate, fill = Data)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = cpal) +
  facet_wrap(~Model) +
  labs(title = "Figure 3.3.1: Metric Assessment Across Model Structures and Train, Test Data")
ggsave(paste0(predictors,"1 to 1 Resample Comparison Plot .png"), plot = resample_comparison_plot, path = here("Outputs"), width = 10, height = 10)
resample_comparison_plot

# Model 3 overits and performs poorly.
# Model 1 tends to overfit less than model 2 and performs slightly better metric wise across all.
# Model 1 overitting is of little concern.


## ----warning = FALSE, fig.height = 6, fig.width = 10---------------------------------------------------------------------
model1_comparison_plot <- trainval_comparison_df |> 
  filter(str_detect(Model, "Model1")) |> 
  ggplot(aes(Metric, Test, fill = Model)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = cpal2) +
  labs(title = "Figure 3.3.2: Model 1 Test Performance Across Sampling Methods")
ggsave(paste0(predictors,"1 to 1 Model1 Resample Comparison Plot.png"), plot = model1_comparison_plot, path = here("Outputs"), width = 8, height = 10)
model1_comparison_plot
# Over sampling appears slightly better than under sampling


## ----Final Model Metrics, warning = FALSE, fig.height = 5----------------------------------------------------------------
trainval_comparison_df |> 
  filter(str_detect(Model, "Under Model1")) |> 
  select(-Model) |> 
  flextable() |> 
  align(align = "center", part = "all") |> 
  set_caption(caption = "Figure 3.3.3: Fit Metrics For Train vs Test") |> 
  theme_booktabs() |> 
  colformat_double(big.mark = ",", digits = 3, na_str = "N/A") |> 
  autofit()


## ------------------------------------------------------------------------------------------------------------------------
knitr::purl("u7318001")

