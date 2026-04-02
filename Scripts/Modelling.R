## ----setup, include=FALSE------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)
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

variable_key <- read_excel(here("Data", "VariableKey.xlsx"))
loan_data_all <- read.csv(here("Data", "Loans.csv"))
colnames(loan_data_all)


## ------------------------------------------------------------------------------------------------------------------------
data_full <- loan_data_clean |> 
  mutate(log_HomePrice = log(HomePrice),
         log_TotalLateFee = log1p(TotalLateFee),
         log_TotalInterest = log(TotalInterest),
         log_DebtIncome = log(DebtIncome)) |> 
  mutate(Home = case_when(
    Home == "MORTGAGE" ~ 1,
    Home == "RENT" ~ 2,
    Home == "OWN" ~ 3)
  ) |> 
  select(-HomePrice, -TotalLateFee, -TotalInterest, -DebtIncome)


## ----Tuning K For Each Model, warning = FALSE----------------------------------------------------------------------------
# Data Splitting
set.seed(10)
data_split <- initial_split(data_full, strata = LoanStatus, prop = 0.8)
data_train <- training(data_split)
data_test <- testing(data_split)
data_val <- validation_split(data_train, prop = 0.8)


predictors <- "Grade + Delinquency + Term + PublicRecord + log_TotalLateFee"
rec1 <- recipe(LoanStatus ~ Grade + Delinquency + Term + PublicRecord + log_TotalLateFee, data = data_full) |> 
  step_normalize(all_numeric_predictors())
rec2 <- recipe(LoanStatus ~ Grade + Delinquency + Term + PublicRecord + log_TotalLateFee + Home, data = data_full) |> 
  step_normalize(all_numeric_predictors())
rec3 <- recipe(LoanStatus ~ ., data = data_full) |> 
  step_normalize(all_numeric_predictors())

# Tuning for K set up
knn2_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")
knn4_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 4, weight_func = "rectangular")
knn6_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 6, weight_func = "rectangular")
knn8_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 8, weight_func = "rectangular")

# Set of workflows for tuning each model for best k.
model_selection_wfs <-  workflow_set(
                                  preproc = list(model1 = rec1,
                                                 model2 = rec2,
                                                 model3 = rec3
                                                 ), 
                                  models = list(KNN2 = knn2_spec,
                                                KNN4 = knn4_spec,
                                                KNN6 = knn6_spec,
                                                KNN8 = knn8_spec)
                                )
# Prep Model
grid_ctrl <- control_grid(
                          save_pred = TRUE,   # stores validation fold predictions for all models
                          parallel_over = "everything",   # run models at the same time
                          save_workflow = TRUE      # discards fitted models to save memory space
                        )

# Fit Model
set.seed(789)
grid_results <- model_selection_wfs |> 
  workflow_map(
    seed = 23, 
    resamples = data_val,
    control = grid_ctrl,
    metrics = metric_set(sens, ppv, f_meas, roc_auc)
  )

 k_tune_results <- grid_results |>  collect_metrics() |> select(-.estimator) |> arrange(.metric) |> 
  select(-n,-model,-preproc,-.config) |> 
  separate(wflow_id, sep = "_", into = c("model", "neighbors")) |> 
  mutate(neighbors = str_extract(neighbors, ".$"))

p1<- k_tune_results |> # 4
  arrange(.metric) |> 
  filter(model == "model1") |> 
  ggplot(aes(neighbors, y = mean)) +
  geom_point(size = 3) +
  facet_wrap(~.metric, scale = "free") +
  labs(title = "Model 1")
p2<- k_tune_results |> # 2
  arrange(.metric) |> 
  filter(model == "model2") |> 
  ggplot(aes(neighbors, y = mean)) +
  geom_point(size = 3) +
  facet_wrap(~.metric, scale = "free") +
  labs(title = "Model 2")
p3<- k_tune_results |> # 2
  arrange(.metric) |> 
  filter(model == "model3") |> 
  ggplot(aes(neighbors, y = mean)) +
  geom_point(size = 3) +
  facet_wrap(~.metric, scale = "free") +
  labs(title = "Model 3")
plotk <- grid.arrange(p1,p2,p3)

ggsave(paste0(predictors, ".png"), plot = plotk, path = here("Outputs"), width = 6, height = 10)

# For model1: k=2, model2: k=2, model3: k=2


## ------------------------------------------------------------------------------------------------------------------------
mod1_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")
mod2_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")
mod3_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")



## ----Sub Sampling--------------------------------------------------------------------------------------------------------
mod1_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")
mod2_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")
mod3_spec <- nearest_neighbor(mode = "classification", engine = "kknn",
                             neighbors = 2, weight_func = "rectangular")

up_rec1 <- recipe(LoanStatus ~ Grade + Delinquency + Term + PublicRecord + log_TotalLateFee, data = data_full) |> 
  step_upsample(LoanStatus, over_ratio = 0.5) |> 
  step_normalize(all_numeric_predictors())
down_rec1 <- recipe(LoanStatus ~  Grade + Delinquency + Term + PublicRecord + log_TotalLateFee, data = data_full) |> 
  step_downsample(LoanStatus, under_ratio = 2) |> 
  step_normalize(all_numeric_predictors())

up_rec2 <- recipe(LoanStatus ~ Grade + Delinquency + Term + PublicRecord + log_TotalLateFee + Home, data = data_full) |> 
  step_upsample(LoanStatus, over_ratio = 0.5) |> 
  step_normalize(all_numeric_predictors())
down_rec2 <- recipe(LoanStatus ~ Grade + Delinquency + Term + PublicRecord + log_TotalLateFee + Home, data = data_full) |> 
  step_downsample(LoanStatus, under_ratio = 2) |> 
  step_normalize(all_numeric_predictors())

up_rec3 <- recipe(LoanStatus ~ ., data = data_full) |> 
  step_upsample(LoanStatus, over_ratio = 0.5) |> 
  step_normalize(all_numeric_predictors())
down_rec3 <- recipe(LoanStatus ~ ., data = data_full) |> 
  step_downsample(LoanStatus, under_ratio = 2) |> 
  step_normalize(all_numeric_predictors())

# verify class distribution of oversampled data
up_rec1 |>  
  prep() |>  bake(new_data = NULL) |>   
  count(LoanStatus) |>  mutate(freq = n / sum(n))
# verify class distribution of undersampled data
down_rec1 |>  prep() |>  bake(new_data = NULL) |> 
  count(LoanStatus) |>  mutate(freq = n / sum(n))

# list multiple model workflows
mod1_subsampling_wfs <-  workflow_set(
                                  preproc = list(normal1 = rec1,
                                                 upsample1 = up_rec1,
                                                 downsample1 = down_rec1
                                                 ), 
                                  models = list(KNN1 = mod1_spec)
                                )
mod2_subsampling_wfs <-  workflow_set(
                                  preproc = list(normal2 = rec2,
                                                 upsample2 = up_rec2,
                                                 downsample2 = down_rec2
                                                 ), 
                                  models = list(KNN1 = mod2_spec)
                                )
mod3_subsampling_wfs <-  workflow_set(
                                  preproc = list(normal3 = rec3,
                                                 upsample3 = up_rec3,
                                                 downsample3 = down_rec3
                                                 ), 
                                  models = list(KNN1 = mod3_spec)
                                )

# Prep Model
grid_ctrl <- control_grid(
                          save_pred = TRUE,
                          parallel_over = "everything",
                          save_workflow = FALSE
                        )

# Fit Model
set.seed(321)
grid_results1 <- mod1_subsampling_wfs |> 
  workflow_map(
    seed = 23, 
    resamples = data_val,
    control = grid_ctrl,
    metrics = metric_set(sens, ppv, f_meas, roc_auc)
  )
grid_results2 <- mod2_subsampling_wfs |> 
  workflow_map(
    seed = 23, 
    resamples = data_val,
    control = grid_ctrl,
    metrics = metric_set(sens, ppv, f_meas, roc_auc)
  )
grid_results3 <- mod3_subsampling_wfs |> 
  workflow_map(
    seed = 23, 
    resamples = data_val,
    control = grid_ctrl,
    metrics = metric_set(sens, precision, f_meas, roc_auc)
  )

k_tune_results1 <- grid_results1 |>  collect_metrics() |> select(-.estimator) |> arrange(.metric) |> 
  select(-n,-model,-preproc,-.config) |> 
  separate(wflow_id, sep = "_", into = c("model", "neighbors")) |> 
  mutate(neighbors = str_extract(neighbors, ".$"))
k_tune_results2 <- grid_results2 |>  collect_metrics() |> select(-.estimator) |> arrange(.metric) |> 
  select(-n,-model,-preproc,-.config) |> 
  separate(wflow_id, sep = "_", into = c("model", "neighbors")) |> 
  mutate(neighbors = str_extract(neighbors, ".$"))
k_tune_results3 <- grid_results3 |>  collect_metrics() |> select(-.estimator) |> arrange(.metric) |> 
  select(-n,-model,-preproc,-.config) |> 
  separate(wflow_id, sep = "_", into = c("model", "neighbors")) |> 
  mutate(neighbors = str_extract(neighbors, ".$"))

plotsample <- rbind(
  k_tune_results1 |> 
  filter(str_detect(model, "downsample")),
  k_tune_results2 |> 
  filter(str_detect(model, "downsample")),
  k_tune_results3 |> 
  filter(str_detect(model, "downsample"))
  ) |> 
  ggplot(aes(.metric, mean, fill = model)) +
  geom_col(position = "dodge") +
  scale_y_continuous(breaks = seq(0,1,by=0.05))

ggsave(paste0(predictors, "_Resamples.png"), plot = plotsample, path = here("Outputs"), width = 6, height = 10)

down1gradedeltermpubloglate <- c("fmeas" = 0.17613528, "prec" = 0.09767148, "roc_auc" = 0.50311794, "sens" = 0.89565217)
down1gradedeltermpubloglatedebt <- c("fmeas" = 0.15082956, "prec" = 0.09706045, "roc_auc" = 0.49912300, "sens" = 0.33816425)
down1delpubdebtlate <- c("fmeas" = 0.16229713, "prec" = 0.10342084, "roc_auc" = 0.51341478, "sens" = 0.37681159)

