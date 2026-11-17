library(tidyverse)
library(tidymodels)
gtd<-read_csv('https://raw.githubusercontent.com/Neilblund/APAN/refs/heads/main/gtd_2020.csv')
codebook<-read_csv("https://raw.githubusercontent.com/Neilblund/APAN/refs/heads/main/included_gtd.csv")
gtd$attack_dummy<-factor(gtd$any_attacks)

# Pre-processing -----
# selecting a limited subset of predictors
gtd_select<-gtd|>
  select(starts_with('wdi'), starts_with('v2x'), 
         attack_dummy, number_attacks_last_year
  )|>
  drop_na()

# train/test split
set.seed(999)
data_split <- initial_split(gtd_select, prop = 0.80)
train_data<-training(data_split)
test_data<-testing(data_split)

gtd_process <- recipe(attack_dummy ~ ., data = train_data) |>
  step_dummy(all_nominal_predictors()) |>        # Convert factors to dummy vars
  step_log(wdi_gdp_pcap, wdi_total_pop)|>        # logarithmic transform of gdp and population
  step_normalize(all_numeric_predictors())|>     # mean center and scale all numeric preds
  step_zv(all_predictors())                      # Remove zero-variance predictors
  


# Using an elastic net logistic model ------------------------------------------

# use a glmnet model with penalty/mixture values to be set by fine tuning
logit_classifier <- logistic_reg(
  penalty = tune(), # lambda
  mixture = tune()  # alpha (0 = Ridge, 1 = Lasso)
) |>
  set_engine("glmnet") |>
  set_mode("classification")

# Combine the processing steps and the model into a single workflow
logit_wf <- workflow() |>
  add_recipe(gtd_process) |>
  add_model(logit_classifier)


## Tuning parameters -----------
logit_grid <- grid_regular(
  penalty(range = c(-4,.4)), # Tests log10(-4) to log10(0)
  mixture(range=c(0, 1)),   # Tests values from 0 (Ridge) to 1 (Lasso)
  levels = 5
)



set.seed(999)
# 5-fold data split of the training data only for model tuning
cv_folds <- vfold_cv(train_data, v = 5)
tune_res <- tune_grid(
  logit_wf,
  resamples = cv_folds,
  grid = logit_grid,
  metrics = metric_set(accuracy, roc_auc, mn_log_loss)
)

# select the best parameters from fine-tuning based on accuracy
best_logit_params <- select_best(tune_res, metric = "accuracy")

# finalize the workflow by including the best_params for alpha and lambda
final_logit_wf <- finalize_workflow(logit_wf, best_logit_params)

## fit the model -----
final_logit_fit <- last_fit(final_logit_wf, split = data_split)



# get predictions and make a confusion matrix

cmat_logit<-collect_predictions(final_logit_fit) |> 
  conf_mat(truth = attack_dummy, estimate = .pred_class)
cmat_logit
# get multiple stats automatically:
summary(cmat_logit)

# using the workflow on a new data point:
completed_workflow<-extract_workflow(final_fit)
preds <- predict(completed_workflow, 
                 new_data = gtd_select[1,])
preds

# Using a random forests model -----

rf_classifier <- rand_forest(
  mtry = tune(),    # Number of predictors sampled at each split
  min_n = tune(),   # Minimum node size
  trees = 500
) |>
  set_engine("ranger") |>
  set_mode("classification")

# creating the workflow using the same pre-processing steps
rf_wf <- workflow() |>
  add_recipe(gtd_process) |>
  add_model(rf_classifier)


## Tuning parameters -------------
set.seed(999)
tune_res <- tune_grid(
  rf_wf,
  resamples = cv_folds,
  grid = 10,                                     # Automatically tests 10 parameter combinations
  metrics = metric_set(accuracy, roc_auc)
)

best_rf_params <- select_best(tune_res, metric = "accuracy")

final_rf_workflow <- finalize_workflow(rf_wf, best_rf_params)

## fit the model -----
# last_fit() fits on the full training set and evaluates once on the test set
final_rf_fit <- last_fit(final_rf_workflow , split = data_split)

# View test set performance metrics
collect_metrics(final_rf_fit)

# View test set predictions
cmat_rf<-collect_predictions(final_rf_fit) |> 
  conf_mat(truth = attack_dummy, estimate = .pred_class)


cmat_rf
summary(cmat_rf)

# compare performance with the logit model:
summary(cmat_logit)

# ROC curve: 
# y-axis: sensitivity (True positive rate): % of positive predictions that are
# correct
# x-axis: 1-specificity (False positive rate): % of negative cases that are
# incorrectly predicted as positive
# the line indicates model performance at different thresholds for true/false
# positive rates. A perfect model would fill the entire upper-left corner. A 
# model that simply guessed would just follow the diagonal line.
roc_data<-roc_curve(collect_predictions(final_rf_fit) , 
                    truth = attack_dummy,
                    event_level = "second", # second value in attack dummy is the "positive" case
                    .pred_yes)
autoplot(roc_data)
