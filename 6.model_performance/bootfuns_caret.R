library(dplyr)
library(caret)
library(yardstick)
library(performance)
library(bayestestR)


working_directory
## ---- Prediction uncertainities ----

bootMeasures_metrics_caret <- function(df, model, threshold = 0.5, positive_class = "Yes", outcome_vars = "outcome"){
  x_df <- df
  y <- df[, outcome_vars, drop=TRUE]
  y_test <- ifelse(y == positive_class, 1, 0) 
  
  preds <- predict(model, x_df, type = "probs") ## type = raw
  #preds$pred <- factor(apply(preds, 1, function(x)colnames(preds)[which.max(x)]), levels=levels(y))
  preds$pred <- factor(
    ifelse(preds[, positive_class] >= threshold,
           positive_class,
           setdiff(levels(y), positive_class)),
    levels = levels(y)
  )
  
  preds$obs <- y
  
  metrics <- caret::confusionMatrix(data=preds$pred, reference=preds$obs, positive = positive_class
                                    , mode = "sens_spec" #"sens_spec", "prec_recall", "everything"
                                    )
  
  roc_auc <- performance::performance_roc(x= y_test, predictions = preds[ , positive_class])
  
  pr_auc_df <- data.frame(
    truth = factor(y, levels = c(setdiff(levels(y), positive_class), positive_class))
    , pred_positive = preds[, positive_class]
    , predicted = preds$pred
  )
  
  #output is a df with 3 columns .metric, .estimator, .estimate
  pr_auc <- yardstick::pr_auc(pr_auc_df
    , truth
    , pred_positive
    , estimator = "binary"
    , event_level = "second"
  )$.estimate
  
  #yardstick::get_metrics(c("class", "prob"))
  f2_meas <- yardstick::f_meas(pr_auc_df
                                , truth
                                , predicted
                                , beta = 2
                                , estimator = "binary"
                                , event_level = "second"
                              )$.estimate
  
  aa <- metrics[["overall"]][["Accuracy"]]
  ba <- (metrics[["byClass"]][["Sensitivity"]] + metrics[["byClass"]][["Specificity"]])/2
  #ba <- metrics[["byClass"]][["Balanced Accuracy"]]
  ss <- metrics[["byClass"]][["Sensitivity"]]
  sp <- metrics[["byClass"]][["Specificity"]]
  ppv <- metrics[["byClass"]][["Pos Pred Value"]]
  npv <- metrics[["byClass"]][["Neg Pred Value"]]
  recall <- metrics[["byClass"]][["Recall"]]
  precision <- metrics[["byClass"]][["Precision"]]
  f1_score <- metrics[["byClass"]][["F1"]]
  auc <- bayestestR::area_under_curve(x= roc_auc[["Specificity"]], y= roc_auc[["Sensitivity"]])
  
  scores_df <- data.frame(accuracy = aa
                          , balanced_accuracy = ba
                          , sensitivity = ss
                          , recall = recall
                          , precision = precision
                          , ppv = ppv
                          , specificity = sp
                          , npv = npv
                          , F1_Score = f1_score
                          , F2_Score = f2_meas
                          , auc = auc
                          , pr_auc = pr_auc
                          )
  return(scores_df)

}

bootMeasures_roc_caret <- function(df, model, positive_class = "Yes", outcome_vars = "outcome"){
  x_df <- df
  y <- df[, outcome_vars, drop=TRUE]
  y_test <- ifelse(y == positive_class, 1, 0) 
  
  preds <- predict(model, x_df, type = "probs") ## type = raw
  
  roc_auc <- performance::performance_roc(x= y_test, predictions = preds[ , positive_class])
  auc <- bayestestR::area_under_curve(x= roc_auc[["Specificity"]], y= roc_auc[["Sensitivity"]])
  
  roc_df <- data.frame(x = roc_auc[["Specificity"]], y = roc_auc[["Sensitivity"]])
  roc_df$auc <- auc
  roc_df$number <- 1:nrow(roc_df)
  
  return(roc_df)
  
}


bootMeasures_pr_caret <- function(df, model, positive_class = "Yes", outcome_vars = "outcome"){
  x_df <- df
  y <- df[, outcome_vars, drop=TRUE]
  
  preds <- predict(model, x_df, type = "probs") ## type = raw
  
  pr_auc_df <- data.frame(
    truth = factor(y, levels = c(setdiff(levels(y), positive_class), positive_class))
    , pred_positive = preds[, positive_class]
  )
  
  #output is a df with 3 columns .metric, .estimator, .estimate
  pr_auc <- yardstick::pr_auc(pr_auc_df
                              , truth
                              , pred_positive
                              , estimator = "binary"
                              , event_level = "second"
  )$.estimate
  
  #output is a df with 3 columns .threshold, recall, and precision.
  pr_auc_curve_df <- yardstick::pr_curve(pr_auc_df
                              , truth
                              , pred_positive
                              , estimator = "binary"
                              , event_level = "second"
                              )
  
  pr_auc_curve_df$pr_auc <- pr_auc
  pr_auc_curve_df$number <- 1:nrow(pr_auc_curve_df)
  
  return(pr_auc_curve_df)
  
}


bootEstimates_metrics_caret <- 
  function(df, model, nreps = 50, threshold = 0.5, positive_class = "Yes", outcome_vars = "outcome", seed = 100) {
  ### Set seed for reproducibility
  set.seed(seed)
  resamples <- caret::createResample(1:nrow(df), times = nreps, list = TRUE)
  est <- lapply(resamples, function(x){
    bootMeasures_metrics_caret(df[x, ], model, threshold, positive_class, outcome_vars)
  })
  
  out <- do.call("rbind", est)
  out <- sapply(out, function(x){quantile(x, c(0.025, 0.5, 0.975), na.rm = TRUE)})
  out <- t(out)
  colnames(out) <- c("lower", "estimate", "upper")
  out <- as.data.frame(out)
  out$scores <- rownames(out)
  return(out)
}

bootEstimates_roc_caret <- function(df, model, nreps = 50, positive_class = "Yes", outcome_vars = "outcome", seed = 100) {
  ### Set seed for reproducibility
  set.seed(seed)
  resamples <- caret::createResample(1:nrow(df), times = nreps, list = TRUE)
  est <- lapply(resamples, function(x){
    bootMeasures_roc_caret(df[x, ], model, positive_class, outcome_vars)
  })
  
  out <- do.call("rbind", est)
  out <- as.data.frame(out) %>%
    dplyr::group_by(number) %>%
    dplyr::summarise(x_lower = quantile(x, probs = 0.025, na.rm = TRUE),
                     x_estimate = quantile(x, probs = 0.5, na.rm = TRUE),
                     x_upper = quantile(x, probs = 0.975, na.rm = TRUE),
                     y_lower = quantile(y, probs = 0.025, na.rm = TRUE),
                     y_estimate = quantile(y, probs = 0.5, na.rm = TRUE),
                     y_upper = quantile(y, probs = 0.975, na.rm = TRUE),
                     auc_estimate = round(quantile(auc, probs = 0.5, na.rm = TRUE),4), .groups = "drop"
                     ) 
  return(out)
  
}

bootEstimates_pr_caret <- function(df, model, nreps = 50, positive_class = "Yes", outcome_vars = "outcome", seed = 100) {
  ### Set seed for reproducibility
  set.seed(seed)
  resamples <- caret::createResample(1:nrow(df), times = nreps, list = TRUE)
  est <- lapply(resamples, function(x){
    bootMeasures_pr_caret(df[x, ], model, positive_class, outcome_vars)
  })
  
  # Extract one PR-AUC estimate per bootstrap resample
  auc_estimates <- vapply(
    est,
    function(x) unique(x$pr_auc)[1],
    numeric(1)
  )
  
  out <- do.call("rbind", est)
  out <- as.data.frame(out) %>%
    dplyr::group_by(number) %>%
    dplyr::summarise(x_recall_lower = quantile(recall, probs = 0.025, na.rm = TRUE),
                     x_recall_estimate = quantile(recall, probs = 0.5, na.rm = TRUE),
                     x_recall_upper = quantile(recall, probs = 0.975, na.rm = TRUE),
                     y_precision_lower = quantile(precision, probs = 0.025, na.rm = TRUE),
                     y_precision_estimate = quantile(precision, probs = 0.5, na.rm = TRUE),
                     y_precision_upper = quantile(precision, probs = 0.975, na.rm = TRUE),
                     pr_auc_estimate = round(quantile(auc_estimates, probs = 0.5, na.rm = TRUE),4), .groups = "drop"
                     ) 
  return(out)
  
}

