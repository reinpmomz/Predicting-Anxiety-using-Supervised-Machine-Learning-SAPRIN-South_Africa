library(dplyr)
library(probably)
library(forcats)
library(yardstick)
library(tidyr)

working_directory
## Get metrics for all models

caret_thresholds_df <- sapply(ls(pattern = "_train_caret$"), function(x){
  modname <- gsub("\\_train_caret", "", x)
  x <- get(x)
  nn <- names(x)
  y <- test2[[outcome_vars]]
  
  out <- sapply(nn, function(s) {
    test_probs <- predict(x[[s]], newdata = test2, type ="prob") %>%
      dplyr::mutate(actual = factor(y, levels = c(setdiff(levels(y), positive_class), positive_class)
                                    )
                    )
    
    #yardstick::get_metrics(c("class", "prob"))
    f2_meas <- yardstick::metric_tweak("f2_meas", f_meas, beta = 2)
    
    #tibble with columns .threshold, .estimator, .metric, .estimate
    test_thresholds <- test_probs %>%
      probably::threshold_perf(truth = actual
                               , estimate = Yes #column identifier for the predicted class probabilities
                               , thresholds = seq(0.1, 0.9, by = 0.01)
                               , metrics = yardstick::metric_set(bal_accuracy, sensitivity, recall, precision, ppv
                                                                 , specificity, npv, f_meas, accuracy, f2_meas 
                                                                 # class metric only
                                                                 )
                               , event_level = "second"
                               )
    
    test_thresholds$label <- modname
    test_thresholds$analysis <- s
    return(test_thresholds)
    
  }, simplify=FALSE)
  
  levels <- c(balanced_accuracy = "bal_accuracy", auc = "roc_auc", F1_Score = "f_meas", F2_Score = "f2_meas")
  
  out_ <- do.call("rbind", out) %>%
    dplyr::mutate(.metric = forcats::fct_recode(.metric, !!!levels))
  
}, simplify=FALSE)

caret_thresholds_all_df <- do.call("rbind", caret_thresholds_df) %>%
  dplyr::left_join(data_names_train_df, by = c("analysis")) %>%
  dplyr::left_join(model_names_df, by = c("label")) %>%
  dplyr::filter(.metric %in% performance_evaluation$metric[performance_evaluation$choose_threshold == "yes"]) %>%
  dplyr::mutate(.metric = forcats::as_factor(as.character(.metric))
                )

classification_threshold <- caret_thresholds_all_df %>%
  dplyr::arrange(.metric, forcats::as_factor(.threshold)) %>%
  dplyr::group_by(.metric, .threshold) %>%
  dplyr::summarise(mean_estimate = mean(.estimate, na.rm = TRUE)
                   , .groups = 'drop'
                   ) %>%
  dplyr::arrange(.metric, forcats::as_factor(.threshold)) %>%
  dplyr::group_by(.metric) %>%
  dplyr::mutate(rank = rank(-mean_estimate, ties.method= "first")) %>%
  dplyr::ungroup() %>%
  dplyr::select(-mean_estimate) %>%
  tidyr::pivot_wider(names_from = .metric, values_from = rank) %>%
  dplyr::mutate(mean_of_rank = rowMeans(across(any_of(c(performance_evaluation$metric[performance_evaluation$choose_threshold == "yes"])
                                                      )
                                               ), na.rm = TRUE
                                        )
                ) %>%
  dplyr::arrange(mean_of_rank) %>%
  dplyr::slice(1) %>%
  dplyr::pull(.threshold)


