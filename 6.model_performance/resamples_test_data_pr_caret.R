library(dplyr)

working_directory
## Get pr auc for all models

caret_pr_df <- sapply(ls(pattern = "_train_caret$"), function(x){
  modname <- gsub("\\_train_caret", "", x)
  x <- get(x)
  nn <- names(x)
  out_ <- sapply(nn, function(s) {
    out <- bootEstimates_pr_caret(df=test2, model=x[[s]], nreps=bootstrap_samples, positive_class = positive_class
                                   , outcome_vars = outcome_vars, seed = seed_metrics)
    out$label <- modname
    out$analysis <- s
    return(out)
  }, simplify=FALSE)
  out_ <- do.call("rbind", out_)
}, simplify=FALSE)


caret_pr_all_df <- do.call("rbind", caret_pr_df) %>%
  dplyr::left_join(data_names_train_df, by = c("analysis")) %>%
  dplyr::left_join(model_names_df, by = c("label")) %>%
  dplyr::mutate(label_pr_auc = paste0(label, " (", pr_auc_estimate, ")")
                , label_acronym_pr_auc = paste0(label_acronym, " (", pr_auc_estimate, ")")
                ) 



