library(rsample)
library(dplyr)
library(caret)
library(themis)
library(scutr)
library(recipes)



## set seed for reproducibility
set.seed(seed_partition)

round(prop.table(table(df_drop_feature[outcome_vars], useNA = "no")),3)
## Create training and test datasets
split2 <- rsample::initial_split(df_drop_feature, 
                                prop = model_params_df$test_train_ratio, 
                                strata = any_of(outcome_vars)
                                )


train2 <- training(split2) %>%
  dplyr::mutate(across(where(is.character), ~as.factor(.x))
                )

test2 <- testing(split2) %>%
  dplyr::mutate(across(where(is.character), ~as.factor(.x))
                )

## save sample feature dataset
saveRDS(test2 %>% dplyr::slice_sample(prop = 0.4, by = gad2_anxiety)
        , base::file.path(output_Dir, "sample_features.rds")
        )


## Create up-sample and Down-sample datasets only on training set based on ratio condition
if (round(prop.table(table(train2[outcome_vars], useNA = "no")),2)[1] > 0.55 | 
    round(prop.table(table(train2[outcome_vars], useNA = "no")),2)[1] < 0.45) {

### Upsampling increases size of minority class by sampling with replacement so that the classes will have the same size
#set.seed(seed_imbalance)
#
#train2up <- caret::upSample(x= train2[, !names(train2) %in% outcome_vars], 
#                           y= train2[[outcome_vars]],
#                           list = FALSE, 
#                           yname = names(train2[outcome_vars])
#                           ) %>%
#  #dplyr::relocate(any_of(outcome_vars)) %>%
#  dplyr::mutate(across(where(is.factor),  ~as.character(.x ))) %>%
#  dplyr::mutate(across(where(is.character),  ~as.factor(.x ))) 

train2smote <- recipes::recipe(model_form, data=train2) %>%
  recipes::step_unknown(all_nominal_predictors(), new_level = "unknown"
                        ) %>%
  recipes::step_impute_knn(all_numeric_predictors() 
                           ,neighbors = 10
                           , impute_with = all_predictors() 
                           ) %>%
  #depending on class of predictors use step_smote(only numeric), stepsmotenc(mix numeric & factor), step_smoten(only factor)
  themis::step_smotenc(has_role(match = "outcome"), over_ratio = 1, neighbors = 5, seed = seed_imbalance
                       ) %>%
  recipes::prep() %>%
  recipes::bake(new_data = NULL) %>%
  dplyr::relocate(any_of(outcome_vars)) %>%
  dplyr::mutate(across(where(is.factor), ~ forcats::fct_recode(.x, NULL = "unknown")
                       )
                , across(where(is.factor),  ~as.character(.x ))
                ) %>%
  dplyr::mutate(across(where(is.character),  ~as.factor(.x ))
                )



### Downsampling decreases size of majority class to be the same or closer to minority class by taking a random sample
#set.seed(seed_imbalance)
#
#train2down <- caret::downSample(x= train2[, !names(train2) %in% outcome_vars], 
#                           y= train2[[outcome_vars]],
#                           list = FALSE, 
#                           yname = names(train2[outcome_vars])
#                           ) %>% 
#  dplyr::relocate(any_of(outcome_vars))

#All heuristic undersampling techniques use KNN with Euclidean distance. Only accepts numeric predictors.
#Requires step_dummy on categorical variables first

train2nearmiss <- recipes::recipe(model_form, data=train2) %>%
  recipes::step_unknown(all_nominal_predictors(), new_level = "unknown"
                        ) %>%
  recipes::step_impute_knn(all_numeric_predictors() 
                           ,neighbors = 10
                           , impute_with = all_predictors() 
                           ) %>%
  #recipes::step_dummy(all_nominal(), -all_outcomes(), one_hot=FALSE
  #                    , naming = function(var, lvl, ...) paste0("temp_dum_", var, "_", lvl)
  #                    , keep_original_cols = TRUE
  #                    ) %>%
  #use distance_with argument to compute distances using only numeric colums
  themis::step_nearmiss(has_role(match = "outcome"), under_ratio = 1, neighbors = 5, seed = seed_imbalance
                        #variables selected by distance_with must be numeric with no missing data
                        , distance_with = recipes::all_numeric_predictors()
                        ) %>%
  #recipes::step_rm(starts_with("temp_dum_")) %>%
  recipes::prep() %>%
  recipes::bake(new_data = NULL) %>%
  dplyr::relocate(any_of(outcome_vars)) %>%
  dplyr::mutate(across(where(is.factor), ~ forcats::fct_recode(.x, NULL = "unknown")
                       )
                , across(where(is.factor),  ~as.character(.x ))
                ) %>%
  dplyr::mutate(across(where(is.character),  ~as.factor(.x ))
                )

}

round(prop.table(table(train2smote[outcome_vars], useNA = "no")),3)
round(prop.table(table(train2nearmiss[outcome_vars], useNA = "no")),3)


