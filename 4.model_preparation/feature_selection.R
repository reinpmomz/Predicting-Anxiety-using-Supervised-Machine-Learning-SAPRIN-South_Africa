library(dplyr)
library(readr)
library(nestedcv)
library(tibble)
library(caret)
library(rstatix)
library(corrplot)


## Feature Selection

### drop highly correlated predictor variables
#### correlation matrix by pearson method
correlation_x <- cor(nestedcv::one_hot(df_drop_vars %>%
                                           dplyr::select(-any_of(c(outcome_vars))
                                                         , -health_status #causing NA in correlation matrix with SES
                                                         ) 
                                         , all_levels = TRUE
                                         ) 
                     , method="pearson"
                     , use = "pairwise.complete.obs" #"na.or.complete", "everything", "all.obs", "complete.obs"
                     )


#### numeric value for the pair-wise absolute correlation cutoff
hc = caret::findCorrelation(correlation_x, cutoff = corr_threshold, names = TRUE)

#### we extract the colnames sort the elements
hc = sort(sub("\\..*", "", hc))

hc <- hc[!hc %in% 
           c("node_id", "is_urban_or_rural", "occupation_status", "ses_index", "xx17", "financial_status"
             ,"education_status" )]

hc <- c(unique(hc))


#### delete the elements that has the correlation greater than threshold

 if (length(hc)==0) {
   df_drop_corr <- df_drop_vars
   } else { df_drop_corr <- df_drop_vars %>%
                                  dplyr::select(-any_of(c(hc)))
   }

drop_corr_report <- paste0(
  paste0(names(df_drop_vars)[!(names(df_drop_vars) %in% names(df_drop_corr))],
         collapse=", ")," ", 
  length(names(df_drop_vars)[!(names(df_drop_vars) %in% names(df_drop_corr))])
  , " dropped highly correlated variables" , ", ", ncol(df_drop_corr), " Final variables for feature selection"
)
print(drop_corr_report)

### VIF - Invert the correlation matrix and extract the diagonal elements
# you can exploit a fundamental mathematical property of linear algebra: 
# the diagonal elements of an inverted correlation matrix are the exact VIF values

correlation_vif_x <- cor(nestedcv::one_hot(df_drop_corr %>%
                                           dplyr::select(-any_of(c(outcome_vars))
                                                         , -health_status #causing NA in correlation matrix with SES
                                                         )
                                           , all_levels = FALSE
                                           ) 
                         , method="pearson"
                         , use = "pairwise.complete.obs" #"na.or.complete", "everything", "all.obs", "complete.obs"
                         )

vif_x <- data.frame(vif = diag(solve(correlation_vif_x))
                    ) %>%
  tibble::rownames_to_column(var = "one_hot") %>%
  dplyr::mutate(variable = sub("\\..*", "", one_hot)) %>%
  dplyr::filter(vif > vif_threshold) 


mc <- vif_x %>%
  dplyr::distinct(variable) %>%
  dplyr::pull(variable)

mc <- mc[!mc %in% 
           c("node_id", "education_status")]
  

#### delete the multicollinear variables

if (length(mc)==0) {
  df_drop_vif <- df_drop_corr
} else { df_drop_vif <- df_drop_corr %>%
  dplyr::select(-any_of(c(mc)))
}

drop_vif_report <- paste0(
  paste0(names(df_drop_corr)[!(names(df_drop_corr) %in% names(df_drop_vif))],
         collapse=", ")," ", 
  length(names(df_drop_corr)[!(names(df_drop_corr) %in% names(df_drop_vif))])
  , " dropped multicollinear variables" , ", ", ncol(df_drop_vif), " Final variables for feature selection"
)
print(drop_vif_report)

### Redundant variables - drop low associated predictor variables with outcome variable - effect size

effect_size_x <- effectsize_corr_table(df = df_drop_vif %>%
                                         dplyr::mutate(across(c(any_of(outcome_vars)),~forcats::fct_relevel(.x, "Yes"))
                                                       )
                                      , by_vars = outcome_vars
                                      , par_effsize = TRUE
                                      , var_equal = FALSE
                                      , par_cor = TRUE
                                      ) %>%
  dplyr::bind_rows() %>%
  dplyr::group_by(outcome, type, variables, label) %>%
  dplyr::summarise(effsize = mean(effsize, na.rm = TRUE)) %>%
  dplyr::mutate(effsize_new = abs(round(effsize, 3))
                ) %>%
  dplyr::filter(effsize_new > effectsize_threshold) %>%
  dplyr::pull(variables)


df_drop_feature <- df_drop_vif %>%
  dplyr::select(any_of(c(outcome_vars, effect_size_x))
                )

drop_feature_report <- paste0(
  paste0(names(df_drop_vif)[!(names(df_drop_vif) %in% names(df_drop_feature))],
         collapse=", ")," ", 
  length(names(df_drop_vif)[!(names(df_drop_vif) %in% names(df_drop_feature))])
  , " dropped lowly associated predictor variables with outcome variable" , ", ", ncol(df_drop_feature),
  " Final variables (including outcome) for modelling", ". ", nrow(df_drop_corr)-nrow(df_drop_feature) , 
  " repeated rows omitted.", " Final rows ", nrow(df_drop_feature)
)

print(drop_feature_report)

