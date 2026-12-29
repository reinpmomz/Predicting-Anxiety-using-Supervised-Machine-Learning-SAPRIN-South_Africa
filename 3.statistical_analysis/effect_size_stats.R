library(dplyr)
library(forcats)

### Characteristic profile by HDSS
effect_size_all_stats <- effectsize_corr_table(df = df_final %>%
                          dplyr::select(any_of(c(socio_demo_vars, ses_vars, event_episode_vars
                                                 )
                                               )
                                        )
                        , by_vars = c("node_id")
                        , par_effsize = TRUE
                        , var_equal = FALSE
                        , par_cor = TRUE
                        )

### Outcome Characteristic profile
effect_size_outcome_all_stats <- 
  effectsize_corr_table(df = df_analysis %>%
                          dplyr::select(any_of(c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars
                                                 )
                                               )
                                        ) 
                        , by_vars = c("node_id")
                        , par_effsize = TRUE
                        , var_equal = FALSE
                        , par_cor = TRUE
                        )

###

effect_size_outcome_stats <- if (length(outcome_vars)>0) {
  
  effectsize_corr_table(df = df_analysis %>%
                          dplyr::select(any_of(c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars
                                                 , outcome_vars
                                                 )
                                               )
                                        ) %>%
                          dplyr::mutate(across(c(any_of(outcome_vars)),~forcats::fct_relevel(.x, "Yes"))
                                        )
                        , by_vars = outcome_vars
                        , par_effsize = TRUE
                        , var_equal = FALSE
                        , par_cor = TRUE
                        )
  
} else {
  print(paste0("No effect size analysis done. Select outcome variable"))
}


###

effect_size_outcome_by_stats <- if (length(outcome_vars)>0) {
  
  sapply(as.character(unique(df_analysis[["node_id"]])),function(x){
    nn <- x
    
    df <- df_analysis %>%
      dplyr::filter(node_id == nn) %>%
      dplyr::select(any_of(c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars
                                                 , outcome_vars
                             )
                           )
                    ) %>%
      dplyr::mutate(across(c(any_of(outcome_vars)),~forcats::fct_relevel(.x, "Yes"))
                    )
    
    out <- effectsize_corr_table(df = df
                                , by_vars = outcome_vars
                                , par_effsize = TRUE
                                , var_equal = FALSE
                                , par_cor = TRUE
                                )
    
    out_ <- dplyr::bind_rows(out)
    
  }, simplify = FALSE
  )
  
} else {
  print(paste0("No effect size analysis done. Select outcome variable"))
}
