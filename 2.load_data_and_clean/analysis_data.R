library(dplyr)
library(readr)
library(data.table)
library(tidyr)
library(labelled)
library(writexl)


## group variables 
### if empty vector use character()
analysis_vars_df <- selected_vars_df[selected_vars_df$select == "retain" & !is.na(selected_vars_df$select),]

study_id_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group == "study_id" 
                                               & !is.na(analysis_vars_df$select_group)]
household_id_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group == "hh_id" 
                                               & !is.na(analysis_vars_df$select_group)]
date_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group == "date" 
                                              & !is.na(analysis_vars_df$select_group)]
outcome_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "outcome" 
                                              & !is.na(analysis_vars_df$select_group)]
socio_demo_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "socio_demo" 
                                                 & !is.na(analysis_vars_df$select_group)]
ses_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "ses" 
                                          | analysis_vars_df$select_group  == "ses pca"
                                              & !is.na(analysis_vars_df$select_group)]
tools_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "gad2" 
                                            | analysis_vars_df$select_group  == "phq2"
                                               & !is.na(analysis_vars_df$select_group)]
event_episode_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "event" 
                                                 & !is.na(analysis_vars_df$select_group)]
covid_vars <- analysis_vars_df$new_variable[analysis_vars_df$select_group  == "covid" 
                                                    & !is.na(analysis_vars_df$select_group)]

## save outcome and study_id vars objects
saveRDS(outcome_vars
        , base::file.path(output_Dir, "outcome_vars.rds")
        )

saveRDS(study_id_vars
        , base::file.path(output_Dir, "study_id_vars.rds")
        )

### make dataset with variables for descriptive and inferential statistics
df_analysis <- df_final %>% 
  #Only individuals aged 11 and above
  dplyr::filter(age >=11) %>%
  #Only individual COVID-19 status 
  dplyr::filter(ics_interview_done %in% c("Yes")
                ) %>%
  #Only individual COVID-19 status GAD2 questionnaire
  dplyr::filter(ics_gad2_interview_done %in% c("Yes")
                ) %>%
  dplyr::select(any_of(c(study_id_vars, household_id_vars, date_vars, outcome_vars, socio_demo_vars, ses_vars
                         , tools_vars, event_episode_vars, covid_vars
                         )
                       )
                ) %>%
  dplyr::mutate(across(where(is.factor),  ~forcats::fct_drop(.x )
                       ) #drop unused factor levels
                ) %>% 
  tidyr::drop_na(any_of(outcome_vars))

analysis_report <- paste0(
  paste0(analysis_vars_df$new_variable,collapse=", ")," ", length(analysis_vars_df$new_variable)
  , " variables used for analysis" ,". ", nrow(df_final)-nrow(df_analysis) , 
  " rows omitted", " Final rows ", nrow(df_analysis) 
)
print(analysis_report)

none_analysis_report <- paste0(
  paste0(selected_vars_df$new_variable[selected_vars_df$select == "drop"],
         collapse=", ")," ", 
  length(selected_vars_df$new_variable[selected_vars_df$select == "drop"])
  , " variables not used for analysis"
)
print(none_analysis_report)

### creating data dictionary
analysis_attribute <- as.data.frame(labelled::generate_dictionary(df_analysis, labels = TRUE, values = TRUE)
                                    ) %>%
    dplyr::mutate(across(c(levels, value_labels), ~as.character(.x))
                  )

### Saving data dictionary
writexl::write_xlsx(analysis_attribute,
                    path = base::file.path(output_Dir, paste0("data_dictionary_analysis.xlsx") )
                    )

## saving clean dataset
#haven::write_dta(data= df_analysis, 
#                 path = base::file.path(output_Dir, "SAPRIN_merge.dta")
#                 )

