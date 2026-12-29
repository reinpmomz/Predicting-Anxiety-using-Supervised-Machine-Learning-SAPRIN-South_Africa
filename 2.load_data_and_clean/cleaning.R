library(dplyr)
library(readr)
library(lubridate)
library(forcats)
library(labelled)
library(tibble)

## Clean dataset

df_clean <- df_merged %>%
  dplyr::mutate(across(where(is.factor), ~ forcats::fct_recode(.x, 
                                                               NULL = "0"
                                                               , NULL = "Unknown"
                                                               , NULL = "Unknown/Missing"
                                                               , NULL = "Refused"
                                                               , NULL = "Not Applicable"
                                                               , NULL = "Not applicable"
                                                               , NULL = "Missing/Refused"
                                                               , NULL = "Missing" 
                                                               , NULL = "Don't know" 
                                                               , NULL = "None/Missing"
                                                               , NULL = "999"
                                                               , NULL = "Don?t know"
                                                               , NULL = "3"
                                                               )
                       ) #recode levels to NULL
                , water_source = factor(water_source, levels = c("Other unpurified watersource", "Dam/standing water"
                                                                 , "Flowing river/stream", "Protected spring"
                                                                 , "Other purified watersource", "Rainwater"
                                                                 , "Borehole/well", "Water carrier or tanker"
                                                                 , "Piped - Public tap/kiosk"
                                                                 , "Piped to stand/house"
                                                                 ) 
                                        ) #water_source column to manually defined factors
                , toilet = factor(toilet, levels = c("None", "Other type", "Bucket", "Other Pit Latrine"
                                                     , "Ventilated Improved Pit", "Chemical", "Flush"
                                                     ) 
                                  ) #toilet column to manually defined factors
                , cooking_fuel = factor(cooking_fuel, levels = c("None", "Other", "Wood", "Paraffin"
                                                                 , "Coal", "Gas (LPG)", "Electricity"
                                                                 ) 
                                        ) #cooking_fuel column to manually defined factors
                , wall_material = factor(wall_material, levels = c("Other", "Other informal structure", "Traditional mud"
                                                                   , "Stabilised mud", "Wood", "Other modern material"
                                                                   , "Cement", "Tiles", "Brick"
                                                                   )
                                        ) #wall_material column to manually defined factors
                , floor_material = factor(floor_material, levels = c("Other", "Other traditional", "Dirt", "Wood"
                                                                     , "Mat", "Other modern material"
                                                                     , "Modern carpet", "Cement", "Brick"
                                                                     , "Tiles"
                                                                     ) 
                                       ) #floor_material column to manually defined factors
                , age = round(lubridate::time_length(difftime(end_date, do_b, units = "auto")
                                                              , unit = "year"
                                                              ),2 #calculating age
                              )
                , age_group = case_when(age < 5 ~ "0-4",
                                        age < 11 ~ "5-10",
                                        age < 20 ~ "11-19",
                                        age < 30 ~ "20-29",
                                        age < 45 ~ "30-44",
                                        age < 60 ~ "45-59",
                                        age < 75 ~ "60-74",
                                        age >= 75 ~ "75+",
                                        FALSE ~ as.character(age)
                                        )
                , age_group = factor(age_group, levels = c("0-4", "5-10", "11-19", "20-29"
                                                           ,"30-44", "45-59", "60-74", "75+"
                                                           )
                                     )
                , education_status = forcats::fct_collapse(school_status
                                                           ,"No Schooling" = c("No education", "Not attending")
                                                           ,"Other" = c("Special School", "Creche",  "LT 1 year")
                                                           ,"Primary School" = c( "Grade 0", "Grade 1", "Grade 2", "Grade 3"
                                                                                  , "Grade 4", "Grade 5", "Grade 6", "Grade 7"
                                                                                  , "ABET 1", "ABET 2", "ABET 3"
                                                                                )
                                                           ,"Secondary School" = c("Grade 8", "Grade 9", "Grade 10", "Grade 11"
                                                                                   , "Grade 12", "ABET 4", "FET 1", "FET 2"
                                                                                   , "FET 3"
                                                                                  )
                                                           ,"College" = c("Higher Certificate", "National Diploma"
                                                                         )
                                                           ,"University" = c("Degree", "Honours", "Masters", "Doctors"
                                                                            )
                                                           ) #Collapse factor levels for education_status into defined groups
                , education_status = factor(education_status, levels = c("No Schooling", "Primary School", "Secondary School")
                                            )
                , marital_status = if_else(is.na(partnership_status) & dplyr::between(age , 4, 11)
                                           & education_status %in% c("Primary School", "Secondary School"), "No Partnership", 
                                           partnership_status
                                           )
                , marital_status = factor(marital_status
                                             , levels = c("No Partnership", "Marital Partnership", "Regular Partnership"
                                                          , "Casual Partnership(s)"
                                                          )
                                          )
                , occupation_status = forcats::fct_collapse(employment_status
                                                           ,"Unemployed" = c("Unemployment", "Looking for work", "Nothing"
                                                                             )
                                                           ,"Not Economically Active" = c("Not looking"
                                                                                           )
                                                           , "Unable to work (illness/disability)" = c("Sick/injured"
                                                                                                       , "Disabled"
                                                                                                       )
                                                           , "Retired" = c( "Retired", "Retrenched", "Pensioner"
                                                                            )
                                                           ,"Full-time Employment" = c("Employed"
                                                                                       )
                                                           ,"Part-time employment" = c("Part-time employment", "Seasonal"
                                                                                       )
                                                           ,"Household duties/care" = c("Household duties/care"
                                                                                        , "Pregnant/Child Care"
                                                                                        , "Other Child Care"
                                                                                        , "Care for sick/injured"
                                                                                        )
                                                           ) #Collapse factor levels for employment_status into defined groups
                , occupation_status = if_else(is.na(occupation_status) & dplyr::between(age , 4, 11) 
                                              & education_status %in% c("Primary School", "Secondary School"), "Studying", 
                                              occupation_status
                                              )
                , occupation_status = factor(occupation_status
                                             , levels = c("Studying", "Unable to work (illness/disability)"
                                                          , "Not Economically Active", "Unemployed", "Retired"
                                                          , "Household duties/care", "Other", "Self-employed"
                                                          , "Part-time employment", "Full-time Employment"
                                                         )
                                             )
                , household_head = if_else(hh_relation %in% c("Head"), "Yes", "No")
                , household_head = factor(household_head, levels = c("No", "Yes")
                                          )
                , gad2_total_score = rowSums(across(c(gad2_1:gad2_2), ~as.numeric(.x)-1
                                                    ), na.rm = TRUE
                                             )
                , gad2_total_score = if_else(rowSums(across(c(gad2_1:gad2_2), ~is.na(.x))) > round(0.2*2,0), NA,
                                             gad2_total_score 
                                             ) #If more than 20% of total columns have missing, replace with NA
                , gad2_total_score = if_else(is.na(gad2_total_score) & 
                                               rowSums(across(c(gad2_1:gad2_2), ~as.numeric(.x)-1), na.rm = TRUE
                                                       ) >= tools_cutoff_df$gad2_cutoff
                                             , rowSums(across(c(gad2_1:gad2_2), ~as.numeric(.x)-1), na.rm = TRUE)
                                             , gad2_total_score
                                             ) #replace 20% NA columns with score greater than or equal to threshold
                , gad2_anxiety = if_else(gad2_total_score < tools_cutoff_df$gad2_cutoff, "No", "Yes"
                                         )
                , phq2_total_score = rowSums(across(c(phq2_1:phq2_2), ~as.numeric(.x)-1
                                                    ), na.rm = TRUE
                                             )
                , phq2_total_score = if_else(rowSums(across(c(phq2_1:phq2_2), ~is.na(.x))) > round(0.2*2,0), NA,
                                             phq2_total_score 
                                             ) #If more than 20% of total columns have missing, replace with NA
                , phq2_total_score = if_else(is.na(phq2_total_score) & 
                                               rowSums(across(c(phq2_1:phq2_2), ~as.numeric(.x)-1), na.rm = TRUE
                                                       ) >= tools_cutoff_df$phq2_cutoff
                                             , rowSums(across(c(phq2_1:phq2_2), ~as.numeric(.x)-1), na.rm = TRUE)
                                             , phq2_total_score
                                             ) #replace 20% NA columns with score greater than or equal to threshold
                , phq2_depression = if_else(phq2_total_score < tools_cutoff_df$phq2_cutoff, "No", "Yes"
                                            )
                , crime_status = if_else(crime %in% "None", "No", "Yes", missing = NA)
                , crime_status = factor(crime_status, levels = c("No", "Yes"))
                , chronic_condition = if_else(va12_4 %in% "No", "No", "Yes", missing = NA)
                , chronic_condition = factor(chronic_condition, levels = c("No", "Yes"))
                , across(where(is.factor),  ~forcats::fct_drop(.x )) #drop unused factor levels
                ) %>%
  labelled::set_variable_labels( #creating labels for new variables
    age_group = "Age group in years of the individual",
    education_status = "Highest level of education",
    marital_status = "Marital status",
    occupation_status = "Occupation status",
    household_head = "Household head",
    gad2_total_score = "GAD-2 total score",
    gad2_anxiety = "GAD-2 anxiety",
    phq2_total_score = "PHQ-2 total score",
    phq2_depression = "PHQ-2 depression",
    crime_status = "Any household resident member been a victim of crime/ theft/ assult/ murder in the past 12 months?",
    chronic_condition = "Diagnosed with a chronic condition"
    ) %>%
  labelled::set_variable_labels(!!!new_merged_labels[names(new_merged_labels) %in% names(.)]
                                ) #labeling variables from data dictionary

#table(df_merged$va12_4, useNA = "ifany")
#table(df_clean$occupation_status, df_clean$age_group, useNA = "ifany") 
#table(df_clean$partnership_status, df_clean$age_group, useNA = "ifany")
#table(df_clean$end_type, df_clean$resident, useNA = "ifany")
#table(df_clean$resident, df_clean$gad2_anxiety, useNA = "ifany")
#table(df_clean$is_urban_or_rural, df_clean$node_id, useNA = "ifany")
