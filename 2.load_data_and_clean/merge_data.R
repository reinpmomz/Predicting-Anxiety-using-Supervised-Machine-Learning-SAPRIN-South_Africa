library(dplyr)
library(janitor)
library(readr)
library(tidyr)
library(tibble)
library(labelled)
library(forcats)
library(writexl)

## Extract Earliest/Latest observations from each table

### Extract Unique Individuals from Individual exposure episodes data
unique_iee <- df_list[["SAPRIN.MHDPIEE2022"]] %>%
  dplyr::select(node_id, individual_id) %>%
  dplyr::distinct() %>%
  dplyr::count() %>%
  dplyr::pull(n)

df_individual_exposure_episodes <- df_list[["SAPRIN.MHDPIEE2022"]] %>%
  # Keep rows where episode number equals Total number of episodes for individual. Columns don't have any missing values
  dplyr::filter(episode == episodes) %>%
  dplyr::mutate(node_id = as.factor(as.character(node_id))
                , node_id = forcats::fct_recode(node_id, "Agincourt" = "1", "DIMAMO" = "2", "AHRI" = "3")
                )

### Extract latest Individual status observations
unique_iso <- df_list[["SAPRIN.MHDPISO2022"]] %>%
  dplyr::select(nodeid, individual_id) %>%
  dplyr::distinct() %>%
  nrow()

df_individual_status_observations <- df_list[["SAPRIN.MHDPISO2022"]] %>%
  dplyr::mutate(across(where(is.factor), ~ forcats::fct_recode(.x 
                                                               , NULL = "Unknown"
                                                               , NULL = "Unknown/Missing"
                                                               , NULL = "Refused"
                                                               , NULL = "Not Applicable"
                                                               , NULL = "Missing/Refused"
                                                               , NULL = "Missing"
                                                               , NULL = "Don't know"
                                                               )
                       ) #recode levels to NULL
                ) %>%
  dplyr::group_by(nodeid, individual_id) %>%
  dplyr::arrange(desc(observation_date), .by_group = TRUE) %>%
  dplyr::summarise(
    # Retain the actual latest observation date
    iso_observation_date = first(observation_date)
    
    # Independently select the latest known value for each variable
    , across(all_of(c("school_status", "partnership_status", "health_status", "employment_status")), ~ {
      known <- .[!is.na(.)]
      
      if (length(known) > 0) {
        dplyr::first(known)
      } else {
        dplyr::first(.)
      }
    }),
    .groups = "drop"
  ) 

### Extract latest household status
unique_hhs <- df_list[["SAPRIN.MHDPHHS2022"]] %>%
  dplyr::select(nodeid, householdid) %>%
  dplyr::distinct() %>%
  nrow()

df_household_status <- df_list[["SAPRIN.MHDPHHS2022"]] %>%
  dplyr::mutate(crime = forcats::fct_recode(crime
                                            , "Theft & Assault" = "6"
                                            )
                , across(where(is.factor), ~ forcats::fct_recode(.x
                                                               , NULL = "Missing/Refused"
                                                               , NULL = "Don't know"
                                                               )
                         ) #recode levels to NULL
                ) %>%
  dplyr::group_by(nodeid, householdid) %>%
  dplyr::arrange(desc(observationdate), .by_group = TRUE) %>%
  dplyr::summarise(
    # Retain the actual latest observation date
    
    hhs_proxyid = first(proxyid)
    , hhs_proxy_dob = first(dob)
    , hhs_proxy_sex = first(sex)
    , hhs_observation_date = first(observationdate)
    
    # Independently select the latest known value for each variable
    , across(all_of(c("water_source", "toilet", "electricity_supply", "cooking_fuel", "wall_material"
                     , "floor_material", "crime", "financial_status"
                     )
                   ), ~ {
       known <- .[!is.na(.)]
       
       if (length(known) > 0) {
         dplyr::first(known)
       } else {
         dplyr::first(.)
       }
     }),
    .groups = "drop"
  ) 

### Extract latest household asset status
unique_hhas <- df_list[["SAPRIN.MHDPHHAS2022"]] %>%
  dplyr::select(nodeid, household_id) %>%
  dplyr::distinct() %>%
  nrow()

df_household_asset_status <- df_list[["SAPRIN.MHDPHHAS2022"]] %>%
  dplyr::mutate(asset_status_id = forcats::fct_recode(asset_status_id
                                                      , "Yes" = "Present", "No" = "Absent", "Missing" = "Refused/Missing"
                                                      )
                , asset_status_id = factor(asset_status_id, levels = c("No", "Yes", "Missing")
                                           )
                , asset_id = forcats::fct_recode(asset_id
                                                 , "Tractor" = "18", "SwimmingPool" = "109", "AirConditioner" = "110" 
                                                 , "Computer" = "111" , "VacuumCleaner" = "112", "DishWasher" = "113"
                                                 , "TumbleDryer" = "114" , "HomeSecurityService" = "115", "Geyser" = "116"
                                                 , "Pigs" = "120" 
                                                 )
                ) %>%
  dplyr::group_by(nodeid, household_id, asset_id) %>%
  dplyr::slice_max(order_by = observation_date, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  #since various assests from same household can have different dates, pick the maximum date
  dplyr::group_by(nodeid, household_id) %>%
  dplyr::mutate(observation_date = max(observation_date)) %>%
  dplyr::ungroup() %>%
  tidyr::pivot_wider(
    id_cols = c(nodeid, household_id, observation_date)
    , names_from = asset_id
    , values_from = asset_status_id
    , values_fill = "No"
  ) %>%
  dplyr::rename(hhas_observation_date = observation_date
                ) %>%
  janitor::clean_names()

### Extract earliest individual COVID-19 status
unique_ics <- df_list[["SAPRIN.MHDPICS2022"]] %>%
  dplyr::select(node_id, individual_id) %>%
  dplyr::group_by(node_id, individual_id) %>%
  dplyr::add_count(individual_id) %>%
  dplyr::distinct() %>%
  nrow()

df_individual_covid_status <- df_list[["SAPRIN.MHDPICS2022"]] %>%
  dplyr::mutate(rk11 = forcats::fct_recode(rk11
                                            , "Don't know" = "7"
                                            )
                ) %>%
  dplyr::group_by(node_id, individual_id) %>%
  dplyr::slice_min(order_by = observation_date, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::rename(ics_observation_date = observation_date
                , ics_date_of_birth = date_of_birth
                ) %>%
  dplyr::mutate(ics_interview_done = "Yes"
                , ics_phq2_interview_done = if_else(rowSums(across(c(phq2_1:phq2_2), ~is.na(.x))) > 1, "No",
                                                    "Yes", missing = "No" 
                                                    )
                , ics_gad2_interview_done = if_else(rowSums(across(c(gad2_1:gad2_2), ~is.na(.x))) > 1, "No",
                                                    "Yes", missing = "No" 
                                                    )
                , across(c(ics_interview_done, ics_phq2_interview_done, ics_gad2_interview_done), ~as.factor(.x)
                         )
                , across(c(va12_1:va14_14), ~as.character(.x)
                         )
                , across(c(va12_1:va14_14), ~if_else(.x == "0", "No",
                                                    if_else(.x == "1", "Yes", "Don't know"
                                                            )
                                                    )
                         )
                , across(c(va12_1:va14_14), ~factor(.x, levels = c("No", "Yes", "Don't know")
                                                    )
                         )
                )

### Extract earliest household COVID-19 status
unique_hhcs <- df_list[["SAPRIN.MHDPHHCS2022"]] %>%
  dplyr::select(nodeid, householdid) %>%
  dplyr::group_by(nodeid, householdid) %>%
  dplyr::add_count(householdid) %>%
  dplyr::distinct() %>%
  nrow()

df_household_covid_status <- df_list[["SAPRIN.MHDPHHCS2022"]] %>%
  dplyr::mutate(ch12 = forcats::fct_recode(ch12
                                           , "It has been school holidays" = "7"
                                           , "Other" = "8"
                                           , "Other" = "99"
                                            )
                , hs12 = forcats::fct_recode(hs12
                                           , "Other" = "99"
                                            )
                ) %>%
  dplyr::group_by(nodeid, householdid) %>%
  dplyr::slice_min(order_by = observationdate, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::rename(hhcs_observation_date = observationdate
                , hhcs_source = source
                , hhcs_proxyid = proxyid
                , hhcs_sex = sex
                , hhcs_dob = dob
                ) %>%
  dplyr::mutate(hhcs_interview_done = "Yes"
                , hhcs_interview_done = as.factor(hhcs_interview_done)
                , across(c(ar03_1:ar03_19, ar03_12, ar03_13, ar03_99, ar03_100
                           , hi12_1:hi12_7, hi12_99, xx11_1:xx11_99
                           , hi11_1:hi11_5, hi11_99, so12_1:so12_99
                           ), ~as.character(.x)
                         )
                , across(c(ar03_1:ar03_19, ar03_12, ar03_13, ar03_99, ar03_100
                           , hi12_1:hi12_7, hi12_99, xx11_1:xx11_99
                           ), ~if_else(.x == "0", "No",
                                       if_else(.x == "1", "Yes", "Don't know"
                                               )
                                       )
                         )
                , across(c(hi11_1:hi11_5, hi11_99, so12_1:so12_99
                           ), ~if_else(.x == "0", "No",
                                       if_else(.x == "1", "Yes", .x
                                               )
                                       )
                         )
                , across(c(ar03_1:ar03_19, ar03_12, ar03_13, ar03_99, ar03_100
                           , hi12_1:hi12_7, hi12_99, xx11_1:xx11_99
                           ), ~factor(.x, levels = c("No", "Yes", "Don't know")
                                      )
                         )
                , across(c(hi11_1:hi11_5, hi11_99, so12_1:so12_99
                           ), ~factor(.x, levels = c("No", "Yes")
                                      )
                         )
                )

## Merging the Data
df_merged <- df_individual_exposure_episodes %>%
  # Join Individual status 
  dplyr::left_join(df_individual_status_observations
                   , by = c("node_id" = "nodeid", "individual_id" = "individual_id")
                   ) %>%
  # Join household status
  dplyr::left_join(df_household_status
                   , by = c("node_id" = "nodeid", "household_id" = "householdid")
                   ) %>%
  # Join household asset status
  dplyr::left_join(df_household_asset_status
                   , by = c("node_id" = "nodeid", "household_id" = "household_id")
                   ) %>%
  # Join individual COVID-19 status
  dplyr::left_join(df_individual_covid_status
                   , by = c("node_id" = "node_id", "individual_id" = "individual_id")
                   ) %>%
  # Join household COVID-19 status
  dplyr::left_join(df_household_covid_status
                   , by = c("node_id" = "nodeid", "household_id" = "householdid")
                   ) %>%
  dplyr::mutate(individual_id = paste0(as.numeric(node_id), "_",individual_id)
                , household_id = paste0(as.numeric(node_id), "_",household_id)
                , ics_interview_done = forcats::fct_na_value_to_level(ics_interview_done, level = "No")
                , ics_phq2_interview_done = forcats::fct_na_value_to_level(ics_phq2_interview_done, level = "No")
                , ics_gad2_interview_done = forcats::fct_na_value_to_level(ics_gad2_interview_done, level = "No")
                , hhcs_interview_done = forcats::fct_na_value_to_level(hhcs_interview_done, level = "No")
                , across(c(ics_interview_done, ics_phq2_interview_done, ics_gad2_interview_done
                           , hhcs_interview_done
                           ), ~as.factor(.x)
                         )
                ) %>%
  labelled::set_variable_labels(!!!new_labels[names(new_labels) %in% names(.)]
                                ) #labeling variables from data dictionary


### creating data dictionary
attribute_merged <- base::as.data.frame(labelled::look_for(df_merged, labels = TRUE, values = TRUE)) %>%
      dplyr::mutate(across(c(levels, value_labels), ~as.character(.x))
                    )
                    

### Saving data dictionary
writexl::write_xlsx(attribute_merged,
                   path = base::file.path(output_Dir, paste0("data_dictionary_merged.xlsx") )
                   )

