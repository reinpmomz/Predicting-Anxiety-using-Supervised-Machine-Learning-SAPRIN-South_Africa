library(dplyr)
library(survey)
library(gtsummary)


my_gtsummary_theme

gtsummary_compact_theme

## Descriptive statistics - Overall

### All Characteristic profile
descriptive_all_stats <- descriptive_table(df = df_final,
                                           foot_note = "n (%); Mean (SD); Median (IQR); Range",
                                           caption = "",
                                           flex_table = FALSE,
                                           ci=FALSE,
                                           include_vars = c(socio_demo_vars, ses_vars, event_episode_vars)
                                           )

### Characteristic profile by HDSS
descriptive_by_stats <- 
  categorical_inferential_table(df = df_final,
                                foot_note = "n (%); Mean (SD); Median (IQR); Range",
                                caption = "",
                                by_vars = c("node_id") , 
                                percent = "column",
                                overall = FALSE,
                                flex_table = FALSE,
                                ci=FALSE,
                                p_value = TRUE,
                                include_vars = c(socio_demo_vars, ses_vars, event_episode_vars)
                                )

descriptive_all_by_merge_stats <- 
    gtsummary::tbl_merge(tbls= c(list(descriptive_all_stats),
                                 descriptive_by_stats 
                                 ),
                         tab_spanner = c("Overall",
                                         analysis_attribute$label[analysis_attribute$variable %in% c("node_id")]
                                         )
                         ) %>%
      gtsummary::as_flex_table()

print(descriptive_all_by_merge_stats)

## Descriptive statistics - By Outcome

### Outcome Characteristic profile
descriptive_outcome_all_stats <- 
  descriptive_table(df = df_analysis,
                    foot_note = "n (%); Mean (SD); Median (IQR); Range",
                    caption = "",
                    flex_table = FALSE,
                    ci=FALSE,
                    mean_vars = c("gad2_total_score", "phq2_total_score"),
                    include_vars = c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars)
                    )

### Outcome Characteristic profile by HDSS
descriptive_outcome_by_stats <- 
  categorical_inferential_table(df = df_analysis,
                                foot_note = "n (%); Mean (SD); Median (IQR); Range",
                                caption = "",
                                by_vars = c("node_id") , 
                                percent = "column",
                                overall = FALSE,
                                flex_table = FALSE,
                                ci=FALSE,
                                p_value = TRUE,
                                mean_vars = c("gad2_total_score", "phq2_total_score"),
                                include_vars = c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars)
                                )

descriptive_outcome_all_by_merge_stats <- 
    gtsummary::tbl_merge(tbls= c(list(descriptive_outcome_all_stats),
                                 descriptive_outcome_by_stats 
                                 ),
                         tab_spanner = c("Overall",
                                         analysis_attribute$label[analysis_attribute$variable %in% c("node_id")]
                                         )
                         ) %>%
      gtsummary::as_flex_table()

print(descriptive_outcome_all_by_merge_stats)

## Inferential Statistics - By Outcome

inferential_vars <- selected_vars_df$new_variable[selected_vars_df$inferential == "yes" &
                                                    !is.na(selected_vars_df$inferential)]
### 
inferential_outcome_stats <- 
  categorical_inferential_table(df = df_analysis,
                                foot_note = "n (%); Mean (SD); Median (IQR); Range",
                                caption = "",
                                by_vars = outcome_vars , 
                                percent = "row",
                                overall = FALSE,
                                flex_table = TRUE,
                                ci=FALSE,
                                p_value = TRUE,
                                mean_vars = c("gad2_total_score", "phq2_total_score"),
                                include_vars = c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars)
                                )

inferential_outcome_by_stats <- 
  categorical_inferential_strata_table(df = df_analysis,
                                       foot_note = "n (%); Mean (SD); Median (IQR); Range",
                                       caption = "",
                                       strata_var = c("node_id"),
                                       by_vars = outcome_vars, 
                                       percent = "row",
                                       flex_table = TRUE,
                                       ci=FALSE,
                                       p_value = TRUE,
                                       mean_vars = c("gad2_total_score", "phq2_total_score"),
                                       include_vars = c(socio_demo_vars, ses_vars, event_episode_vars, tools_vars, covid_vars)
                                       )



