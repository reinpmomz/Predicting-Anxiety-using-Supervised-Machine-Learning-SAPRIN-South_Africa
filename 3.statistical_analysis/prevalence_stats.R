library(dplyr)


my_gtsummary_theme

gtsummary_compact_theme

## Descriptive statistics

prevalence_stats <- descriptive_table(df = df_analysis,
                                           foot_note = "n (%)",
                                           caption = "",
                                           flex_table = TRUE,
                                           ci=TRUE,
                                           include_vars = c(outcome_vars, "phq2_depression")
                                           )

print(prevalence_stats)

prevalence_by_stats <- 
  categorical_inferential_table(df = df_analysis,
                                foot_note = "n (%)",
                                caption = "",
                                by_vars = c("node_id") , 
                                percent = "column",
                                overall = FALSE,
                                flex_table = TRUE,
                                ci=TRUE,
                                p_value = TRUE,
                                include_vars = c(outcome_vars, "phq2_depression")
                                )

print(prevalence_by_stats)





