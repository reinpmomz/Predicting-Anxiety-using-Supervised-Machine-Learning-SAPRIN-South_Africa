library(dplyr)
library(writexl)


## Saving effect size stats Output

writexl::write_xlsx(effect_size_all_stats,
                    path = base::file.path(output_Dir, "effect_size_all_stats.xlsx" )
                    )

writexl::write_xlsx(effect_size_outcome_all_stats,
                    path = base::file.path(output_Dir, "effect_size_outcome_all_stats.xlsx" )
                    )

if (length(outcome_vars)>0) {
writexl::write_xlsx(effect_size_outcome_stats,
                    path = base::file.path(output_Dir, "effect_size_outcome_stats.xlsx" )
                    )
 } else {
    print(paste0("No effect size analysis done"))
 }

if (length(outcome_vars)>0) {
writexl::write_xlsx(effect_size_outcome_by_stats,
                    path = base::file.path(output_Dir, "effect_size_outcome_by_stats.xlsx" )
                    )
 } else {
    print(paste0("No effect size analysis done"))
  }


