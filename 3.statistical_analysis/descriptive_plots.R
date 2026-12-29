library(dplyr)
library(labelled)
library(ggplot2)
library(gridExtra)
library(cowplot)


## All characteristic Stacked plots

descriptive_all_plot <- 
  sapply(unique(selected_vars_df$plot[selected_vars_df$plot %in% c("single 2","single 1","single 3") 
                                      & !is.na(selected_vars_df$plot)]
                ),
         function(x){
                             
  ggtheme_descriptive_plot()
           
  nn <- x
  wave_id_vars <- c("node_id")
  index <- selected_vars_df$new_variable[selected_vars_df$plot == nn & !is.na(selected_vars_df$plot)]
  n_index <- length(index)
  numeric_integer_vars <- names(df_final[sapply(df_final, function(v) is.numeric(v) | is.integer(v))])
  
  plots <- sapply(index, function(z) {
    labels <- labelled::var_label(df_final[[z]])
    p <- if (z %in% numeric_integer_vars) {
      stacked_plot(df= df_final, variable = z, fill_var = wave_id_vars, title_label = labels, legend_label="")
    } else {
      stacked_plot(df= df_final, variable = wave_id_vars, fill_var = z, title_label = labels, legend_label="",
                   ncol_legend = 3, nrow_legend = NULL, x_axis_label_wrap_width = 20)
    }
    
    
  }, simplify = FALSE)
  
  plots_grid <- cowplot::plot_grid(plotlist = plots, ncol = 3)
  
  
}, simplify = FALSE
)

### Saving descriptive simple plots using loops
 for (i in seq(length(descriptive_all_plot))) {
   ggsave(plot=descriptive_all_plot[[i]], height = 7, width = 12,
          filename = paste0("descriptive_all_plot_",names(descriptive_all_plot)[[i]],".png"),
          path = output_plots_Dir, bg='white')  
 }

## Outcome characteristic Stacked plots

descriptive_outcome_all_plot <- 
  sapply(unique(selected_vars_df$plot[selected_vars_df$plot != "none"  & !is.na(selected_vars_df$plot)]), function(x){
                             
  ggtheme_descriptive_plot()
           
  nn <- x
  wave_id_vars <- c("node_id")
  index <- selected_vars_df$new_variable[selected_vars_df$plot == nn & !is.na(selected_vars_df$plot)]
  n_index <- length(index)
  numeric_integer_vars <- names(df_analysis[sapply(df_analysis, function(v) is.numeric(v) | is.integer(v))])
  
  plots <- sapply(index, function(z) {
    labels <- labelled::var_label(df_analysis[[z]])
    p <- if (z %in% numeric_integer_vars) {
      stacked_plot(df= df_analysis, variable = z, fill_var = wave_id_vars, title_label = labels, legend_label="")
    } else {
      stacked_plot(df= df_analysis, variable = wave_id_vars, fill_var = z, title_label = labels, legend_label="",
                   ncol_legend = 3, nrow_legend = NULL, x_axis_label_wrap_width = 20)
    }
    
    
  }, simplify = FALSE)
  
  plots_grid <- cowplot::plot_grid(plotlist = plots, ncol = 3)
  
  
}, simplify = FALSE
)

### Saving descriptive simple plots using loops
 for (i in seq(length(descriptive_outcome_all_plot))) {
   ggsave(plot=descriptive_outcome_all_plot[[i]], height = 7, width = 12,
          filename = paste0("descriptive_outcome_all_plot_",names(descriptive_outcome_all_plot)[[i]],".png"),
          path = output_plots_Dir, bg='white')  
 }

