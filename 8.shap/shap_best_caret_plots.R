library(dplyr)
library(sjlabelled)
library(ggplot2)
library(shapviz)
library(ggpubr)

working_directory 

### Renaming list objects to column labels
caret_shap_best <- caret_shap_best_raw

shap_feature_names <- names(sjlabelled::label_to_colnames(test2[, colnames(test2)[!colnames(test2) %in% outcome_vars]]))

colnames(caret_shap_best[["S"]]) <- shap_feature_names
caret_shap_best[["X"]] <- sjlabelled::label_to_colnames(caret_shap_best[["X"]]) 

class(caret_shap_best)

dim(caret_shap_best$S)
dim(caret_shap_best$X)

colnames(caret_shap_best$S)
colnames(caret_shap_best$X)


## Plot SHAP values
### Bee plot
caret_shap_best_bee_plot <- caret_shap_best %>%
  shapviz::sv_importance(kind = "beeswarm"
                         , bee_width = 0.3
                         , bee_adjust = 0.5
                         , max_display = Inf #20L
                         , sort_features = TRUE
                         ) +
  theme(axis.text = element_text(size = 9))

print(caret_shap_best_bee_plot)


### Bar Plot
caret_shap_best_bar_plot <- caret_shap_best %>%
  shapviz::sv_importance(kind = "bar" #default
                         , fill = "dodgerblue3" #"#fca50a"
                         , bar_width = 2/3
                         , show_numbers = FALSE
                         , number_size = 3.2
                         , max_display = Inf #20L
                         , sort_features = TRUE
                         ) +
  theme_minimal(base_size = 12) +
  theme(axis.text = element_text(size = 9),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.minor.x = element_blank()
        ) +
  scale_x_continuous(expand = expansion(mult = c(0.005,0.05))
                     , n.breaks = 10
                     )

print(caret_shap_best_bar_plot)

### Waterfall plot
caret_shap_waterfall_plot <- caret_shap_best %>%
  shapviz::sv_waterfall(row_id = 10
                        , max_display = length(names(caret_shap_best[["X"]]))
                        )

### Dependence plots
caret_shap_dependence_plot <- sapply(names(caret_shap_best[["X"]]), function(x){
  nn <- x
  
  # patchwork object
  plot <- caret_shap_best %>%
    shapviz::sv_dependence(v = nn, share_y = TRUE
                           , color_var = nn #"auto", NULL, single variable
                           , show.legend = FALSE
                           ) #+
    #theme(legend.position = "none")
  
  # Wrap labels for categorical predictors
    if (
      is.factor(caret_shap_best[["X"]][[nn]]) ||
      is.character(caret_shap_best[["X"]][[nn]]) ||
      is.logical(caret_shap_best[["X"]][[nn]])
    ) {

      plot <- plot +
        scale_x_discrete(
          labels = function(x) stringr::str_wrap(x, width = 10)
        )

    }

    # Wrap x-axis title
    plot <- plot +
      labs(
        x = stringr::str_wrap(nn, width = 40)
      )

    return(plot)
  
}, simplify=FALSE)
  
caret_shap_dependence_plot_split <- split(
  caret_shap_dependence_plot,
  ceiling(seq_along(caret_shap_dependence_plot) / 4)
) 

caret_shap_dependence_plot_grids <- sapply(names(caret_shap_dependence_plot_split), function(x) {
  ggpubr::annotate_figure(
  ggpubr::ggarrange(
    plotlist = caret_shap_dependence_plot_split[[x]],
    ncol = 2,
    nrow = 2
  ),
  top = ""
  )
}, simplify = FALSE)


### Saving SHAP plots for best model
ggsave(plot=caret_shap_best_bee_plot, height = 7, width = 10.5,
       filename = paste0("caret_shap_best_model_bee_plot_",best_model_caret_df$label_acronym,"_"
                         ,best_model_caret_df$analysis_acronym,".png"),
       path = output_plots_Dir, bg='white'
       )  

ggsave(plot=caret_shap_best_bar_plot, height = 7, width = 10.5,
       filename = paste0("caret_shap_best_model_bar_plot_",best_model_caret_df$label_acronym,"_"
                         ,best_model_caret_df$analysis_acronym,".png"),
       path = output_plots_Dir, bg='white'
       )

ggsave(plot=caret_shap_waterfall_plot, height = 7, width = 10.5,
       filename = paste0("caret_shap_best_model_waterfall_plot_",best_model_caret_df$label_acronym,"_"
                         ,best_model_caret_df$analysis_acronym,".png"),
       path = output_plots_Dir, bg='white'
       )

for (i in seq(length(caret_shap_dependence_plot_grids))) {
  ggsave(plot=caret_shap_dependence_plot_grids[[i]], height = 7, width = 10.5,
         filename = paste0("caret_shap_best_model_dependence_plot_",names(caret_shap_dependence_plot_grids)[[i]], "_"
                           ,best_model_caret_df$label_acronym,"_"
                           ,best_model_caret_df$analysis_acronym,".png"),
         path = output_plots_Dir, bg='white')  
}

