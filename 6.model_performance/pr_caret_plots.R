library(tidytext)
library(forcats)
library(dplyr)
library(ggplot2)
library(ggpubr)

working_directory
ggtheme_rank_plot()

## Caret Package PR AUC plots

### Independent
pr_caret_plots <-  sapply(unique(caret_pr_all_df$analysis_acronym), function(x){
  nn <- x
  df <- caret_pr_all_df %>%
    dplyr::filter(analysis_acronym == nn) %>%
    dplyr::arrange(desc(pr_auc_estimate), label_acronym, number) %>%
    dplyr::mutate(across(c(label_acronym, label_acronym_pr_auc), ~forcats::as_factor(.x))) 
  
  unique_models <- length(unique(df$label_acronym))
  
  plot <- if (nn == "NOS") {
    ggplot(df, aes(x=x_recall_estimate, y=y_precision_estimate, group = label_acronym)) +
      geom_line(colour = "red2") +
      geom_ribbon(aes(xmin=x_recall_lower, xmax=x_recall_upper, ymin=y_precision_lower, ymax=y_precision_upper), alpha = 0.2)
    } else if (nn == "RDS" | nn == "SCUT" | nn == "NEARMISS") {
      ggplot(df, aes(x=x_recall_estimate, y=y_precision_estimate, group = label_acronym)) +
        geom_line(colour = "blue2") +
        geom_ribbon(aes(xmin=x_recall_lower, xmax=x_recall_upper, ymin=y_precision_lower, ymax=y_precision_upper), alpha = 0.2)
      } else if (nn == "RUPS" | nn == "SMOTE" | nn == "ADASYN") { 
        ggplot(df, aes(x=x_recall_estimate, y=y_precision_estimate, group = label_acronym)) +
          geom_line(colour = "green3") +
          geom_ribbon(aes(xmin=x_recall_lower, xmax=x_recall_upper, ymin=y_precision_lower, ymax=y_precision_upper), alpha = 0.2) 
        }
  
  plot1 <- plot +
    scale_x_continuous(limits = c(0, 1), expand = expansion(mult = c(0.01,0.02))) +
    scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0.01,0.05))) +
    facet_wrap(analysis_acronym~label_acronym_pr_auc, scales="fixed", ncol = ceiling(unique_models/2), 
               labeller = labeller(.default = label_value, .multi_line = FALSE)) + 
    labs(y = NULL, x = NULL) + 
    theme(legend.position="none",
          axis.text.x = element_text(angle = 90, vjust = 0.5))
  
}, simplify=FALSE)

pr_caret_grid_plots <- ggpubr::annotate_figure(
  p = ggpubr::ggarrange(plotlist = pr_caret_plots,
                        ncol = 1,
                        nrow = NULL),
  top = NULL,
  left = text_grob("Precision", color = "black", face = "bold", size = 12, rot = 90),
  bottom = text_grob("Recall", color = "black", face = "bold", size = 12)
)

print(pr_caret_grid_plots)

ggsave(plot=pr_caret_grid_plots, height = 7, width = 13,
       filename = "caret_pr_plots.png", path = output_plots_Dir, bg='white')

### Combined
pr_caret_combined_plots <-  sapply(unique(caret_pr_all_df$analysis_acronym), function(x){
  nn <- x
  df <- caret_pr_all_df %>%
    dplyr::mutate(label_pr_auc_new = paste0(label_acronym, " (PR-AUC = ", pr_auc_estimate, ")")) %>%
    dplyr::filter(analysis_acronym == nn) %>%
    dplyr::arrange(desc(pr_auc_estimate), label_acronym, number) %>%
    dplyr::mutate(across(c(label_acronym, label_pr_auc_new), ~forcats::as_factor(.x)))
  
  plot <- ggplot(df, aes(x=x_recall_estimate, y=y_precision_estimate, colour = label_pr_auc_new)) +
    geom_line() +
    scale_x_continuous(limits = c(0, 1), expand = expansion(mult = c(0.01,0.02))
                       , n.breaks = 10
                       ) +
    scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0.01,0.03))
                       , n.breaks = 10
                       ) + 
    labs(y = NULL, x = NULL, title = nn) +
    theme(
      legend.position = c(0.70, 0.77),   # x, y in plot coordinates
      legend.background = element_rect(fill = fill_alpha("white", 0.2), colour = "grey"),
      legend.title = element_blank(),
      legend.text = element_text(size = 10),
      axis.text.y = element_text(angle = 0, lineheight = 0.6, size = 11),
      axis.text.x = element_text(angle = 0, lineheight = 0.6, size = 11)
    )
  
}, simplify=FALSE)

pr_caret_combined_grid_plots <- ggpubr::annotate_figure(
  p = ggpubr::ggarrange(plotlist = pr_caret_combined_plots,
                        ncol = NULL,
                        nrow = 1),
  top = NULL,
  left = text_grob("Precision", color = "black", face = "bold", size = 12, rot = 90),
  bottom = text_grob("Recall", color = "black", face = "bold", size = 12)
)

print(pr_caret_combined_grid_plots)

ggsave(plot=pr_caret_combined_grid_plots, height = 7.5, width = 13,
       filename = "caret_pr_combined_plots.png", path = output_plots_Dir, bg='white')


