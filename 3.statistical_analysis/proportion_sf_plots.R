library(dplyr)
library(stringr)
library(forcats)
library(tidyr)
library(survey)
library(labelled)
library(ggplot2)
library(ggrepel)
library(sf)
library(gtsummary)


## Load shape files from local folder
#scales::show_col(scales::hue_pal(direction=-1)(10))
#"#FEE0D2", "#FC9272", "#DE2D26"

sf_data_files <- list.files(path = data_Dir, pattern = "district_shapefile$", full.names = FALSE)

sf_data_shape_files <- list.files(path = base::file.path(data_Dir, sf_data_files), pattern = ".shp$", full.names = TRUE)

south_africa_map_df <- sf::read_sf(sf_data_shape_files) %>%
  dplyr::mutate(ADM1_EN = if_else(ADM1_EN == "Nothern Cape", "Northern Cape", ADM1_EN)
                )

## Proportion of Anxiety per HDSS

anxiety_by_stats <- 
  categorical_inferential_table(df = df_analysis,
                                by_vars = outcome_vars , 
                                percent = "row",
                                overall = FALSE,
                                flex_table = FALSE,
                                ci=FALSE,
                                p_value = FALSE,
                                include_vars = c("node_id")
                                )[[1]] %>%
  gtsummary::as_tibble() %>%
  janitor::clean_names() %>%
  dplyr::select(variables, contains(c("yes_"))) %>%
  dplyr::rename_with( ~ gsub("_[0-9]+$", "", .x), contains(c("yes_"))
                      ) %>%
  dplyr::mutate(across(contains(c("yes_")), ~gsub("%", "", .x))
                ,variables = gsub("_", "", variables)
                ,overall_p = as.numeric(str_extract(yes_n, "(?<=\\().*?(?=\\))")) #extract a string in between ()
                ) %>%
  tidyr::drop_na(overall_p) %>%
  dplyr::select(variables, overall_p)


# Custom function for labeling longitude/latitude with ° and direction
label_degree <- function(x, type = "lon") {
  deg <- paste0(abs(x), "°", ifelse(type == "lon",
                                    ifelse(x > 0, "E", "W"),
                                    ifelse(x > 0, "N", "S")))
  return(deg)
}

proportion_sf_plot <- dplyr::bind_rows(anxiety_by_stats
                                       ) %>%
  dplyr::left_join(hdss_location_df %>% dplyr::select(saprin_hdss, district)
                   , by = c("variables" = "saprin_hdss")
                   ) %>%
  dplyr::right_join(south_africa_map_df,
                    by = c("district" = "ADM2_EN")
                    ) %>%
  ggplot(aes(geometry = geometry)) + 
  geom_sf(aes(fill = overall_p)) +
  #geom_sf_text(aes(label = district), size = 2.5, color = "black", fontface = "bold"
  #             , check_overlap = TRUE
  #             , position = "nudge" #nudge, jitter, dodge, stack, identity, jitterdodge
  #             )+
  ggrepel::geom_text_repel(aes(label = district, geometry = geometry),
                           stat = "sf_coordinates", #"sf_coordinates", identity
                           size = 2.5,
                           color = "black",
                           fontface = "bold",
                           point.size = NA , #Repel just the labels and totally ignore the data points
                           min.segment.length = 0.1,   # 0-Draw all line segments >0 -Omit short line segments
                           max.overlaps = Inf        # Force all district labels to display
                           ) +
  scale_x_continuous(labels = function(x) label_degree(x, "lon"), n.breaks = 7) +
  scale_y_continuous(labels = function(x) label_degree(x, "lat")) +
  scale_fill_continuous(palette = c("greenyellow", "yellow", "red")
                        , na.value = "grey50"
                        ) + 
  labs(fill = "Prevalence (%)", x = "Longitude", y = "Latitude"
       , caption = "Shape File Source: South African Municipal Demarcation Board"
       ) +
  theme_grey() +
  theme( legend.position="right" #bottom, top
         , strip.text = element_text(colour = "black", face = "bold" )
         ,axis.text = element_text(size = 7)
         , panel.border = element_rect(colour = "grey", fill = NA, linewidth = 0.8)
         )
  
#print(proportion_sf_plot)

# Save the plot
ggsave(plot=proportion_sf_plot, height = 7, width = 9,
       filename = "anxiety_proportion_sf_plot.png", path = output_plots_Dir, bg='white')


