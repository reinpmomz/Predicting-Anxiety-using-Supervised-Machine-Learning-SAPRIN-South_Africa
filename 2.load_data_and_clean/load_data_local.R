library(dplyr)
library(forcats)
library(tibble)
library(janitor)
library(haven)
library(labelled)

## Reading data from local folder

data_files <- list.files(path = data_Dir, pattern = "^SAPRIN.MHD", full.names = FALSE)

df_list <- sapply(data_files, function(x){
  nn <- x
  data_subDir <- file.path(data_Dir, nn)
  data_subfiles <- list.files(path = data_subDir, full.names = FALSE)
  
  out <- sapply(data_subfiles, function(y){
    df_raw <- haven::read_dta(file.path(data_subDir, y))
    
    df <- df_raw %>%
      janitor::clean_names() %>%
      dplyr::mutate(dplyr::across(dplyr::where(haven::is.labelled), ~ haven::as_factor(.x)
                                  ) #converts only labelled columns to factors
                    )
  }, simplify=FALSE)
  
  # One dta file in each folder so we bind rows so output is a df instead of a list of df
  out_ <- dplyr::bind_rows(out)
  
  return(out_) 
  
}, simplify=FALSE)


### creating data dictionary
attribute_raw_list <- sapply(names(df_list), function(x){
  nn <- x
  
  df <- base::as.data.frame(labelled::look_for(df_list[[nn]], labels = TRUE, values = TRUE)) %>%
      dplyr::mutate(across(c(levels, value_labels), ~as.character(.x))
                    )
                    
  #df <- base::as.data.frame(labelled::generate_dictionary(df_list[[nn]], labels = TRUE, values = TRUE))%>%
  #dplyr::mutate(across(c(levels, value_labels), ~as.character(.x)))
  
}, simplify=FALSE)


### Saving data dictionary
writexl::write_xlsx(attribute_raw_list,
                   path = base::file.path(output_Dir, paste0("data_dictionary_raw.xlsx") )
                   )
