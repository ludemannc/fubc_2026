#This function converts character year info from the FUBC dataset FUBC_1_to_9.csv
#(https://datadryad.org/dataset/doi:10.5061/dryad.2rbnzs7qh) into the closest numeric year
#e.g. #df <- fubc_year_converter (fubc, fubc$Year) 
library(dplyr)
library(stringr)

fubc_year_converter <- function (df,Year){
  df <- df %>%
    mutate(Year = case_when(
      str_detect(Year, regex("1991/92", ignore_case=TRUE)) ~ "1991",
      str_detect(Year, regex("1990/91", ignore_case=TRUE)) ~ "1990",
      str_detect(Year, regex("1992/93", ignore_case=TRUE)) ~ "1992",
      str_detect(Year, regex("1999/2000", ignore_case=TRUE)) ~ "1999",
      str_detect(Year, regex("1998/99", ignore_case=TRUE)) ~ "1998",
      str_detect(Year, regex("1989/90", ignore_case=TRUE)) ~ "1989",
      str_detect(Year, regex("1997-98", ignore_case=TRUE)) ~ "1997",
      TRUE ~ Year)) %>% 
    mutate(Year=as.numeric(Year))
  return(df)      
}