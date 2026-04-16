#This function converts character year info from combined FUBC data
# into the closest numeric year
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
      str_detect(Year, regex("2021-2023", ignore_case=TRUE)) ~ "2022",
      str_detect(Year, regex("2019-2021", ignore_case=TRUE)) ~ "2020",
      str_detect(Year, regex("2020-2022", ignore_case=TRUE)) ~ "2021",
      TRUE ~ Year)) %>% 
    mutate(Year=as.numeric(Year)) 
  return(df)      
}