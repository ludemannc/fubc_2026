#Description:
#This takes raw data file and converts it into a format suitable for inclusion in a open repository. 

#Libraries
library(readr)
library(dplyr)
library(stringr)

#Upload data
df <- read_csv("data/raw/Mineral_Fertilizer_Use_By_Crop_Dataset.csv", 
                                                   col_types = cols(Yield_t_ha = col_number()))

#Tidy data
#Remove %'s in column headers with suffix "_pc" so that they can be converted to numeric. 
df1 <- df %>%
  mutate(across(contains("_pc"),
                ~ str_replace_all(., "%", "") %>%  as.numeric()))

#See if mutliplication of average application rates and areas of cropland fertilized give same total fertilizer
#application rates.

 






#Visualise data for potential outliers/errors
View(df1)


#Save final versions of csv files for public repository 


#Maybe merge with old FUBC datafiles? Have one format with country and region info available. 



