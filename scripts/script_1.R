#Description:
#This takes raw data file and converts it into a format suitable for inclusion in a open repository. 

#Libraries
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)

#Set options and filtering limitations to data
options(scipen = 999) #Do not have values in scientific format


#Upload data
df <- read_csv("data/raw/Mineral_Fertilizer_Use_By_Crop_Dataset.csv", 
                                                   col_types = cols(Yield_t_ha = col_number()))

#Tidy data
#Remove %'s in column headers with suffix "_pc" so that they can be converted to numeric. 
df1 <- df %>%
  mutate(across(contains("_pc"),
                ~ str_replace_all(., "%", "") %>%  as.numeric()))

#See if multiplication of average application rates and areas of cropland fertilized give same total fertilizer
#application rates.
df1 <- df1 %>% 
  mutate(Test_Crop_Area_receiving_mineral_fertilizer_ha=Crop_Area_ha-(Crop_Area_receiving_organic_only_fertilizer_ha+Crop_Area_receiving_no_fertilizer_ha), 
         Delta_Crop_Area_receiving_mineral_fertilizer_ha=Test_Crop_Area_receiving_mineral_fertilizer_ha-Crop_Area_receiving_mineral_fertilizer_ha, 
         Test_Application_N_mineral_t=Crop_Area_receiving_mineral_fertilizer_ha*Application_N_mineral_kg_ha/1000, 
         Test_Application_P2O5_mineral_t=Crop_Area_receiving_mineral_fertilizer_ha*Application_P2O5_mineral_kg_ha/1000, 
         Test_Application_K2O_mineral_t=Crop_Area_receiving_mineral_fertilizer_ha*Application_K2O_mineral_kg_ha/1000, 
         Delta_Application_N_mineral_t=Test_Application_N_mineral_t-Application_N_mineral_t, 
         Delta_Application_P2O5_mineral_t=Test_Application_P2O5_mineral_t-Application_P2O5_mineral_t, 
         Delta_Application_K2O_mineral_t=Test_Application_K2O_mineral_t-Application_K2O_mineral_t, 
         Delta_Application_N_mineral_t=(Delta_Application_N_mineral_t/Application_N_mineral_t)*100,
         Delta_Application_P2O5_mineral_t=(Delta_Application_P2O5_mineral_t/Application_P2O5_mineral_t)*100,
         Delta_Application_K2O_mineral_t=(Delta_Application_K2O_mineral_t/Application_K2O_mineral_t)*100)

#visualise data
box_plot_N_kg_ha_by_crop_country <- ggplot(df1, 
       aes(x=Country, y=Application_N_mineral_kg_ha))+
  geom_boxplot()+
  facet_wrap(~Crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

#Save plot
ggsave("./results/box_plot_N_kg_ha_by_crop_country.jpg",box_plot_N_kg_ha_by_crop_country,
       width = 20, height = 30, units = "cm")

box_plot_P2O5_kg_ha_by_crop_country <- ggplot(df1, 
                                           aes(x=Country, y=Application_P2O5_mineral_kg_ha))+
  geom_boxplot()+
  facet_wrap(~Crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

#Save plot
ggsave("./results/box_plot_P2O5_kg_ha_by_crop_country.jpg",box_plot_P2O5_kg_ha_by_crop_country,
       width = 20, height = 30, units = "cm")

box_plot_K2O_kg_ha_by_crop_country <- ggplot(df1, 
                                           aes(x=Country, y=Application_K2O_mineral_kg_ha))+
  geom_boxplot()+
  facet_wrap(~Crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

#Save plot
ggsave("./results/box_plot_K2O_kg_ha_by_crop_country.jpg",box_plot_K2O_kg_ha_by_crop_country,
       width = 20, height = 30, units = "cm")



#Save final versions of csv files for public repository 


#Maybe merge with old FUBC datafiles? Have one format with country and region info available. 



