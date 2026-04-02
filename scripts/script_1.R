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

#Create dataframe with aggregated country values based on sub-country data
df1 <- df %>% 
  group_by(Country, Average_years, Crop) %>% 
  summarise(
    across(
      .cols=where(is.numeric)&!matches("(_kg_ha$|t_ha$)"),
      .fns  = \(x) sum(x, na.rm = TRUE)
    )) %>% 
  mutate(Application_N_mineral_kg_ha=(Application_N_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha,
         Application_P2O5_mineral_kg_ha=(Application_P2O5_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha,
        Application_K2O_mineral_kg_ha=(Application_K2O_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha)

#Now compare average rates for on fertilized crop area based on weighted averages and see if they align
Note that Application_N_mineral_kg_ha is average for area that is fertilized. 
I can also estimate averages across all crop area to compare with previous surveys. 

df2 <- df
View(df)


View(df1)








#Tidy data

#See if multiplication of average application rates and areas of cropland fertilized give same total fertilizer
#application rates.
df <- df%>% 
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
View(df)
#visualise data
box_plot_N_kg_ha_by_crop_country <- ggplot(df, 
       aes(x=Country, y=Application_N_mineral_kg_ha)) +
  geom_boxplot()+
  facet_wrap(~Crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

#Save plot
ggsave("./results/box_plot_N_kg_ha_by_crop_country.jpg",box_plot_N_kg_ha_by_crop_country,
       width = 20, height = 30, units = "cm")

box_plot_P2O5_kg_ha_by_crop_country <- ggplot(df, 
                                           aes(x=Country, y=Application_P2O5_mineral_kg_ha))+
  geom_boxplot()+
  facet_wrap(~Crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

#Save plot
ggsave("./results/box_plot_P2O5_kg_ha_by_crop_country.jpg",box_plot_P2O5_kg_ha_by_crop_country,
       width = 20, height = 30, units = "cm")

box_plot_K2O_kg_ha_by_crop_country <- ggplot(df, 
                                           aes(x=Country, y=Application_K2O_mineral_kg_ha))+
  geom_boxplot()+
  facet_wrap(~Crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

#Save plot
ggsave("./results/box_plot_K2O_kg_ha_by_crop_country.jpg",box_plot_K2O_kg_ha_by_crop_country,
       width = 20, height = 30, units = "cm")



#Save final versions of csv files for public repository 


#Maybe merge with old FUBC datafiles? Have one format with country and region info available. 


