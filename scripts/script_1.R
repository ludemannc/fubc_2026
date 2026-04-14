#Description:
#This takes raw data file and converts it into a format suitable for inclusion in a open repository. 

#Libraries
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(readxl)

#Set options and filtering limitations to data
options(scipen = 999) #Do not have values in scientific format

#Upload data
#Data digitised by Fernando Coello in 1970s and 1980s (previously not digitised in FUBC DRYAD)
FUBC_IFDC <- read_excel("data/raw/Fertilizer_UseByCrop_IFDC.xlsx", 
                                        col_types = c("text", "numeric", "text", 
                                                      "numeric", "text", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "text", "text"))
#Data from FUBC DRYAD
FUBC_Ludemann <- read_csv("data/raw/FUBC_1_to_9_data.csv")

#New Survey data from IFA
FUBC_IFA_2026 <- read_csv("data/raw/Mineral_Fertilizer_Use_By_Crop_Dataset.csv", 
               col_types = cols(Yield_t_ha = col_number()))

#Standardise column names and units etc so they adhere to FUBC DRYAD style
FUBC_IFDC<- FUBC_IFDC %>% 
  rename(Original_country=area_name, 
         Original_year=year,
         Original_crop=crop, 
         Yield_kg_ha=yield,
         Crop_area_ha=Harvested_Area, 
         Crop_area_fertilized_ha=area_fertilized, 
         N_rate_kg_ha=N_rate,
         P2O5_rate_kg_ha=P2O5_rate,
         K2O_rate_kg_ha=K2O_rate,
         Aver_N_rate_kg_ha=N_avg_app,
         Aver_P2O5_rate_kg_ha=P2O5_avg_app,
         Aver_K2O_rate_kg_ha=K2O_avg_app, 
         N_pc_fert=N_perc_area,
         P2O5_pc_fert=P2O5_perc_area,
         K2O_pc_fert=K2O_perc_area, 
         N_P2O5_K2O_pc_fert=perc_area) %>% 
  mutate(N_k_t=N_total/1000, #mt in report assumes to represent metric tonnes
         P2O5_k_t=P2O5_total/1000,
         K2O_k_t=K2O_total/1000,
         N_P2O5_K2O_k_t=N_k_t+P2O5_k_t+K2O_k_t,
         Aver_N_P2O5_K2O_rate_kg_ha=Aver_N_rate_kg_ha+Aver_P2O5_rate_kg_ha+Aver_K2O_rate_kg_ha, 
         ) %>% 
  select(-N_total, -P2O5_total, -K2O_total, -NPK_total, -...17)
     
FUBC_IFA_2026 <- FUBC_IFA_2026 %>% 
  rename(Original_country=Country,
         Original_crop=Crop, 
         Original_year=Average_years, 
         Crop_area_ha=Crop_Area_ha, 
         N_rate_kg_ha=Application_N_mineral_kg_ha,
         P2O5_rate_kg_ha=Application_P2O5_mineral_kg_ha,
         K2O_rate_kg_ha=Application_K2O_mineral_kg_ha,
         Crop_area_fertilized_ha=Crop_Area_receiving_mineral_fertilizer_ha) %>% 
  mutate(Yield_kg_ha=Yield_t_ha*1000, 
         N_k_t=Application_N_mineral_t/1000, #mt in report assumes to represent metric tonnes
         P2O5_k_t=Application_P2O5_mineral_t/1000,
         K2O_k_t=Application_K2O_mineral_t/1000,
         N_P2O5_K2O_k_t=N_k_t+P2O5_k_t+K2O_k_t) %>% 
  select(-Yield_t_ha, 
         -Application_N_mineral_t,
         -Application_P2O5_mineral_t, 
         -Application_K2O_mineral_t)

FUBC_IFA_2026_country_level <- FUBC_IFA_2026%>% 
  select(Original_country, Original_crop, Original_year,
         Crop_area_ha,Crop_area_fertilized_ha,Crop_Area_receiving_organic_only_fertilizer_ha,
         Crop_area_fertilized_ha,Crop_Area_receiving_organic_only_fertilizer_ha,
         Crop_Area_receiving_no_fertilizer_ha,
         N_k_t,P2O5_k_t,K2O_k_t,N_P2O5_K2O_k_t ) %>% 
  group_by(Original_country, Original_crop, Original_year) %>% 
  summarise(Crop_area_ha=sum( Crop_area_ha, na.rm=TRUE),
            Crop_area_fertilized_ha=sum( Crop_area_fertilized_ha, na.rm=TRUE),
            Crop_Area_receiving_organic_only_fertilizer_ha=sum( Crop_Area_receiving_organic_only_fertilizer_ha, na.rm=TRUE),
            Crop_area_fertilized_ha=sum( Crop_area_fertilized_ha, na.rm=TRUE),
            Crop_Area_receiving_organic_only_fertilizer_ha=sum( Crop_Area_receiving_organic_only_fertilizer_ha, na.rm=TRUE),
            Crop_Area_receiving_no_fertilizer_ha=sum( Crop_Area_receiving_no_fertilizer_ha, na.rm=TRUE),
            N_k_t=sum( N_k_t, na.rm=TRUE),
            P2O5_k_t=sum( P2O5_k_t, na.rm=TRUE),
            K2O_k_t=sum( K2O_k_t, na.rm=TRUE),
            N_P2O5_K2O_k_t=sum( N_P2O5_K2O_k_t, na.rm=TRUE)) %>% 
  mutate(N_rate_kg_ha=(N_k_t*1000000)/Crop_area_fertilized_ha, 
         P2O5_rate_kg_ha=(P2O5_k_t*1000000)/Crop_area_fertilized_ha,
         K2O_rate_kg_ha=(K2O_k_t*1000000)/Crop_area_fertilized_ha,
         N_P2O5_K2O_rate_kg_ha=(N_rate_kg_ha+P2O5_rate_kg_ha)+K2O_rate_kg_ha,
         Aver_N_rate_kg_ha=(N_k_t*1000000)/Crop_area_ha,
         Aver_P2O5_rate_kg_ha=(P2O5_k_t*1000000)/Crop_area_ha,
         Aver_K2O_rate_kg_ha=(K2O_k_t*1000000)/Crop_area_ha,
         Aver_N_P2O5_K2O_rate_kg_ha=Aver_N_rate_kg_ha+Aver_K2O_rate_kg_ha+Aver_K2O_rate_kg_ha, 
         Source="IFA", 
         Website="https://ifastat.org/")


FUBC_IFA_2026_area_production_yield <- FUBC_IFA_2026%>% 
  mutate(Production_kg=Crop_area_ha*Yield_kg_ha) %>% 
  group_by(Original_country, Original_crop, Original_year) %>% 
  summarise(Production_kg=sum(Production_kg, na.rm=TRUE), 
            Crop_area_ha=sum(Crop_area_ha, na.rm=TRUE)) %>% 
  mutate(Yield_kg_ha=Production_kg/Crop_area_ha)

FUBC_IFA_2026_country_level <- merge(FUBC_IFA_2026_country_level, 
                                     FUBC_IFA_2026_area_production_yield,
                                     by.x=c("Original_country","Original_crop", "Original_year","Crop_area_ha"),
                                     by.y=c("Original_country","Original_crop", "Original_year","Crop_area_ha"))


#Create dataframe of Source and websites for each FUBC report from Ludemann et al (DRYAD)
FUBC_Ludemann_refs <- data.frame(
FUBC_report_number = c(1,2,3,4,5,6,7,8,9),
Source = c("FAO_1992","FAO_1994","FAO_1996","FAO_1999","FAO_2002","Heffer_2009","Heffer_2013","Heffer_2017","Ludemann_2022"),
Website = c("https://doi.org/10.5061/dryad.2rbnzs7qh","https://doi.org/10.5061/dryad.2rbnzs7qh","https://doi.org/10.5061/dryad.2rbnzs7qh",
             "https://doi.org/10.5061/dryad.2rbnzs7qh","https://doi.org/10.5061/dryad.2rbnzs7qh","https://doi.org/10.5061/dryad.2rbnzs7qh",
             "https://doi.org/10.5061/dryad.2rbnzs7qh","https://doi.org/10.5061/dryad.2rbnzs7qh","https://doi.org/10.5061/dryad.2rbnzs7qh"))

#Tidy FUBC_Ludemann dataframe
FUBC_Ludemann <- FUBC_Ludemann %>% 
  rename(Original_country=Original_country_name_in_FUBC_report, 
         Original_year=Year,
         Original_crop=Crop) %>% 
  mutate(Crop_area_ha=Crop_area_k_ha*1000) %>% 
  select(-Crop_area_k_ha) 

FUBC_Ludemann <-merge(FUBC_Ludemann,
                      FUBC_Ludemann_refs, 
                      by.x=c("FUBC_report_number"), 
                      by.y=c("FUBC_report_number"))

#Remove unnecessary columns
FUBC_Ludemann <-select(FUBC_Ludemann, 
                       -Year_FUBC_publication,
                       -FUBC_report_number, 
                       -Country)

#Set dataframe with ordering of columns of interest
Combined_FUBC <- data.frame(Original_country="",
                            Original_year="", 
                            Original_crop="",
                            Crop_area_ha="",
                            Yield_kg_ha="",
                            Crop_
                            )
View(Combined_FUBC)




colnames(FUBC_IFDC)
colnames(FUBC_Ludemann)
colnames(FUBC_IFA_2026_country_level)

FUBC_IFA_2026_country_level




Add to all data to a wide csv file with extra pcs for  organic, no fertilizer etc from 2026 survey and put as NAs for the older ones. 









#Turn into format that was agreed upon by Coello, Ludemann and Ray


#Create dataframe with aggregated country values based on sub-country data

View(df)

df1 <- df %>% 
  group_by(Country, Average_years, Crop) %>% 
  summarise(
    across(
      .cols=where(is.numeric),
      .fns  = \(x) sum(x, na.rm = TRUE)
    )) %>% 
  ungroup() %>% 
  mutate(Application_N_mineral_kg_ha=(Application_N_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha,
         Application_P2O5_mineral_kg_ha=(Application_P2O5_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha,
         Application_K2O_mineral_kg_ha=(Application_K2O_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha)


View(df1)


df1 <- df %>% 
  group_by(Country, Average_years, Crop) %>% 
  summarise(
    across(
      .cols=where(is.numeric)&!matches("(_kg_ha$|t_ha$)"),
      .fns  = \(x) sum(x, na.rm = TRUE)
    )) %>% 
  ungroup() %>% 
  mutate(Application_N_mineral_kg_ha=(Application_N_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha,
         Application_P2O5_mineral_kg_ha=(Application_P2O5_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha,
        Application_K2O_mineral_kg_ha=(Application_K2O_mineral_t*1000)/Crop_Area_receiving_mineral_fertilizer_ha)


View(df1)

summarise(
  across(
    where(is.numeric) - matches("(_kg_ha$|t_ha$)"),
    ~ sum(.x, na.rm = TRUE)
  )
)

View(df1)


#Now compare average rates for on fertilized crop area based on weighted averages and see if they align
#Multiply her ha fertilizer application rates by Crop areas to see if totals are close to those from df1. Differences? 
#Then something is awry. 


#Get total areas by crop and country
#Get total crop areas_ha for each crop for each country incl Imp and Perm Grass
#Make this a column in df2 so that the average application rates can be multiplied by area and then divided by 


df2 <- select(df1, Country, Average_years, Crop, Crop_Area_ha, )

View(df2)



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


