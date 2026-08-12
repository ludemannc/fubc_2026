#Description:
#This takes raw fertilizer use by crop data and converts it into a format suitable for inclusion in an open repository. 

#Libraries
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(readxl)
library(countrycode)
library(ggpmisc)
library(tidyverse)
library(stringi)

#Functions
source("./scripts/functions/FUBC_to_UNFAO_crop_names.R")
source("./scripts/functions/fubc_year_converter.R")

#Set options and filtering limitations to data
options(scipen = 999) #Do not have values in scientific format

#Upload data
#Data from FAOSTAT: https://www.fao.org/faostat/en/#data/QCL Bulk Downloads>All Data Normalised> No flags
FAOSTAT<- read_csv("data/raw/Production_Crops_Livestock_E_All_Data_NOFLAG.csv")
FAOSTAT<-select(FAOSTAT, 
                -`Area Code`,
                -`Area Code (M49)`,
                -`Item Code (CPC)`,
                -`Element Code`,
                -`Item Code`) %>% 
  filter(Unit=="ha") %>% 
  pivot_longer(cols=-c(Area, Item, Element, Unit)) %>% 
  mutate(name = as.numeric(sub("^Y", "", name))) %>% 
  mutate(ISO3_code=countrycode::countrycode(Area,origin="country.name", destination="iso3c")) %>% 
  rename(Year=name, UN_crop_area_ha=value) %>% 
  select(-Element, -Unit, -Area) %>% 
  filter(!is.na(ISO3_code))

#Data from 1970s and 1980s digitised by Fernando Coello (previously not digitised in FUBC DRYAD)
FUBC_IFDC <- read_excel("data/raw/Fertilizer_UseByCrop_IFDC.xlsx", 
                                        col_types = c("text", "numeric", "text", 
                                                      "numeric", "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "numeric", 
                                                      "numeric", "numeric", "text", "text"))


#Data from FUBC DRYAD
FUBC_Ludemann <- read.csv("data/raw/FUBC_1_to_9_data.csv",header = TRUE, fileEncoding = "UTF-8")

#New Survey data from IFA
FUBC_IFA_2026 <- read_csv("data/raw/Mineral_Fertilizer_Use_By_Crop_Dataset_V2.csv", 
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
         Original_sub_country_region=Subregion,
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

IFA_source_2026 <- "IFA_2026"
IFA_website_2026 <-   "https://ifastat.org/"

FUBC_IFA_2026_country_level <- FUBC_IFA_2026%>% 
  select(Original_country, Original_crop, Original_year,
         Crop_area_ha,Crop_area_fertilized_ha,Crop_Area_receiving_organic_only_fertilizer_ha,
         Crop_area_fertilized_ha,Crop_Area_receiving_organic_only_fertilizer_ha,
         Crop_Area_receiving_no_fertilizer_ha,
         N_k_t,P2O5_k_t,K2O_k_t,N_P2O5_K2O_k_t ) %>% 
  group_by(Original_country, Original_crop, Original_year) %>% 
  summarise(Crop_area_ha=sum( Crop_area_ha, na.rm=TRUE),
            Crop_area_fertilized_ha=sum( Crop_area_fertilized_ha, na.rm=TRUE),
            Crop_area_receiving_organic_only_fertilizer_ha=sum( Crop_Area_receiving_organic_only_fertilizer_ha, na.rm=TRUE),
            Crop_area_fertilized_ha=sum( Crop_area_fertilized_ha, na.rm=TRUE),
           # Crop_area_receiving_organic_only_fertilizer_ha=sum( Crop_Area_receiving_organic_only_fertilizer_ha, na.rm=TRUE),
            Crop_area_receiving_no_fertilizer_ha=sum( Crop_Area_receiving_no_fertilizer_ha, na.rm=TRUE),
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
         Source=IFA_source_2026, 
         Website=IFA_website_2026)


FUBC_IFA_2026_area_production_yield <- FUBC_IFA_2026%>% 
  mutate(Production_kg=Crop_area_ha*Yield_kg_ha) %>% 
  group_by(Original_country, Original_crop, Original_year) %>% 
  summarise(Production_kg=sum(Production_kg, na.rm=TRUE), 
            Crop_area_ha=sum(Crop_area_ha, na.rm=TRUE)) %>% 
  mutate(Yield_kg_ha=Production_kg/Crop_area_ha)

FUBC_IFA_2026_country_level <- merge(FUBC_IFA_2026_country_level, 
                                     FUBC_IFA_2026_area_production_yield,
                                     by.x=c("Original_country","Original_crop", "Original_year","Crop_area_ha"),
                                     by.y=c("Original_country","Original_crop", "Original_year","Crop_area_ha")) %>% 
  select(-Production_kg)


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
  select(-Crop_area_k_ha, -Region_IFA, -ISO3_code) 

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
                            Crop_area_ha=NA_real_,
                            Crop_area_fertilized_ha=NA_real_,
                            Crop_area_receiving_no_fertilizer_ha=NA_real_,
                            Crop_area_receiving_organic_only_fertilizer_ha=NA_real_,
                            Yield_kg_ha=NA_real_,
                            N_k_t=NA_real_,
                           P2O5_k_t=NA_real_,
                           K2O_k_t=NA_real_,
                           N_P2O5_K2O_k_t=NA_real_,
                           N_rate_kg_ha=NA_real_,
                           P2O5_rate_kg_ha=NA_real_,
                           K2O_rate_kg_ha=NA_real_,
                           N_P2O5_K2O_rate_kg_ha=NA_real_,
                           N_pc_fert=NA_real_,
                           P2O5_pc_fert=NA_real_,
                           K2O_pc_fert=NA_real_,
                           N_P2O5_K2O_pc_fert=NA_real_,
                           Aver_N_rate_kg_ha=NA_real_,
                           Aver_P2O5_rate_kg_ha=NA_real_,
                           Aver_K2O_rate_kg_ha=NA_real_,
                           Aver_N_P2O5_K2O_rate_kg_ha=NA_real_,
                            Source="",
                            Website="")

#Set columns in each dataframe to same format so they can be added together. 
FUBC_IFDC$Original_year <- as.character(FUBC_IFDC$Original_year)


#Combine all dataframes into one
Combined_FUBC <- bind_rows(Combined_FUBC, 
                        FUBC_IFDC) 

Combined_FUBC <- Combined_FUBC[-1, ] #Remove first row

Combined_FUBC <- bind_rows(Combined_FUBC, 
                           FUBC_Ludemann) 

Combined_FUBC <- bind_rows(Combined_FUBC, 
                           FUBC_IFA_2026_country_level) 

#Add UN country names and ISO3 codes (fill gaps for ambiguous countries)
Combined_FUBC <- Combined_FUBC %>% 
  mutate(ISO3_code=countrycode::countrycode(Original_country,origin="country.name", destination="iso3c"), 
         UN_country=countrycode::countrycode(ISO3_code, origin="iso3c", destination="country.name"),
         ISO3_code = if_else(Original_country == "Central Africa Republic", "CAF", ISO3_code), #https://www.iban.com/country-codes
         UN_country = if_else(Original_country == "Central Africa Republic", "Central Africa Republic", UN_country), #https://www.iban.com/country-codes
         UN_country = if_else(Original_country == "People's Democratic Republic of Yemen", "People's Democratic Republic of Yemen", UN_country),
         ISO3_code = if_else(Original_country == "People's Democratic Republic of Yemen", "YDYE", ISO3_code), #https://www.iso.org/glossary-for-iso-3166.html
         UN_country = if_else(Original_country == "Yemen Arab Republic", "Yemen Arab Republic", UN_country),
         ISO3_code = if_else(Original_country == "Yemen Arab Republic", "YEM", ISO3_code) #https://www.iso.org/glossary-for-iso-3166.html
         ) %>% relocate( UN_country,ISO3_code, .before = Original_country) 

#################################################################
#Check that all codes have been attributed to Original_country
# A <- select(Combined_FUBC,
#             Original_country,
#             UN_country,
#             ISO3_code) %>% unique()
# 
# View(A)
#################################################################

#Create column with UN standardised crop names
Combined_FUBC <- FUBC_to_UNFAO_crop_names(Combined_FUBC, Combined_FUBC$Original_crop) %>% 
  relocate( UN_crop, .before = Crop_area_ha) 

#Create column with numeric Year based on character information
Combined_FUBC_wide <- fubc_year_converter (Combined_FUBC, Combined_FUBC$Original_year)%>% 
  relocate( Year, .after = Original_year)  %>%  mutate(
  Original_sub_country_region="") %>% 
  relocate(Original_sub_country_region, .after = Original_country) 

#Add season column as future fubc data may differentiate results by season within a year
Combined_FUBC_wide <- Combined_FUBC_wide %>% 
  mutate(Season=NA) %>% 
  relocate(Season, .before = Original_crop)%>% 
  mutate(Note="") #Create column with note to add important information.

Note_agribenchmark <- "Survey data were collected for crops species to represent at least 70% of total field crop area for each country and at least 70% of national total mineral nitrogen fertilizer use with some allowance for crops that use a particularly high share of phorphorus/and/or potassium, but low use of nitrogen, such as soybeans. Therefore while results from the sub-country level survey when aggregated to a country level may reflect national average application rates (kg per hectare) of mineral fertilizer, this may not be the case for percentage areas fertilized, total fertilizer use or total crop area data."

Combined_FUBC_wide <- Combined_FUBC_wide %>%
  mutate(Note = if_else(Original_year %in% c("2019-2021", "2020-2022", "2021-2023"),Note_agribenchmark,
                        Note))

#Add FAO_Crop_area_ha data column to show the extent to which survey data represents total areas. 
Combined_FUBC_wide <- merge(Combined_FUBC_wide, 
                            FAOSTAT, 
                            all.x=T,
                            by.x=c("ISO3_code", "Year", "UN_crop"), 
                            by.y=c("ISO3_code", "Year", "Item"))  


#Order for reporting
Combined_FUBC_wide <- Combined_FUBC_wide %>% 
  arrange(Year, UN_country,UN_crop,Season  ) %>% 
  mutate(IFA_survey_area_divided_by_UN_area=Crop_area_ha/UN_crop_area_ha) #%>%  #Add check to see how different IFA and FAO survey areas are and show combinations with greatest differences

#Filter to combinations with most differences in crop areas between IFA and FAO crop area (note that IFA differentiates by within crop types e.g. spring barley so the FAO areas may not fully align)
# Combined_FUBC_wide1 <- Combined_FUBC_wide %>%
#   filter(UN_crop_area_ha>10000) %>%
#   filter(IFA_survey_area_divided_by_UN_area < 0.5 | IFA_survey_area_divided_by_UN_area > 2)
# View(Combined_FUBC_wide1)

#Select order of columns for reporting
Combined_FUBC_wide <- Combined_FUBC_wide %>% select(
  Year, Original_year, Season,ISO3_code, UN_country, Original_country, 
  UN_crop, Original_crop, Crop_area_ha, Crop_area_fertilized_ha, 
  Crop_area_receiving_no_fertilizer_ha, Crop_area_receiving_organic_only_fertilizer_ha, 
  Yield_kg_ha, N_k_t, P2O5_k_t, K2O_k_t, N_P2O5_K2O_k_t, 
  N_rate_kg_ha, P2O5_rate_kg_ha, K2O_rate_kg_ha, N_P2O5_K2O_rate_kg_ha, 
  N_pc_fert, P2O5_pc_fert, K2O_pc_fert, N_P2O5_K2O_pc_fert, 
  Aver_N_rate_kg_ha, Aver_P2O5_rate_kg_ha, Aver_K2O_rate_kg_ha, Aver_N_P2O5_K2O_rate_kg_ha,
  Source, Website, Note, UN_crop_area_ha,IFA_survey_area_divided_by_UN_area) %>% 
  mutate(Season=as.character(Season))

write.csv(Combined_FUBC_wide,  "./data/tidy/Latest_combined_country_level_fubc_with_UN_crop_areas.csv",  row.names = FALSE,  fileEncoding = "UTF-8")

#Remove UN crop area info
Combined_FUBC_wide <- Combined_FUBC_wide %>% 
  select(-UN_crop_area_ha,
         -IFA_survey_area_divided_by_UN_area)

write.csv(Combined_FUBC_wide,  "./data/tidy/Latest_combined_country_level_fubc.csv",  row.names = FALSE,  fileEncoding = "UTF-8")


##############################################################################################################################
#Create df to highlight Original_crop combinations that are not converted to UN_crop using IFA_survey_to_UNFAO_crop_names
# lookup_table_fubc_fao_crop_names <- Combined_FUBC %>%
#   select(Original_crop,UN_crop) %>% filter(is.na(UN_crop)) %>%
#   unique()
# write.csv(lookup_table_fubc_fao_crop_names,"./data/tidy/lookup_table_fubc_fao_crop_names.csv",row.names= FALSE)
# View(lookup_table_fao_crop_names)
# lookup_table_fao_crop_names <- Combined_FUBC %>%
#   select(Original_crop,UN_crop) %>% filter(!is.na(UN_crop)) %>%
#   unique()
# write.csv(lookup_table_fao_crop_names,"./data/tidy/lookup_table_fao_crop_names.csv",row.names= FALSE)

##############################################################################################################################
#Put Sub-country data into wide format
FUBC_combined_sub_country_wide <-FUBC_IFA_2026 %>% 
  rename(Crop_area_receiving_organic_only_fertilizer_ha=Crop_Area_receiving_organic_only_fertilizer_ha, 
         Crop_area_receiving_no_fertilizer_pc=Crop_Area_receiving_no_fertilizer_pc,
         Crop_area_receiving_no_fertilizer_ha=Crop_Area_receiving_no_fertilizer_ha) %>% 
  mutate(ISO3_code=countrycode::countrycode(Original_country,origin="country.name", destination="iso3c"), 
         UN_country=countrycode::countrycode(ISO3_code, origin="iso3c", destination="country.name")) 

#Create column with UN crop names
FUBC_combined_sub_country_wide <- FUBC_to_UNFAO_crop_names(FUBC_combined_sub_country_wide, FUBC_combined_sub_country_wide$Original_crop) 

#Create column with numeric Year based on character information
FUBC_combined_sub_country_wide <- fubc_year_converter (FUBC_combined_sub_country_wide, FUBC_combined_sub_country_wide$Original_year)

#Add calculated columns
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% mutate(
  N_P2O5_K2O_rate_kg_ha=N_rate_kg_ha+P2O5_rate_kg_ha+K2O_rate_kg_ha,      
  Aver_N_rate_kg_ha=(N_k_t*1000000)/Crop_area_ha,
  Aver_P2O5_rate_kg_ha=(P2O5_k_t*1000000)/Crop_area_ha,
  Aver_K2O_rate_kg_ha=(K2O_k_t*1000000)/Crop_area_ha,
  Aver_N_P2O5_K2O_rate_kg_ha=(N_P2O5_K2O_k_t*1000000)/Crop_area_ha,
  Source=IFA_source_2026, 
  Website=IFA_website_2026) 

#Select columns of interest in same order as Combined_FUBC_wide
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% select(
  UN_country, ISO3_code,
  Original_country,
  Original_sub_country_region,
  Original_year, Year,
  Original_crop, UN_crop,
  Utilized_Agricultural_Area_of_region_ha,
  Field_Crop_Area_of_region_ha,
  Crop_area_ha,
  Crop_area_fertilized_ha,
  Crop_area_receiving_organic_only_fertilizer_ha,
  Crop_area_receiving_no_fertilizer_ha,
  Crop_Area_receiving_organic_only_fertilizer_pc,
  Crop_area_receiving_no_fertilizer_pc,
  #Share_of_regional_field_crop_area_pc, #agri benchmark removed this column from V1 to V2 of raw data file
  #Share_of_regional_Utilized_Agricultural_Area_pc,#agri benchmark removed this column from V1 to V2 of raw data file
  Yield_kg_ha,
  N_k_t,
  P2O5_k_t,
  K2O_k_t,
  N_P2O5_K2O_k_t,
  N_rate_kg_ha,
  P2O5_rate_kg_ha,
  K2O_rate_kg_ha, 
  N_P2O5_K2O_rate_kg_ha,      
  Aver_N_rate_kg_ha,
  Aver_P2O5_rate_kg_ha,
  Aver_K2O_rate_kg_ha,
  Aver_N_P2O5_K2O_rate_kg_ha,
  Source, 
  Website) %>% 
  rename(Utilized_agricultural_area_of_region_ha=Utilized_Agricultural_Area_of_region_ha,
         Field_crop_area_of_region_ha=Field_Crop_Area_of_region_ha,
         # Share_of_regional_utilized_agricultural_area_pc=Share_of_regional_Utilized_Agricultural_Area_pc,#agri benchmark removed this column from V1 to V2 of raw data file
         Crop_area_receiving_organic_only_fertilizer_pc=Crop_Area_receiving_organic_only_fertilizer_pc)

#Add season column as future fubc data may differentiate results by season within a year
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% 
  mutate(Season=NA)

#Select order of columns for reporting
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% select(
  Year,
  Original_year,
  Season,
  ISO3_code,
  UN_country,
  Original_country,
  Original_sub_country_region,
  UN_crop,
  Original_crop,
  Crop_area_ha,
  Crop_area_fertilized_ha,
  Crop_area_receiving_no_fertilizer_ha,
  Crop_area_receiving_organic_only_fertilizer_ha,
  Crop_area_receiving_organic_only_fertilizer_pc,
  Crop_area_receiving_no_fertilizer_pc,
  Utilized_agricultural_area_of_region_ha,
  Field_crop_area_of_region_ha,
  Yield_kg_ha,
  N_k_t,
  P2O5_k_t,
  K2O_k_t,
  N_P2O5_K2O_k_t,
  N_rate_kg_ha,
  P2O5_rate_kg_ha,
  K2O_rate_kg_ha,
  N_P2O5_K2O_rate_kg_ha,
  Aver_N_rate_kg_ha,
  Aver_P2O5_rate_kg_ha,
  Aver_K2O_rate_kg_ha,
  Aver_N_P2O5_K2O_rate_kg_ha,
  Source,
  Website)%>% 
  mutate(Season=as.character(Season))

write.csv(FUBC_combined_sub_country_wide,  "./data/tidy/Latest_combined_sub_country_level_fubc.csv",  row.names = FALSE,  fileEncoding = "UTF-8")

#Summarise what countries and years we will have data for and what countries we have collected sub-country data. 
#Summarise countries with country level data
Summary_countries_years_country<- Combined_FUBC_wide %>% 
  select(UN_country, ISO3_code,Original_year ) %>% 
  unique()%>% 
  filter(!Original_year%in%c("2021-2023", "2019-2021", "2020-2022")) %>% #Remove countries/years which have sub-region data as they will be accounted for in the other summary
  mutate(Sub_region_data_available="No")

#Summarise countries with sub-country data
Summary_countries_years_sub_country <- FUBC_combined_sub_country_wide %>% 
  select(UN_country,ISO3_code,Original_year ) %>% 
  unique( ) %>% 
  mutate(Sub_region_data_available="Yes")

#Rbind together
Summary_countries <- rbind(Summary_countries_years_country, 
                           Summary_countries_years_sub_country) %>% 
  rename(Year_or_range_in_years_fubc_data_represent=Original_year)
write.csv(Summary_countries,"./data/tidy/Summary_countries.csv",row.names= FALSE) 

#Note if you open the csv file with excel some countries (e.g. Cote d'Ivoire) and 
#sub-country regions (e.g. in France) may be represented with weird icons to overcome this:
#-Open csv file in Notepad ensuring it is UTF8
#-Copy all text in notepad
#-Paste text into excel file
#-Save excel file as csv or excel file
#This should avoid issues with UTF8 inconsistencies when saving to csv. 



#Visualise data  
box_plot_N_kg_ha_by_crop_sub_country_2026_only <- ggplot(FUBC_combined_sub_country_wide, 
                                                         aes(x=UN_country, y=N_rate_kg_ha)) +
  geom_boxplot()+
  facet_wrap(~UN_crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

box_plot_N_kg_ha_by_crop_sub_country_2026_only

#Save plot
ggsave("./results/box_plot_N_kg_ha_by_crop_sub_country_2026_only.jpg",box_plot_N_kg_ha_by_crop_sub_country_2026_only,
       width = 20, height = 30, units = "cm")



box_plot_P2O5_kg_ha_by_crop_sub_country_2026_only <- ggplot(FUBC_combined_sub_country_wide, 
                                                            aes(x=UN_country, y=P2O5_rate_kg_ha)) +
  geom_boxplot()+
  facet_wrap(~UN_crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

box_plot_P2O5_kg_ha_by_crop_sub_country_2026_only 

#Save plot
ggsave("./results/box_plot_P2O5_kg_ha_by_crop_sub_country_2026_only.jpg",box_plot_P2O5_kg_ha_by_crop_sub_country_2026_only,
       width = 20, height = 30, units = "cm")


box_plot_K2O_kg_ha_by_crop_sub_country_2026_only <- ggplot(FUBC_combined_sub_country_wide, 
                                                           aes(x=UN_country, y=K2O_rate_kg_ha)) +
  geom_boxplot()+
  facet_wrap(~UN_crop) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

box_plot_K2O_kg_ha_by_crop_sub_country_2026_only

#Save plot
ggsave("./results/box_plot_K2O_kg_ha_by_crop_sub_country_2026_only.jpg",box_plot_K2O_kg_ha_by_crop_sub_country_2026_only,
       width = 20, height = 30, units = "cm")


#Results across all years
#Make plots manageable by adding UN region to dataframe
Combined_FUBC_wide <- Combined_FUBC_wide %>% 
  mutate(UN_region=countrycode::countrycode(ISO3_code,origin="iso3c", destination="un.region.name")) %>% 
  mutate(UN_region = if_else(ISO3_code == "TWN", "Asia", UN_region),
         UN_region = if_else(ISO3_code == "YDYE", "Asia", UN_region))


N_kg_ha_by_crop_country_all_years <- ggplot(Combined_FUBC_wide %>% filter(UN_crop%in%c("Wheat")), 
                                            aes(x=Year, y=N_rate_kg_ha)) +
  geom_point()+
  facet_wrap(~UN_region) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

N_kg_ha_by_crop_country_all_years

#Save plot
ggsave("./results/N_kg_ha_by_crop_country_all_years.jpg",N_kg_ha_by_crop_country_all_years,
       width = 20, height = 30, units = "cm")



N_kg_ha_by_crop_country_all_years <- ggplot(
  Combined_FUBC_wide %>% filter(UN_crop %in% c("Wheat", "Rice", "Maize (corn)", "Barley")),
  aes(x = Year, y = N_rate_kg_ha)
) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")),
    formula = y ~ x,
    parse = TRUE,
    size = 3,
    color = "black"
  ) +
  facet_wrap(~ UN_region+UN_crop, ncol=4) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    legend.position = "bottom"
  )

N_kg_ha_by_crop_country_all_years




#End of script. 








#Extra code below here is to convert data into long format. 
















































































































































































#Put Country level data into agreed format
Combined_FUBC_long <-  Combined_FUBC_wide %>% 
  tidyr::pivot_longer(cols=c(-Year,-Season, -Original_country,-UN_country, -ISO3_code,  -UN_crop, -Original_crop, -Original_year, -Source, -Website, -Original_sub_country_region, -Note, ),
                      values_to = "Value", 
                      names_to = "Variable_abbreviation") %>% 
mutate(Variable=case_when(
  str_detect(Variable_abbreviation, regex("^Crop_area_ha$", ignore_case=FALSE))~"Crop area",
  str_detect(Variable_abbreviation, regex("^Crop_area_fertilized_ha$", ignore_case=FALSE))~"Crop area fertilized",
  str_detect(Variable_abbreviation, regex("^Crop_area_receiving_no_fertilizer_ha$", ignore_case=FALSE))~"Crop area receiving no fertilizer",
  str_detect(Variable_abbreviation, regex("^Crop_area_receiving_organic_only_fertilizer_ha$", ignore_case=FALSE))~"Crop area receiving organic only fertilizer",
  str_detect(Variable_abbreviation, regex("^UN_crop_area_ha$", ignore_case=FALSE))~"UN crop area",
  str_detect(Variable_abbreviation, regex("^Yield_kg_ha$", ignore_case=FALSE))~"Yield crop product",
  str_detect(Variable_abbreviation, regex("^N_k_t$", ignore_case=FALSE))~"Nitrogen fertilizer consumption",
  str_detect(Variable_abbreviation, regex("^P2O5_k_t$", ignore_case=FALSE))~"P2O5 consumption",
  str_detect(Variable_abbreviation, regex("^K2O_k_t$", ignore_case=FALSE))~"K2O consumption",
  str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_k_t$", ignore_case=FALSE))~"Nitrogen, P2O5, and K2O consumption combined",
  str_detect(Variable_abbreviation, regex("^N_rate_kg_ha$", ignore_case=FALSE))~"Nitrogen fertilizer rate where it is applied",
  str_detect(Variable_abbreviation, regex("^P2O5_rate_kg_ha$", ignore_case=FALSE))~"P2O5 fertilizer rate where it is applied",
  str_detect(Variable_abbreviation, regex("^K2O_rate_kg_ha$", ignore_case=FALSE))~"K2O fertilizer rate where it is applied",
  str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"Nitrogen, P2O5, and K2O fertilizer rate where it is applied",
  str_detect(Variable_abbreviation, regex("^N_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with N fertilizer",
  str_detect(Variable_abbreviation, regex("^P2O5_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with P2O5 fertilizer",
  str_detect(Variable_abbreviation, regex("^K2O_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with K2O fertilizer",
  str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with N, P2O5, or K2O fertilizer",
  str_detect(Variable_abbreviation, regex("^Aver_N_rate_kg_ha$", ignore_case=FALSE))~"Average nitrogen fertilizer rate across crop area",
  str_detect(Variable_abbreviation, regex("^Aver_P2O5_rate_kg_ha$", ignore_case=FALSE))~"Average P2O5 fertilizer rate across crop area",
  str_detect(Variable_abbreviation, regex("^Aver_K2O_rate_kg_ha$", ignore_case=FALSE))~"Average K2O fertilizer rate across crop area",
  str_detect(Variable_abbreviation, regex("^Aver_N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"Average nitrogen, P2O5 and K2O fertilizer rate across crop area",
))%>% 
  mutate(Units=case_when(
    str_detect(Variable_abbreviation, regex("^Crop_area_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_fertilized_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_no_fertilizer_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_organic_only_fertilizer_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^UN_crop_area_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Yield_kg_ha$", ignore_case=FALSE))~"kg crop product per hectare",
    str_detect(Variable_abbreviation, regex("^N_k_t$", ignore_case=FALSE))~"Thousand metric tonnes N equivalent",
    str_detect(Variable_abbreviation, regex("^P2O5_k_t$", ignore_case=FALSE))~"Thousand metric tonnes P2O5 equivalent",
    str_detect(Variable_abbreviation, regex("^K2O_k_t$", ignore_case=FALSE))~"Thousand metric  tonnes K2O equivalent",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_k_t$", ignore_case=FALSE))~"Thousand metric tonnes N, P2O5 and K2O equivalent",
    str_detect(Variable_abbreviation, regex("^N_rate_kg_ha$", ignore_case=FALSE))~"kg N per hectare",
    str_detect(Variable_abbreviation, regex("^P2O5_rate_kg_ha$", ignore_case=FALSE))~"kg P2O5 per hectare",
    str_detect(Variable_abbreviation, regex("^K2O_rate_kg_ha$", ignore_case=FALSE))~"kg K2O per hectare",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"kg N,P2O5 and K2O per hectare",
    str_detect(Variable_abbreviation, regex("^N_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^P2O5_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^K2O_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^Aver_N_rate_kg_ha$", ignore_case=FALSE))~"kg N per hectare",
    str_detect(Variable_abbreviation, regex("^Aver_P2O5_rate_kg_ha$", ignore_case=FALSE))~"kg P2O5 per hectare",
    str_detect(Variable_abbreviation, regex("^Aver_K2O_rate_kg_ha$", ignore_case=FALSE))~"kg K2O per hectare",
    str_detect(Variable_abbreviation, regex("^Aver_N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"kg N,P2O5 and K2O per hectare",
  )) %>% 
  # mutate(
  #   Original_sub_country_region=""
  # ) 
#%>% 
  relocate( Original_sub_country_region, .after = Original_country) %>% 
  relocate( Variable,Units, .after = Variable_abbreviation)   %>% 
  relocate( Source,Website, .after = Value) 

write.csv(Combined_FUBC_long,"./data/tidy/Combined_FUBC_long.csv",row.names= FALSE)  

#Put Sub-country data into wide format
FUBC_combined_sub_country_wide <-FUBC_IFA_2026 %>% 
  rename(Crop_area_receiving_organic_only_fertilizer_ha=Crop_Area_receiving_organic_only_fertilizer_ha, 
         Crop_area_receiving_no_fertilizer_pc=Crop_Area_receiving_no_fertilizer_pc,
         Crop_area_receiving_no_fertilizer_ha=Crop_Area_receiving_no_fertilizer_ha) %>% 
  mutate(ISO3_code=countrycode::countrycode(Original_country,origin="country.name", destination="iso3c"), 
         UN_country=countrycode::countrycode(ISO3_code, origin="iso3c", destination="country.name")) 

#Create column with UN crop names
FUBC_combined_sub_country_wide <- FUBC_to_UNFAO_crop_names(FUBC_combined_sub_country_wide, FUBC_combined_sub_country_wide$Original_crop) 

#Create column with numeric Year based on character information
FUBC_combined_sub_country_wide <- fubc_year_converter (FUBC_combined_sub_country_wide, FUBC_combined_sub_country_wide$Original_year)

#Add calculated columns
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% mutate(
  N_P2O5_K2O_rate_kg_ha=N_rate_kg_ha+P2O5_rate_kg_ha+K2O_rate_kg_ha,      
  Aver_N_rate_kg_ha=(N_k_t*1000000)/Crop_area_ha,
       Aver_P2O5_rate_kg_ha=(P2O5_k_t*1000000)/Crop_area_ha,
       Aver_K2O_rate_kg_ha=(K2O_k_t*1000000)/Crop_area_ha,
       Aver_N_P2O5_K2O_rate_kg_ha=(N_P2O5_K2O_k_t*1000000)/Crop_area_ha,
       Source=IFA_source_2026, 
       Website=IFA_website_2026) 

#Select columns of interest in same order as Combined_FUBC_wide
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% select(
  UN_country, ISO3_code,
  Original_country,
  Original_sub_country_region,
  Original_year, Year,
  Original_crop, UN_crop,
  Utilized_Agricultural_Area_of_region_ha,
  Field_Crop_Area_of_region_ha,
  Crop_area_ha,
  Crop_area_fertilized_ha,
  Crop_area_receiving_organic_only_fertilizer_ha,
  Crop_area_receiving_no_fertilizer_ha,
  Crop_Area_receiving_organic_only_fertilizer_pc,
  Crop_area_receiving_no_fertilizer_pc,
  #Share_of_regional_field_crop_area_pc, #agri benchmark removed this column from V1 to V2 of raw data file
  #Share_of_regional_Utilized_Agricultural_Area_pc,#agri benchmark removed this column from V1 to V2 of raw data file
  Yield_kg_ha,
  N_k_t,
  P2O5_k_t,
  K2O_k_t,
  N_P2O5_K2O_k_t,
N_rate_kg_ha,
P2O5_rate_kg_ha,
K2O_rate_kg_ha, 
N_P2O5_K2O_rate_kg_ha,      
Aver_N_rate_kg_ha,
Aver_P2O5_rate_kg_ha,
Aver_K2O_rate_kg_ha,
Aver_N_P2O5_K2O_rate_kg_ha,
Source, 
Website) %>% 
  rename(Utilized_agricultural_area_of_region_ha=Utilized_Agricultural_Area_of_region_ha,
         Field_crop_area_of_region_ha=Field_Crop_Area_of_region_ha,
        # Share_of_regional_utilized_agricultural_area_pc=Share_of_regional_Utilized_Agricultural_Area_pc,#agri benchmark removed this column from V1 to V2 of raw data file
         Crop_area_receiving_organic_only_fertilizer_pc=Crop_Area_receiving_organic_only_fertilizer_pc)

#Add season column as future fubc data may differentiate results by season within a year
FUBC_combined_sub_country_wide <- FUBC_combined_sub_country_wide %>% 
  mutate(Season=NA) %>% 
 relocate(Season, .before = Original_crop)
write.csv(FUBC_combined_sub_country_wide,"./data/tidy/FUBC_combined_sub_country_wide.csv",row.names= FALSE)  

#We do not put sub-country data into long format because some data are regional level e.g. 
#Utilized_agricultural_area_of_region_ha and Share_of_regional_utilized_agricultural_area_pc. 


#Put Sub-country data into long format
FUBC_combined_sub_country_long <-   FUBC_combined_sub_country_wide %>% 
  tidyr::pivot_longer(cols=c(-Year,-Season, -Original_country,-UN_country, -ISO3_code, -UN_crop, -Original_crop, -Original_year, 
                             -Source, -Website, -Original_sub_country_region),
                      values_to = "Value", 
                      names_to = "Variable_abbreviation") %>% 
  mutate(Variable=case_when(
    str_detect(Variable_abbreviation, regex("^Crop_area_ha$", ignore_case=FALSE))~"Crop area",
    str_detect(Variable_abbreviation, regex("^Crop_area_fertilized_ha$", ignore_case=FALSE))~"Crop area fertilized",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_no_fertilizer_ha$", ignore_case=FALSE))~"Crop area receiving no fertilizer",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_organic_only_fertilizer_ha$", ignore_case=FALSE))~"Crop area receiving organic only fertilizer",
    str_detect(Variable_abbreviation, regex("^Yield_kg_ha$", ignore_case=FALSE))~"Yield crop product",
    str_detect(Variable_abbreviation, regex("^N_k_t$", ignore_case=FALSE))~"Nitrogen fertilizer consumption",
    str_detect(Variable_abbreviation, regex("^P2O5_k_t$", ignore_case=FALSE))~"P2O5 consumption",
    str_detect(Variable_abbreviation, regex("^K2O_k_t$", ignore_case=FALSE))~"K2O consumption",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_k_t$", ignore_case=FALSE))~"Nitrogen, P2O5, and K2O consumption combined",
    str_detect(Variable_abbreviation, regex("^N_rate_kg_ha$", ignore_case=FALSE))~"Nitrogen fertilizer rate where it is applied",
    str_detect(Variable_abbreviation, regex("^P2O5_rate_kg_ha$", ignore_case=FALSE))~"P2O5 fertilizer rate where it is applied",
    str_detect(Variable_abbreviation, regex("^K2O_rate_kg_ha$", ignore_case=FALSE))~"K2O fertilizer rate where it is applied",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"Nitrogen, P2O5, and K2O fertilizer rate where it is applied",
    str_detect(Variable_abbreviation, regex("^N_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with N fertilizer",
    str_detect(Variable_abbreviation, regex("^P2O5_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with P2O5 fertilizer",
    str_detect(Variable_abbreviation, regex("^K2O_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with K2O fertilizer",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_pc_fert$", ignore_case=FALSE))~"Percentage of crop area fertilized with N, P2O5, or K2O fertilizer",
    str_detect(Variable_abbreviation, regex("^Aver_N_rate_kg_ha$", ignore_case=FALSE))~"Average nitrogen fertilizer rate across crop area",
    str_detect(Variable_abbreviation, regex("^Aver_P2O5_rate_kg_ha$", ignore_case=FALSE))~"Average P2O5 fertilizer rate across crop area",
    str_detect(Variable_abbreviation, regex("^Aver_K2O_rate_kg_ha$", ignore_case=FALSE))~"Average K2O fertilizer rate across crop area",
    str_detect(Variable_abbreviation, regex("^Aver_N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"Average nitrogen, P2O5 and K2O fertilizer rate across crop area",
    
    str_detect(Variable_abbreviation, regex("^Utilized_agricultural_area_of_region_ha$", ignore_case=FALSE))~"Utilized agricultural area of region",
    str_detect(Variable_abbreviation, regex("^Field_crop_area_of_region_ha$", ignore_case=FALSE))~"Field crop area of region",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_organic_only_fertilizer_pc$", ignore_case=FALSE))~"Crop area receiving organic only fertilizer",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_no_fertilizer_pc$", ignore_case=FALSE))~"Crop area receiving no fertilizer",
    str_detect(Variable_abbreviation, regex("^Share_of_regional_field_crop_area_pc$", ignore_case=FALSE))~"Share of regional field crop area",
    str_detect(Variable_abbreviation, regex("^Share_of_regional_utilized_agricultural_area_pc$", ignore_case=FALSE))~"Share of regional utilized agricultural area",
  ))%>% 
  mutate(Units=case_when(
    str_detect(Variable_abbreviation, regex("^Crop_area_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_fertilized_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_no_fertilizer_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_organic_only_fertilizer_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Yield_kg_ha$", ignore_case=FALSE))~"kg crop product per hectare",
    str_detect(Variable_abbreviation, regex("^N_k_t$", ignore_case=FALSE))~"Thousand metric tonnes N equivalent",
    str_detect(Variable_abbreviation, regex("^P2O5_k_t$", ignore_case=FALSE))~"Thousand metric tonnes P2O5 equivalent",
    str_detect(Variable_abbreviation, regex("^K2O_k_t$", ignore_case=FALSE))~"Thousand metric  tonnes K2O equivalent",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_k_t$", ignore_case=FALSE))~"Thousand metric tonnes N, P2O5 and K2O equivalent",
    str_detect(Variable_abbreviation, regex("^N_rate_kg_ha$", ignore_case=FALSE))~"kg N per hectare",
    str_detect(Variable_abbreviation, regex("^P2O5_rate_kg_ha$", ignore_case=FALSE))~"kg P2O5 per hectare",
    str_detect(Variable_abbreviation, regex("^K2O_rate_kg_ha$", ignore_case=FALSE))~"kg K2O per hectare",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"kg N,P2O5 and K2O per hectare",
    str_detect(Variable_abbreviation, regex("^N_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^P2O5_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^K2O_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^N_P2O5_K2O_pc_fert$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^Aver_N_rate_kg_ha$", ignore_case=FALSE))~"kg N per hectare",
    str_detect(Variable_abbreviation, regex("^Aver_P2O5_rate_kg_ha$", ignore_case=FALSE))~"kg P2O5 per hectare",
    str_detect(Variable_abbreviation, regex("^Aver_K2O_rate_kg_ha$", ignore_case=FALSE))~"kg K2O per hectare",
    str_detect(Variable_abbreviation, regex("^Aver_N_P2O5_K2O_rate_kg_ha$", ignore_case=FALSE))~"kg N,P2O5 and K2O per hectare",
    
    str_detect(Variable_abbreviation, regex("^Utilized_agricultural_area_of_region_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Field_crop_area_of_region_ha$", ignore_case=FALSE))~"ha",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_organic_only_fertilizer_pc$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^Crop_area_receiving_no_fertilizer_pc$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^Share_of_regional_field_crop_area_pc$", ignore_case=FALSE))~"Percentage",
    str_detect(Variable_abbreviation, regex("^Share_of_regional_utilized_agricultural_area_pc$", ignore_case=FALSE))~"Percentage",
  )) %>% 
  # mutate(
  #   Original_sub_country_region=""
  # ) 
  #%>% 
  relocate( Original_sub_country_region, .after = Original_country) %>% 
  relocate( Variable,Units, .after = Variable_abbreviation)   %>% 
  relocate( Source,Website, .after = Value) 

write.csv(FUBC_combined_sub_country_long,"./data/tidy/FUBC_combined_sub_country_long .csv",row.names= FALSE)  



#Summarise what countries and years we will have data for and what countries we have collected sub-country data. 
#Summarise countries with country level data
Summary_countries_years_country<- Combined_FUBC_wide %>% 
  select(UN_country, ISO3_code,Original_year ) %>% 
  unique()%>% 
  filter(!Original_year%in%c("2021-2023", "2019-2021", "2020-2022")) %>% #Remove countries/years which have sub-region data as they will be accounted for in the other summary
  mutate(Sub_region_data_available="No")
View(Summary_countries_years_country)

#Summarise countries with sub-country data
Summary_countries_years_sub_country <- FUBC_combined_sub_country_wide %>% 
  select(UN_country,ISO3_code,Original_year ) %>% 
  unique( ) %>% 
  mutate(Sub_region_data_available="Yes")

#Rbind together
Summary_countries <- rbind(Summary_countries_years_country, 
                           Summary_countries_years_sub_country) %>% 
  rename(Year_or_range_in_years_fubc_data_represent=Original_year)
write.csv(Summary_countries,"./data/tidy/Summary_countries.csv",row.names= FALSE) 


