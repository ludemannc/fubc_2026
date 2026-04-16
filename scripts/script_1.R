#Description:
#This takes raw data file and converts it into a format suitable for inclusion in a open repository. 

#Libraries
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(readxl)
library(countrycode)

#Functions
source("./scripts/functions/FUBC_to_UNFAO_crop_names.R")
source("./scripts/functions/fubc_year_converter.R")

#Set options and filtering limitations to data
options(scipen = 999) #Do not have values in scientific format

#Upload data
#Data digitised by Fernando Coello in 1970s and 1980s (previously not digitised in FUBC DRYAD)
FUBC_IFDC <- read_excel("data/raw/Fertilizer_UseByCrop_IFDC.xlsx", 
                                        col_types = c("text", "numeric", "text", 
                                                      "numeric", "numeric", "numeric", "numeric", 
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
         Source="IFA_2026", 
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

write.csv(Combined_FUBC_wide,"./data/tidy/Combined_FUBC_wide.csv",row.names= FALSE)

##############################################################################################################################
#Create df to highlight Original_crop combinations that are not converted to UN_crop using IFA_survey_to_UNFAO_crop_names
# lookup_table_fubc_fao_crop_names <- Combined_FUBC %>% 
#   select(Original_crop,UN_crop) %>% filter(is.na(UN_crop)) %>% 
#   unique()
#write.csv(lookup_table_fubc_fao_crop_names,"./data/tidy/lookup_table_fubc_fao_crop_names.csv",row.names= FALSE)

# lookup_table_fao_crop_names <- Combined_FUBC %>% 
#   select(Original_crop,UN_crop) %>% filter(!is.na(UN_crop)) %>% 
#   unique()
# write.csv(lookup_table_fao_crop_names,"./data/tidy/lookup_table_fao_crop_names.csv",row.names= FALSE)

##############################################################################################################################
#Put Country level data into agreed format
Combined_FUBC_long <-  Combined_FUBC_wide %>% 
  tidyr::pivot_longer(cols=c(-Year,-Original_country,-UN_country, -ISO3_code,  -UN_crop, -Original_crop, -Original_year, -Source, -Website, -Original_sub_country_region),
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



#Check paper where I compare colnames in sub-country and country dataframes
Consider adding mean UtilizedAgricultural_area_of_region_ha/ It may not work as you need sum over all sub-regions and there could be duplicates of this value.

HERE!!!!!16/4/2026

#Select columns of interest in same order as Combined_FUBC_wide
FUBC_combined_sub_country_wide100 <- FUBC_combined_sub_country_wide %>% select(
  UN_country, 
)

View(FUBC_combined_sub_country_wide100)
#Select 

See what column names are in Combined_FUBC_wide
colnames(FUBC_combined_sub_country_wide)
colnames(Combined_FUBC_wide)

Align column names of df for sub-region  to that of country level and same order





write.csv(FUBC_combined_sub_country_wide????,"./data/tidy/FUBC_combined_sub_country_wide.csv",row.names= FALSE)


#Put sub-country data into long format
  



View(FUBC_IFA_2026)


HERE!!!!!!!!!!!!!!!





  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  

Put in Un country and ISO3 code info and UN crop? (use same fucntion as above. )

Combined_sub_region_FUBC_long <-  FUBC_IFA_2026 %>% 
  tidyr::pivot_longer(cols=c(-Original_year,-Original_country,-UN_country, -ISO3_code,  -UN_crop, -Original_crop, -Year, -Source, -Website),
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
  )) %>% mutate(
    Original_sub_country_region=""
  ) %>% 
  relocate( Original_sub_country_region, .after = Original_country) %>% 
  relocate( Variable,Units, .after = Variable_abbreviation)   %>% 
  relocate( Source,Website, .after = Value) 




HHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHH

#Simple analysis
View(USA)

plot <- ggplot(USA,
                       aes(x=Year,y=value ))+
geom_point()+
    geom_smooth(method = "lm", se = FALSE, color = "red") +
  theme_minimal()

plot
plot_N_kg_ha

str(Combined_FUBC_long)
View(Combined_FUBC_long)



Combined_FUBC









View()









View(Combined_FUBC)




Add UN crop names




#Fill in gaps in country codes/names
Central Africa Republic is Central African Republic and CAF #https://www.iban.com/country-codes


#https://www.iso.org/glossary-for-iso-3166.html
Democratic Yemen (YD) and Yemen Arab Republic (YE) merged into the Republic of Yemen (YE) in 1990. 
The code element used for the formerly used country name Democratic Yemen is YDYE.


View(A)

Combined_FUBC$ISO3_code <- countrycode()
  
mutate(ISO3_code=countrycode::countrycode(Area, origin="country.name", destination="iso3c")) %>%   
  Combined_FUBC$UN_country <-   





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


