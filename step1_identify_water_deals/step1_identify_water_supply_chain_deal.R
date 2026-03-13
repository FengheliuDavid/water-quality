# this file pulls and cleans water deals from all SDC deals

library(dplyr)
library(stringr)
library(glue)
library(tidyverse)
# library(fuzzyjoin)
library(lubridate)

# Clear memory
rm(list = ls())
gc()

# Define the relative path 
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

source("./fetchWRDS.R")

##########################################################
################## pull WRDS M&A data ####################
##########################################################

# pull ma events
# ma <- fetchWRDS("SELECT *
#                 FROM	tr_sdc_ma.wrds_ma_events
#                        ")
# write.csv(ma, "../raw data/wrds_ma_events.csv", row.names = FALSE)
# 
# # pull ma details
# ma2 <- fetchWRDS("SELECT *
#                 FROM	sdc.wrds_ma_details
#                        ")
# write.csv(ma2, "../raw data/wrds_ma_details_2024.csv", row.names = FALSE)
# 
# #############
# events <- read.csv("wrds_ma_events.csv", encoding = "UTF-8")

# this is all m&a data in sdc
# details <- read.csv("../raw data/wrds_ma_details.csv", encoding = "UTF-8")
# 
# # what's the difference between the two data
# colnames(events)
# colnames(details)
# 
# # events data is at event level, a deal could involve multiple events
# length(unique(events$master_deal_no))  # 1448125
# # details is at deal level, each record is a deal
# length(unique(details$master_deal_no)) # 1513779


###########################################################################################
### check all the columns and are there any useful columns that helps identify water deals?
###########################################################################################

# # use what date?
# mean(is.na(details$dateeff)) * 100
# # date announced does not have a lot of missings compared to effective date
# mean(is.na(details$dateann)) * 100
# 
# # check target nation
# unique(details$tnation)	
# # only keep targets in US
# details_us <- details %>% 
#   filter(tnation == "United States")
# 
# # can we limit the target to public utility?
# unique(details_us$tpublic)	 # "Priv."  "Sub."   "Public" "J.V."   "Govt."  "Mutual" "Inv."   "Warran"
# df_priv <- details_us %>% filter(tpublic == "Priv.")
# df_sub <- details_us %>% filter(tpublic == "Sub.")
# df_public <- details_us %>% filter(tpublic == "Public")
# df_jv <- details_us %>% filter(tpublic == "J.V.")
# df_govt <- details_us %>% filter(tpublic == "Govt.")
# df_mutual <- details_us %>% filter(tpublic == "Mutual")
# df_inv <- details_us %>% filter(tpublic == "Inv.")
# df_warran <- details_us %>% filter(tpublic == "Warran")
# 
# # can we limit the industry
# unique(details_us$ttf_macro_desc)
# unique(details_us$ttf_mid_desc)  
# # "Water and Waste Management" "City Government" "City Agency" "Public Administration"
# # "Regional Government" "Government Sponsored Enterprises" "Other Government and Agencies"
# 
# # Business Description: tbusinessl


##################################################################
# how known deals appear
##################################################################

# AIG Highstar Cpital     Nuon BV     Utilities Inc
# BC Investment Management   Kinder Morgan    Fairbanks Sewer & Water Inc
# Macquarie Bank        Kelda Group       Acquarion Water Company
# 
# ma_fair <- events %>%
#   filter(grepl("Fairbanks Sewer", tn, ignore.case = TRUE))
# 
# ma_santa <- events %>%
#   filter(grepl("Santa Paula", tn, ignore.case = TRUE))
# 
# ma_acquirer_mac <- events %>%
#   filter(grepl("Macquarie", an, ignore.case = TRUE))
# 
# ma_aqua <- events %>%
#   filter(grepl("Aquarion", tn, ignore.case = TRUE))
# 
# ma_utilies <- events %>%
#   filter(grepl("Utilities", tn, ignore.case = TRUE))
# 
# ma_south <- events %>%
#   filter(grepl("Southwest Water", tn, ignore.case = TRUE))
# 
# ma_park <- events %>%
#   filter(grepl("Park Water", tn, ignore.case = TRUE))
# 
# ma_Nassau <- events %>%
#   filter(grepl("Nassau", tn, ignore.case = TRUE))
# 
# ma_american<- events %>%
#   filter(grepl("American Water", tn, ignore.case = TRUE))
# 
# # the deal number: 
# # 1839310020, 1738499020, 1839632020, 887039020, 1516186020, 2098241020, 2749794020, 2160958020, 1665609020
# # 2253565020, 2677031020, 1221064020, 3482973020, 708399020, 537069020
# 
# 
# known_deals <- details_us %>%
#   filter(master_deal_no %in% c("1839310020", "1738499020", "1839632020", 
#                                "887039020", "1516186020", "2098241020", 
#                                "2749794020", "2160958020", "1665609020",
#                                "2253565020", "2677031020", "1221064020", 
#                                "3482973020", "708399020", "537069020")) %>%
#   select(dateann, tmanames, amanames, tbusinessl, ttf_mid_desc, ttf_macro_desc, tpublic, 
#          afinancial, albofirm, aspv, buyside_hedge_fund_involv_yn, hedge_fund_involv_yn,
#          atf_mid_desc, ttf_mid_desc, atf_macro_desc, abusinessl)
# 
# 
# bayonne <- details_us_water_filtered_unique_cleaned %>%
#   filter(grepl("Bayonne", target_name, ignore.case = TRUE))
# 
# nassau <- details_us_water_filtered_unique_cleaned %>%
#   filter(grepl("nassau", target_name, ignore.case = TRUE))
# 
# santa_paula <- details_us_water_filtered_unique_cleaned %>%
#   filter(grepl("santa paula", target_name, ignore.case = TRUE))
# 
# rialto <- details_us_water_filtered_unique_cleaned %>%
#   filter(grepl("rialto", target_name, ignore.case = TRUE))  # 0 record


####################################################
################ identify all deals ################
####################################################

# this is all m&a data in sdc
details <- read.csv("../../data/RAW_DATA/SDC data/wrds_ma_details.csv", encoding = "UTF-8")

# only keep target firms in US
details_us <- details %>%
  filter(tnation == "United States")
rm(details); gc()

# unique(details_us$ttf_macro_desc)
unique(details_us$ttf_mid_desc)

# version 1
# df1 <- details_us %>%
#   filter(ttf_mid_desc == "Water and Waste Management")
# 
# write.csv(df1, "df1.csv")

# version 2
# find companies in water utility supply chain
# df2 <- details_us %>%
#   filter(grepl(
#     paste(c(
#       "Water Supply", "Water Utility", "Water Treatment", "Municipal Water",
#       "Wastewater", "Drinking Water", "Potable Water", "Pipe Manufacturing",
#       "Pump Manufacturing", "Filtration", "Irrigation", "Hydraulic",
#       "Sanitation", "Water Distribution", "Desalination", "Stormwater"
#     ), collapse = "|"),
#     tbusinessl,
#     ignore.case = TRUE
#   ))

# version 3
# Define the key phrases for filtering
key_phrases_general <- c(
  "Water Supply", "Water Utility", "Water Treatment", "Municipal Water",
  "Wastewater", "Drinking Water", "Potable Water", "Water Distribution",
  "Water Pipeline", "Stormwater", "Sewer", "Water Service"
)

key_phrases_combination <- c(
  "Pipe Manufacturing", "Pump Manufacturing", "Filtration", "Irrigation",
  "Hydraulic", "Sanitation", "Desalination"
)

# Filter the data
df3 <- details_us %>%
  filter(
    (ttf_mid_desc != "Water and Waste Management" &
       (
         grepl(paste(key_phrases_general, collapse = "|"), tbusinessl, ignore.case = TRUE) |
           (
           grepl("water", tbusinessl, ignore.case = TRUE) &
           grepl(paste(key_phrases_combination, collapse = "|"), tbusinessl, ignore.case = TRUE)
           )
       )
    ) |
      (ttf_mid_desc == "Water and Waste Management" &
         grepl(paste(c("sewer", "water"), collapse = "|"), tbusinessl, ignore.case = TRUE)
      )
  )


# filter the deal status to be "completed" and pct owned >=50 (means a buyout)
df3_completed_buyout <- df3 %>%
  filter(pctown >= 50 & status == "Completed")


# details_us_water <- details_us %>%
#   filter(ttf_mid_desc == "Water and Waste Management" & 
#            grepl("Water", tbusinessl, ignore.case = TRUE))
#   
# # pctown >= 50% and status = completed
# details_us_water_filtered <- details_us_water %>%
#   filter(pctown >= 50 & status == "Completed")


duplicated_deals <- df3_completed_buyout %>%
  filter(duplicated(master_deal_no))
# drop dup (just one)
df3_completed_buyout_dedup <- df3_completed_buyout %>%
  distinct(master_deal_no, .keep_all = TRUE)


### order the columns
df3_completed_buyout_dedup_reorder <- df3_completed_buyout_dedup %>%
  rename(
    target_name = tmanames,
    acquirer_name = amanames
  ) %>%
  select(master_deal_no, dateann, target_name, acquirer_name, tbusinessl, abusinessl,
         atf_mid_desc, atf_macro_desc, ttf_macro_desc, ttf_mid_desc, aipnames, aupnames,
         everything())

# Save the data
write.csv(df3_completed_buyout_dedup_reorder, "../data/step1/water_supply_chain_buyout_v3.csv", row.names = FALSE)




#################################################################################
# Extract the year from the dateann column and count the number of deals per year
#################################################################################

details_us_water_filtered_unique_cleaned <- read.csv("../data/step1/water_supply_chain_buyout_v3.csv")

# details_us_water_filtered_unique_cleaned <- details_us_water_filtered_unique_cleaned %>% 
#   select(master_deal_no, dateann, target_name, acquirer_name, tbusinessl, 
#        afinancial, albofirm, buyside_hedge_fund_involv_yn, hedge_fund_involv_yn, 
#        atf_mid_desc, atf_macro_desc, abusinessl,
#        everything())
# 
# write.csv(details_us_water_filtered_unique_cleaned, "SDC_water_deals.csv", row.names = FALSE)
# 


deals_per_year <- details_us_water_filtered_unique_cleaned %>%
  mutate(year = substr(dateann, 1, 4)) %>%  # Extract the year from dateann
  group_by(year) %>%  # Group by year
  summarise(deal_count = n()) %>%  # Count the number of deals per year
  arrange(year)  # Sort by year

# write.csv(deals_per_year, "SDC_deals_per_year.csv", row.names = FALSE)








