# this file matches SDC deals with facility panel

# install.packages("fuzzyjoin")
library(fuzzyjoin)
library(dplyr)
library(stringr)
library(glue)
library(tidyverse)
library(data.table)



# Clear memory
rm(list = ls())


# Define the relative path
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
getwd()

########################################################
##################### load the data ####################
########################################################

raw_sdc <- read.csv("../../data/step2_chatgpt_identify_PE/PE_water_supply_chain_buyout_v3.csv ")
sdc <- read.csv("../../data/step4_fuzzy_match_to_facility/temp/standardized_sdc_344.csv", encoding="UTF-8")
sdc <- sdc %>%
  distinct(target_name, .keep_all = TRUE) %>%
  left_join(raw_sdc %>% select(master_deal_no, target_name, acquirer_name, dateann),
            by = "target_name") %>%
  mutate(unique_id = row_number())

# wrds facility table
fac_cleaned <- read.csv("../../data/step4_fuzzy_match_to_facility/temp/long_format_facility_standardized.csv")

# wrds d&b linking table
dandb <- read.csv("../../data/step4_fuzzy_match_to_facility/temp/standardized_db.csv")
dandb <- dandb %>% 
  select(registry_id, env_header_name, std_dandb_header_name, dandb_header_name)


#########################################################
##################### match the data ####################
#########################################################

# import the fuzzy match function
# source("D:/Dropbox/fengheliu/tools/data_analysis_tools/fuzzy_match/fuzzy_match.R")
source("D:/Dropbox/fengheliu/tools/data_analysis_tools/fuzzy_match/fuzzy_match_one_to_many.R")

# # apply the function: one to one match 
# sdc_fuzzy_matched <- fuzzy_match(sdc, fac_cleaned, 
#                                  "std_target_name", "org_name", 
#                                  "./matched_data.csv",
#                                  chunking = TRUE, 
#                                  chunk_size = 10)
# 
# sdc_fuzzy_matched <- sdc_fuzzy_matched %>%
#   select(target_name, org_name, everything())
# 
# write.csv(sdc_fuzzy_matched, "./matched_data.csv", row.names = FALSE)

# apply the function: one to many match 
sdc_fuzzy_matched_1n <- fuzzy_match_one_to_many(sdc, fac_cleaned, 
                                 "std_target_name", "std_org_name", 
                                 "./matched_data.csv",
                                 threshold = 0.15,
                                 chunking = TRUE, 
                                 chunk_size = 100)

colnames(sdc_fuzzy_matched_1n)

sdc_fuzzy_matched_1n <- sdc_fuzzy_matched_1n %>%
  select(target_name, org_name, everything()) %>% 
  select(-`Unnamed..6`, -`Unnamed..7`, -`Unnamed..8`, -`Unnamed..9`, -`Unnamed..10`, -`name.x`, -`name.y`) %>%
  relocate(target_name, org_name, name_distance, everything()) 

write.csv(sdc_fuzzy_matched_1n, "../../data/step4_fuzzy_match_to_facility/one_to_many/matched_data_pe_1n.csv", row.names = FALSE)

#############################################################
######### supplement the match with WRDS DB linkage##########
#############################################################

# import the fuzzy match function
# source("D:/Dropbox/fengheliu/tools/data_analysis_tools/fuzzy_match/fuzzy_match.R")
source("D:/Dropbox/fengheliu/tools/data_analysis_tools/fuzzy_match/fuzzy_match_one_to_many.R")

# df_344 <- df_344 %>% 
#   select(-name_distance) %>% 
#   rename(REGISTRY_ID1 = REGISTRY_ID)

# # apply the function 
# fuzzy_match_sup <- fuzzy_match(df_344, dandb, 
#                                  "std_target_name", "std_dandb_header_name", 
#                                  "./matched_data_sup.csv",
#                                  chunking = TRUE, 
#                                  chunk_size = 10)
# 
# fuzzy_match_sup <- fuzzy_match_sup %>%
#   select(target_name, std_dandb_header_name, everything())
# 
# write.csv(fuzzy_match_sup, "../../data/step4_fuzzy_match_to_facility/matched_data_344_sup.csv", row.names = FALSE)


# apply the function 
fuzzy_match_sup_1n <- fuzzy_match_one_to_many(sdc, dandb, 
                               "std_target_name", "std_dandb_header_name", 
                               "./matched_data_sup.csv",
                               threshold = 0.15,
                               chunking = TRUE, 
                               chunk_size = 100)

fuzzy_match_sup_1n <- fuzzy_match_sup_1n %>%
  select(target_name, std_dandb_header_name, everything())

write.csv(fuzzy_match_sup_1n, "../../data/step4_fuzzy_match_to_facility/one_to_many/matched_data_pe_sup_1n.csv", row.names = FALSE)


#############################################################
################ check the matched data #####################
#############################################################
# df_344 <- read.csv("../../data/step4_fuzzy_match_to_facility/matched_data_344_sup_manually_checked.csv")
# df_1926 <- read.csv("../../data/step4_fuzzy_match_to_facility/matched_data_1926.csv")
# raw_sdc <- read.csv("../../data/step2_chatgpt_identify_PE/PE_water_supply_chain_buyout_v3.csv ")
# raw_sdc_1926 <- read.csv("../../data/step2_chatgpt_identify_PE/deals_with_PE_identifiers_v3.csv")
# 
# calculate_1_percentage <- function(data, match_col, category_col) {
#   
#   data %>%
#     group_by(!!sym(category_col)) %>%
#     summarise(
#       total = n(),
#       count1 = sum(!is.na(!!sym(match_col))),
#       percentage1 = (count1 / total) * 100
#     )
# }
# 
# # Apply the function
# result <- calculate_1_percentage(df_344, "match", "category")
# # 118 has a match 
# 
# 
# # match the df_344 with raw_sdc to get it the date and acquirer type columns
# df_joined_344 <- df_344 %>%
#   distinct(target_name, .keep_all = TRUE) %>%
#   left_join(raw_sdc %>% select(master_deal_no, target_name, acquirer_name, dateann),
#             by = "target_name") %>%
#   select(target_name, acquirer_name, match, dateann, everything())
# 
# # # match the df_344 with raw_sdc to get it the date
# # df_joined_1926 <- df_1926 %>%
# #   distinct(target_name, .keep_all = TRUE) %>%
# #   left_join(raw_sdc_1926 %>% select(master_deal_no, target_name, acquirer_name, dateann),
# #             by = "target_name") %>%
# #   select(target_name, acquirer_name, dateann, everything())
# 
# 
# # count the number of matched deals each year
# matched_by_year <- df_joined %>%
#   filter(match == 1, !is.na(dateann)) %>%
#   mutate(year = year(ymd(dateann))) %>%
#   count(year, name = "matched_deals")
# 
# write.csv(matched_by_year , "./matched_deals_each_year.csv", row.names = FALSE)
# 
# # write.csv(df_joined_344, "../../data/step4_fuzzy_match_to_facility/matched_data_344_sup_manually_checked.csv", row.names = FALSE)
# # write.csv(df_joined_1926, "../../data/step4_fuzzy_match_to_facility/matched_data_1926_sup.csv", row.names = FALSE)
# 
# 
# 
