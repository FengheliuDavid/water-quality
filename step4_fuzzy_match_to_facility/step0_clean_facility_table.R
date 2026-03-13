# this file cleans the wrds_water_facility 
# turns it to long format-- each registry_id have multiple companies matching to it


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


# wrds facility table
fac <- read.csv("../../data/step4_fuzzy_match_to_facility/temp/standardized_fac.csv", encoding="UTF-8")


#########################################################
################# turn it to long format ################
#########################################################

source("D:/Dropbox/fengheliu/tools/data_analysis_tools/R_melt_data_by_chunk/melt_by_chunk.R")

# Convert to long format
columns_to_convert <- c(
  "std_PRIMARY_NAME", "std_parent_org_name1", "std_parent_org_name2", "std_parent_org_name3", "std_parent_org_name4", "std_parent_org_name5",
  "std_owner_org_name1", "std_owner_org_name2", "std_owner_org_name3", "std_owner_org_name4", "std_owner_org_name5",
  "std_op_org_name1", "std_op_org_name2", "std_op_org_name3", "std_op_org_name4", "std_op_org_name5",
  "std_contact_org_name1", "std_contact_org_name2", "std_contact_org_name3", "std_contact_org_name4", "std_contact_org_name5",
  "std_op_own_org_name1", "std_op_own_org_name2", "std_op_own_org_name3", "std_op_own_org_name4", "std_op_own_org_name5",
  "std_pub_org_name1", "std_pub_org_name2", "std_pub_org_name3", "std_pub_org_name4", "std_pub_org_name5",
  "std_oth_org_name1", "std_oth_org_name2", "std_oth_org_name3", "std_oth_org_name4"
)

final_result <- melt_by_chunk(df = fac, 
                              chunk_size = 50000, 
                              cols_to_convert = columns_to_convert, 
                              index_col = "REGISTRY_ID", 
                              add_keep_col = "PRIMARY_NAME",
                              dedup = TRUE)

# if org_name is null, impute primary name
fac_cleaned <- final_result %>%
  mutate(org_name = ifelse(is.na(org_name) | org_name == "", PRIMARY_NAME, org_name)) %>%
  distinct(REGISTRY_ID, org_name, .keep_all = TRUE)

write.csv(fac_cleaned, "../../data/step4_fuzzy_match_to_facility/temp/long_format_facility.csv", row.names = FALSE)
