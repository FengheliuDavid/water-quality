# this file conducts fuzzy match

print("running...")


.libPaths("~/R/libs")
# install.packages("fuzzyjoin", repos = "https://cran.r-project.org", lib = "~/R/libs")
# install.packages("dplyr", repos = "https://cran.r-project.org", lib = "~/R/libs")
# install.packages("stringr", repos = "https://cran.r-project.org", lib = "~/R/libs")
# install.packages("tidyverse", repos = "https://cran.r-project.org", lib = "~/R/libs")
# install.packages("glue", repos = "https://cran.r-project.org", lib = "~/R/libs")
# install.packages("tidyr", repos = "https://cran.r-project.org", lib = "~/R/libs")

library(fuzzyjoin)
library(dplyr)
library(stringr)
library(glue)
#library(tidyverse)
print("package loaded")


# Define the relative path
# setwd(dirname(rstudioapi::getActiveDocumentContext()$path))


########################################################
##################### load the data ####################
########################################################

# deals data
raw_sdc_1926 <- read.csv("./deals_with_PE_identifiers_v3.csv")
# sdc344 <- read.csv("./standardized_sdc_344.csv", encoding="UTF-8")
sdc1926 <- read.csv("./standardized_sdc_1926.csv", encoding="UTF-8")
sdc1926 <- sdc1926 %>%
  distinct(target_name, .keep_all = TRUE) %>%
  left_join(raw_sdc_1926 %>% select(master_deal_no, target_name, acquirer_name, dateann),
            by = "target_name") %>%
  mutate(unique_id = row_number())

cat("Number of rows:", nrow(sdc1926), "\n")
cat("Column names:", paste(colnames(sdc1926), collapse = ", "), "\n")

# EPA linking tables
fac_cleaned <- read.csv("./long_format_facility_standardized.csv", encoding="UTF-8")
dandb <- read.csv("./standardized_db.csv")
# df_1926 <- read.csv("./matched_data_1926.csv")

print("data read in memory")


#########################################################
##################### match the data ####################
#########################################################


print("matching...")
source("../../tools/data_analysis_tools/fuzzy_match/fuzzy_match.R")
source("../../tools/data_analysis_tools/fuzzy_match/fuzzy_match_one_to_many.R")

# apply the function to PE deals 
#sdc344_fuzzy_matched <- fuzzy_match(sdc344, fac_cleaned, 
#                                 "std_target_name", "org_name", 
#                                 "./matched_data.csv",
#                                 chunking = TRUE, 
#                                 chunk_size = 20) %>%
#                        select(target_name, org_name, everything())

#write.csv(sdc344_fuzzy_matched, "./sdc344_fuzzy_matched.csv", row.names = FALSE)


# apply the function to all deals 
#sdc1926_fuzzy_matched <- fuzzy_match(sdc1926, fac_cleaned, 
#                                 "std_target_name", "org_name", 
#                                 "./matched_data.csv",
#                                 chunking = TRUE, 
#                                 chunk_size = 20) %>%
#                        select(target_name, org_name, everything())
#
#write.csv(sdc1926_fuzzy_matched, "./sdc1926_fuzzy_matched.csv", row.names = FALSE)


# apply the function: one to many match 
sdc_fuzzy_matched_1n <- fuzzy_match_one_to_many(sdc1926, fac_cleaned, 
                                 "std_target_name", "std_org_name", 
                                 "./matched_data.csv",
                                 threshold = 0.15,
                                 chunking = TRUE, 
                                 chunk_size = 200)

sdc_fuzzy_matched_1n <- sdc_fuzzy_matched_1n %>%
  select(target_name, org_name, everything())

write.csv(sdc_fuzzy_matched_1n, "./matched_data_general_1n.csv", row.names = FALSE)


print("data saved.")


# supplement the match with  d&b linking table
fuzzy_match_sup_1n <- fuzzy_match_one_to_many(sdc1926, dandb, 
                               "std_target_name", "std_dandb_header_name", 
                               "./matched_data_sup.csv",
                               threshold = 0.15,
                               chunking = TRUE, 
                               chunk_size = 200)

fuzzy_match_sup_1n <- fuzzy_match_sup_1n %>%
  select(target_name, std_dandb_header_name, everything())

write.csv(fuzzy_match_sup_1n, "./matched_data_general_sup_1n.csv", row.names = FALSE)

print("data saved.")









