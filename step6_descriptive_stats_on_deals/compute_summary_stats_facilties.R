
# install.packages("fuzzyjoin")
library(fuzzyjoin)
library(dplyr)
library(stringr)
library(glue)
library(tidyverse)
library(data.table)
library(lubridate)
library(ggplot2)
library(readxl)


# Clear memory
rm(list = ls())


# Define the relative path
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
getwd()


########################################################
##################### load the data ####################
########################################################

df_pe <- read_excel("./pe_deals/matched_data_pe_combined_1n_llm_checked_manual_checked.xlsx") # 700
#df_all <- read.csv("../../data/step4_fuzzy_match_to_facility/matched_data_1926_sup_manually_checked.csv", encoding="UTF-8")

colnames(df_pe)

##################### summarize PE deals ##################

df_pe_utility <- df_pe %>%  # 208
  filter(category == "provide water utilities")

length(unique(df_pe_utility$master_deal_no)) # 13

### group by category
summary_table <- df_pe %>%
  group_by(category) %>%
  summarise(
    number_of_facilities = n()
  )

write.csv(summary_table, "./pe_deals_summary_facility.csv", row.names = FALSE)

### summarize by year
summary_pe_by_year <- df_pe %>%
  mutate(dateann = as.Date(dateann, format = "%m/%d/%Y")) %>% 
  mutate(year = year(dateann)) %>%
  mutate(is_water_utility = ifelse(category == "provide water utilities", 1, 0)) %>%
  group_by(year) %>%
  summarise(
    num_facilities = n(),
    num_deals = n_distinct(master_deal_no),
    num_utilities = sum(is_water_utility == 1, na.rm = TRUE),
    num_utility_deals = n_distinct(master_deal_no[is_water_utility == 1]),
    .groups = "drop"
  ) %>%
  arrange(desc(year))  # Reverses the year order


write.csv(summary_pe_by_year, 
          "./pe_deals_summary_by_year.csv", 
          row.names = FALSE)







# 
# 
# 
# #################### summarize the df_all ########################
# 
# summary_utilities <- df_all %>%
#   mutate(
#     group = ifelse(is_water_utility == 1, "water_utility", "other")
#   ) %>%
#   group_by(group) %>%
#   summarise(
#     number_of_deals = n(),
#     matched_deals = sum(match == 1, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   bind_rows(
#     summarise(., 
#               group = "Total",
#               number_of_deals = sum(number_of_deals),
#               matched_deals = sum(matched_deals))
#   )
# 
# print(summary_utilities)
# 
# write.csv(summary_utilities, 
#           "../../data/step5_descriptive_stats_on_deals/all_deals_summary.csv", 
#           row.names = FALSE)
# 
# 
# ### summarize by year
# summary_all_by_year <- df_all %>%
#   mutate(dateann = as.Date(dateann, format = "%m/%d/%Y")) %>% 
#   mutate(year = year(dateann)) %>%
#   group_by(year) %>%
#   summarise(
#     number_of_deals = n(),
#     matched_deals = sum(match == 1, na.rm = TRUE),
#     utility_deals = sum(is_water_utility == 1, na.rm = TRUE),
#     matched_utility_deals = sum(match == 1 & is_water_utility == 1, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   arrange(desc(year))  # Reverses the year order
# 
# write.csv(summary_all_by_year, 
#           "../../data/step5_descriptive_stats_on_deals/summary_all_by_year.csv", 
#           row.names = FALSE)
# 
# 
# ### create pie charts to breakdown the industries
# 
# major_sectors <- c("Energy and Power", "Financials", "Industrials", "Materials", "Government and Agencies")
# 
# df_all <- df_all %>%
#   mutate(acquirer_major_industries = ifelse(atf_macro_desc %in% major_sectors,
#                                             atf_macro_desc,
#                                             "Other"),
#          match_water_utility = if_else(match == 1 & is_water_utility == 1, 1, 0),
#          broad_apublic = if_else(apublic %in% c("Govt.", "Inv.", "J.V."), "govt or indiv or J.V.", apublic)
#          )
# 
# 
# 
# plot_pie_charts <- function(df, col1, col2, filter_col = NULL, filter_val = NULL) {
#   
#   # Optional filtering
#   if (!is.null(filter_col) && !is.null(filter_val)) {
#     df <- df %>% filter(.data[[filter_col]] == filter_val)
#   }
#   
#   # Pie chart for col1
#   df1 <- df %>%
#     count(.data[[col1]]) %>%
#     mutate(label = n)
#   
#   p1 <- ggplot(df1, aes(x = "", y = n, fill = .data[[col1]])) +
#     geom_col(width = 1) +
#     coord_polar(theta = "y") +
#     geom_text(aes(label = label), position = position_stack(vjust = 0.5), size = 4) +
#     labs(title = paste(col1, "Breakdown"), x = NULL, y = NULL) +
#     theme_void() +
#     theme(legend.position = "bottom")+
#     guides(fill = guide_legend(title = NULL))
#   
#   print(p1)
#   
#   # Pie chart for col2
#   df2 <- df %>%
#     count(.data[[col2]]) %>%
#     mutate(label = n)
#   
#   p2 <- ggplot(df2, aes(x = "", y = n, fill = .data[[col2]])) +
#     geom_col(width = 1) +
#     coord_polar(theta = "y") +
#     geom_text(aes(label = label), position = position_stack(vjust = 0.5), size = 4) +
#     labs(title = paste(col2, "Breakdown"), x = NULL, y = NULL) +
#     theme_void() +
#     theme(legend.position = "bottom")+
#     guides(fill = guide_legend(title = NULL))
#   
#   print(p2)
# }
# 
# 
# 
# plot_pie_charts(df_all, col1 = "broad_apublic", col2 = "acquirer_major_industries", 
#                 filter_col = "match", filter_val = 1)
# 
# plot_pie_charts(df_all, col1 = "broad_apublic", col2 = "acquirer_major_industries", 
#                 filter_col = NULL, filter_val = NULL)
# 
# plot_pie_charts(df_all, col1 = "broad_apublic", col2 = "acquirer_major_industries", 
#                 filter_col = "match_water_utility", filter_val = 1)
# 
# plot_pie_charts(df_all, col1 = "broad_apublic", col2 = "acquirer_major_industries", 
#                 filter_col = "is_water_utility", filter_val = 1)
# 
# 
# 
# 
# df_raw <- read.csv("../../data/step1_identify_water_deals/water_supply_chain_buyout_v3.csv", 
#                    encoding="UTF-8") %>% 
#   select('master_deal_no','apublic','atf_macro_desc')
# 
# 
# df_pe <- df_pe %>%
#   left_join(df_raw, by='master_deal_no') %>% 
#   mutate(acquirer_major_industries = ifelse(atf_macro_desc %in% major_sectors,
#                                             atf_macro_desc,
#                                             "Other"),
#          is_water_utility= if_else(category== "provide water utilities", 1, 0),
#          broad_apublic = if_else(apublic %in% c("Govt.", "Inv.", "J.V."), "govt or indiv or J.V.", apublic)
#   )
# 
# plot_pie_charts(df_pe, col1 = "broad_apublic", col2 = "acquirer_major_industries", 
#                 filter_col = "is_water_utility", filter_val = 1)
# 
# plot_pie_charts(df_pe, col1 = "broad_apublic", col2 = "acquirer_major_industries", 
#                 filter_col = NULL, filter_val = NULL)
