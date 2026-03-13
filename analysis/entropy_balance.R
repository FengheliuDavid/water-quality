# Load packages and data
library(tidyverse)
library(kableExtra)
library(data.table)
library(patchwork)
library(fixest)
library(ebal)

# Load data
data <- readRDS("~/Dropbox/LSW (Diversity Washing)/data/data_merged/data_merged_final.RDS")

# Add indicators for employment violations in year
data <- data %>%
  mutate(employment_violation = as.numeric(number_employment_penalities_goodjobs > 0),
         discrimination_violation = as.numeric(number_discrimination_penalties_goodjobs > 0))

# diversity policy/no target
data <- data %>%
  mutate(div_policy_no_target = as.numeric(div_policy_refinitiv == 1 & div_target_refinitiv %in% c(0, NA))) %>%
  # emissions policy/no target
  mutate(emissions_policy_no_target = as.numeric(emissions_policy_refinitiv == 1 & emissions_target_refinitiv %in% c(0, NA))) %>% 
  # energy policy/no target  
  mutate(energy_eff_policy_no_target = as.numeric(energy_eff_policy_refinitiv == 1 & energy_eff_target_refinitiv %in% c(0, NA))) %>%
  # water policy/no target    
  mutate(water_policy_no_target = as.numeric(water_policy_refinitiv == 1 & water_target_refinitiv %in% c(0, NA)))

# CSR report present
data <- data %>%
  mutate(csr_report = as.numeric(!is.na(dei_count_sum_csr_agg)))
# Twitter account present
data <- data %>%
  mutate(twitter_account = as.numeric(!is.na(tweets_twtr_agg)))

reprisk_cols <- data %>% select(starts_with("reprisk_")) %>% colnames()

data <- data %>%
  # treat non-match as 0s
  mutate_at(.vars = reprisk_cols, .funs = ~ifelse(is.na(.), 0, .)) %>% 
  # create indicators if there is any reprisk incident
  mutate(reprisk_incident_ESG_ind = ifelse(reprisk_incident_ESG_count > 0, 1, reprisk_incident_ESG_count),
         reprisk_incident_hr_ind = ifelse(reprisk_incident_hr_count > 0, 1, reprisk_incident_hr_count),
         reprisk_incident_discrimination_ind = ifelse(reprisk_incident_discrimination_count > 0, 1, reprisk_incident_discrimination_count)
  ) 

# CSR report present
data <- data %>%
  mutate(csr_report = as.numeric(!is.na(dei_count_sum_csr_agg)))
# Twitter account present
data <- data %>%
  mutate(twitter_account = as.numeric(!is.na(tweets_twtr_agg)))

# scale the ownership measure in basis point
data <- data %>% 
  mutate(mf_esg_ownership = coalesce(mf_esg_ownership, 0),
         mf_esg_ownership_byList = coalesce(mf_esg_ownership_byList, 0)) %>% 
  mutate(mf_esg_ownership = 100*mf_esg_ownership,
         mf_esg_ownership_byList = 100*mf_esg_ownership_byList)

data <- data %>% 
  # scale avg metrics
  mutate(avg_num_weasel = 100*avg_num_weasel,
         avg_num_forwardlooking = 100*avg_num_forwardlooking,
         avg_num_numbers = 100*avg_num_numbers,
         sentiment_score_weight_doc = 100*sentiment_score_weight_doc,
         sentiment_score_weight_word = 100*sentiment_score_weight_word) 

# Estimate the models
outcomes <- c("employment_violation", "div_policy_no_target", "diversity_change_lead1",
              "csr_report", "overall_score_refinitiv", "mf_esg_ownership_byList",
              "sentence_num_forwardlooking", "diversity_change_gender_lead1", "sentence_num_weasel")

covs <- c("mkt_cap_comp", "asset_growth", "bk_mkt", "roa", "annual_return","annual_vol")
fes <- c("year", "sic2")

# make the entropy balanced sample
# function to get entropy balancing weights by year
get_weight <- function(yr) {
  
  dt <- data %>% 
    select(gvkey, year, sic2, diversity_washer, all_of(covs)) %>% 
    drop_na()
  
  # get DW label vector
  Y <- dt %>%
    arrange(diversity_washer) %>% 
    filter(year == yr) %>% 
    pull(diversity_washer)
  
  # get covariates
  X <- dt %>%
    filter(year == yr) %>%
    arrange(diversity_washer) %>% 
    select(all_of(covs)) %>% 
    as.matrix()
  
  out <- ebalance(Y, X)
  bind_rows(
    dt %>% 
      # set weights to one for treated observations
      filter(diversity_washer == 1 & year == yr) %>% 
      mutate(wt = 1),
    dt %>%
      filter(diversity_washer == 0 & year == yr) %>% 
      mutate(wt = out$w)
  )
} 

# iterate over our years
dt <- map_dfr(sort(unique(data$year)), get_weight) %>% 
  left_join(data %>% select(gvkey, year, all_of(outcomes), 
                            perc_diverse_full_us, perc_female_full_us, diversity_washer_gender), by = c("gvkey", "year"))

table_5a <- femlm(employment_violation ~ diversity_washer + 
                   .[covs] | year + sic2, data = data, family = "logit", cluster = ~gvkey)

table_5b <- feglm(employment_violation ~ diversity_washer | year + sic2, 
                  data = dt, family = "logit", weights = ~wt, cluster = ~gvkey)

table_6a <- femlm(div_policy_no_target ~ diversity_washer + 
                   .[covs] | .[fes], data = data, family = "logit", cluster = ~gvkey)

table_6b <- feglm(div_policy_no_target ~ diversity_washer | .[fes], 
                 data = dt, family = "logit", weights = ~wt, cluster = ~gvkey)

table_7a <- femlm(csr_report ~ diversity_washer + 
                     .[covs] | .[fes], data = data, family = "logit", cluster = ~gvkey)

table_7b <- feglm(csr_report ~ diversity_washer | .[fes], 
                   data = dt, family = "logit", weights = ~wt, cluster = ~gvkey)

table_8a <- feols(diversity_change_lead1 ~ perc_diverse_full_us + diversity_washer + 
                   .[covs] | .[fes], data = data, cluster = ~gvkey)

table_8b <- feols(diversity_change_lead1 ~ perc_diverse_full_us + diversity_washer | .[fes], 
                  data = dt, weights = ~wt, cluster = ~gvkey)

table_9a <- feols(diversity_change_gender_lead1 ~ perc_female_full_us + diversity_washer_gender + 
                    .[covs] | .[fes], data = data, cluster = ~gvkey)

table_9b <- feols(diversity_change_gender_lead1 ~ perc_female_full_us + diversity_washer_gender | .[fes], 
                  data = dt, weights = ~wt, cluster = ~gvkey)

table_10a <- fepois(sentence_num_forwardlooking ~ diversity_washer +
                    .[covs] | .[fes], data = data, cluster = ~gvkey)

table_10b <- fepois(sentence_num_forwardlooking ~ diversity_washer | .[fes], 
                  data = dt, weights = ~wt, cluster = ~gvkey)

table_11a <- feols(overall_score_refinitiv ~diversity_washer + 
                   .[covs] | .[fes], data = data, cluster = ~gvkey)

table_11b <- feols(overall_score_refinitiv ~diversity_washer | .[fes], 
                  data = dt, weights = ~wt, cluster = ~gvkey)

table_12a <- feols(mf_esg_ownership_byList ~ diversity_washer +  
                    .[covs] | 0, data = data, cluster = ~gvkey)

table_12b <- feols(mf_esg_ownership_byList ~ diversity_washer | 0, 
                   data = dt, weights = ~wt, cluster = ~gvkey)

table_14a <- fepois(sentence_num_weasel ~ diversity_washer +  
                     .[covs] | 0, data = data, cluster = ~gvkey)

table_14b <- fepois(sentence_num_weasel ~ diversity_washer | 0, 
                   data = dt, weights = ~wt, cluster = ~gvkey)

# scale the fraction by 100 -> the unit is now percentage
col_selector <- data %>% colnames() %>% str_subset("topic_fraction")
data <- data %>% 
  mutate_at(.funs = ~ . * 100, .vars = col_selector)

data_raw <- data

perform_transformation <- function(data) {
  data <- data %>% mutate(
    new_topic_fraction_employment_law_and_regulations = 
      topic_fraction_employment_law_and_regulations+ 
      topic_fraction_workplace_safety_regulations_and_compliance+ 
      topic_fraction_employment_law_and_discrimination_legislation+ 
      topic_fraction_age_discrimination_laws_and_releases_in_employment_agreements+
      topic_fraction_gender_neutrality_in_legal_and_contractual_language,
    
    new_topic_fraction_corporate_governance = 
      topic_fraction_corporate_governance_and_board_diversity+
      topic_fraction_corporate_board_diversity_and_nomination_process+
      topic_fraction_board_diversity_and_corporate_governance_policies+
      topic_fraction_executive_biographies_and_professional_achievements,
    
    new_topic_fraction_workplace_culture_and_equity = 
      topic_fraction_corporate_social_responsibility_and_workplace_culture+
      topic_fraction_workplace_diversity_and_inclusion+
      topic_fraction_gender_and_racial_diversity_in_business_leadership+
      topic_fraction_antidiscrimination_policies_and_equal_opportunity_in_employment+
      topic_fraction_diversity_inclusion_and_social_equity,
    
    new_topic_fraction_compensation_and_pay_equity = 
      topic_fraction_executive_compensation_and_internal_pay_equity+
      topic_fraction_employee_compensation_benefits_and_corporate_financial_transactions,
    
    new_topic_fraction_others = 
      topic_fraction_healthcare_medical_research_and_accessibility_services+
      topic_fraction_business_and_finance+
      topic_fraction_real_estate_law_and_financial_regulation+
      topic_fraction_legal_language_related_to_stock_warrants_and_liability
  ) %>% 
    select(-starts_with("topic_fraction_")) %>% 
    rename_with( ~ gsub("new_", "", .), starts_with("new_topic_fraction_"))
  return(data)
}
data <- data_raw %>% 
  mutate(across(all_of(col_selector), ~ replace_na(., 0)))
data <- perform_transformation(data)

# unconditional data
data_unconditional <- data
# conditioning on at least one DEI discussion
# col_selector <- data %>% colnames() %>% str_subset("topic_fraction")
data <- data %>%
  filter_at(.vars = vars(starts_with("topic_fraction")), any_vars(. > 0))

res <- data %>% select(starts_with("topic_fraction_")) %>% 
  rename_all(.funs = ~str_remove(., "topic_fraction_")) %>% 
  summary() 

dt <- dt %>% 
  left_join(data %>% select(gvkey, year, topic_fraction_workplace_culture_and_equity), by = c("gvkey", "year"))

# estimate tables 13
table_13a <- feols(topic_fraction_workplace_culture_and_equity ~ diversity_washer + .[covs] | year + sic2, data = data, cluster = ~gvkey)
table_13b <- feols(topic_fraction_workplace_culture_and_equity ~ diversity_washer | year + sic2, 
                   data = dt, weights = ~wt, cluster = ~gvkey)

# function to get all the data from the models
get_data <- function(table) {
  
  bind_rows(
    broom::tidy(get(paste0("table_", table, "a"))) %>% 
      filter(str_detect(term, "diversity_washer")) %>% 
      mutate(table = paste0("Table ", table)) %>% 
      mutate(type = "As Is"),
    broom::tidy(get(paste0("table_", table, "b"))) %>% 
      filter(str_detect(term, "diversity_washer")) %>% 
      mutate(table = paste0("Table ", table)) %>% 
      mutate(type = "EB"),
  )
}

# vectorize
output <- map_dfr(c(5:14), get_data)

# Order table output by creating factors for table names
output <- output %>% 
  mutate(table = factor(table, levels = paste0("Table ", 5:14)))

# plot
plot <- output %>% 
  ggplot(aes(x = as.factor(type), y = statistic,
             fill = factor(ifelse(type == "As Is", "Highlighted", "Normal")))) + 
  geom_bar(stat="identity", show.legend = F) +
  scale_fill_manual(name = "As Is", values=c("#800000","grey50")) +
  geom_col(show.legend = F) + 
  geom_hline(aes(yintercept = if_else(estimate > 0, 1.96, -1.96)), 
             color = "#8A9045", linetype = "dashed", linewidth = 1) + 
  geom_hline(aes(yintercept = if_else(estimate > 0, 1.65, -1.65)), 
             color = "#155F83", linetype = "dashed", linewidth = 1) + 
  facet_wrap(~table, scales = "free", ncol = 4) + 
  labs(x = "Control Type", y = "T-Statistic") + 
  theme_bw() + 
  theme(axis.title.y = element_text(hjust = 0.5, vjust = 0.5, angle = 360),
        plot.background = element_blank())

ggsave(plot, filename = '~/Dropbox/Apps/Overleaf/Employee Diversity Disclosure/tables_figures/entropy_balance.pdf', 
       width = 8, height = 4, units = 'in')
