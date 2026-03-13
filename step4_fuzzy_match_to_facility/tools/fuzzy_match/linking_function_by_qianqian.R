library(stringr)
library(dplyr)
library(tibble)
library(tidyr)
library(reticulate)

# indicate that we want to use a specific condaenv
# indicate the path of Python interpretor
Sys.which("python")
# reticulate::use_python("C:/Program Files/Python39/python.exe")
reticulate::use_python(Sys.which("python"))

# import fuzzywuzzy.fuzz from python
fuzz = reticulate::import("fuzzywuzzy.fuzz")


##################################################################################################
# function to clean up fuzzy match column (usually is the company name)
##################################################################################################

clean_name <- function(name){
  
  # create a list of common words
  common_words = c("association", "co", "company", "corp", "corporation", "gmbh", "gp", "grp",  
                   "group", "hldgs", "holding", "holdings", "inc", "incorporated", "international", "intl",
                   "limited", "ltd", "llc", "llp", "pvt", "services", "svcs", "worldwide",
                   "ag")
  
  # name to lower case
  name = tolower(name)
  
  # "c v s" to "cvs" & "abc l l c" to "abc llc"
  name = gsub("(?<=\\b\\w)\\s(?=\\w\\b)", "", name, perl = TRUE)
  
  # split by space
  name = strsplit(name, " ")[[1]]
  
  # remove all the punctuations
  name = str_replace_all(name, "[[:punct:]]", "")
  
  # remove all the common words
  name = name[!name %in% c(common_words, "")]
  
  # combine to get cleaned name
  name = paste(name, collapse = " ")
  
  return(name)
}


##################################################################################################
# function to link two datasets
##################################################################################################

### remeber to put exact match columns in order - put reliable company identifiers in front
### e.g., cusip is more reliable than ticker, so exact_match_on_1 = c("cusip", "ticker")
### - we first try to match as much as possible through cusip
### - for the remaining ones that are not matched through cusip, we turn to ticker

# dataset_1 & dataset_2 are datasets to be linked together
# exact_match_on_1 & exact_match_on_2 must be at least 1 column & at most 3 columns
# fuzzy_match_on_1 & fuzzy_match_on_2 must be NULL or 1 column
# fuzzy_match_threshold ranges from 0 to 100
# date_match_on_1 & date_match_on_2 must be NULL or a date range - two date columns
# date_format is used in as.Date(..., date_format)
# date_1_within_date_2 == TRUE: the date ranges of dataset_1 fall within the date ranges of dataset_2; if FALSE, dataset_2 is within dataset_1
# drop_duplicates == TRUE: rank by score and keep the highest
# unique_dataset_1 == TRUE: keep data points in dataset_1 unique; if FALSE, keep data points in dataset_2 unique

# maximum number of possible scores (n = number of exact match columns + fuzzy_match(0/1) + date_match(0/1)): 
## 2^n - 1 if no fuzzy match or date match
## 2^n - 2 if no date match but fuzzy match | no fuzzy match but date match
## 2^n - 4 if have both fuzzy match and date match

linking <- function(dataset_1, dataset_2, 
                    exact_match_on_1 = NULL, exact_match_on_2 = NULL, 
                    fuzzy_match_on_1 = NULL, fuzzy_match_on_2 = NULL, fuzzy_match_threshold = 60,
                    date_match_on_1 = NULL, date_match_on_2 = NULL, date_format = "%Y-%m-%d", date_1_within_date_2 = TRUE,
                    drop_duplicates = FALSE, unique_dataset_1 = TRUE){
  
  # Error messages
  if(length(exact_match_on_1) != length(exact_match_on_2)){
    stop("different number of exact match columns")
  }
  
  if(length(exact_match_on_1) > 3){
    stop("exact match on at most 3 columns")
  }
  
  if(length(exact_match_on_1) == 0){
    stop("exact match on at least 1 column")
  }
  
  if(length(fuzzy_match_on_1) > 1 | length(fuzzy_match_on_2) > 1){
    stop("fuzzy match on at most 1 column")
    
  }
  if(length(fuzzy_match_on_1) != length(fuzzy_match_on_2)){
    stop("missing fuzzy match column for one dataset")
  }
  
  if(length(date_match_on_1) != length(date_match_on_2)){
    stop("incorrect date columns")
  }
  
  if(!is.null(date_match_on_1) && length(date_match_on_1) != 2){
    stop("date input must be a date range - two columns")
  }
  
  # if the matching columns from two datasets share one column name, then add a suffix
  for (i in 1:length(exact_match_on_1)){
    
    if (exact_match_on_1[i] == exact_match_on_2[i]){
      dataset_1 = dataset_1 %>% rename(!!sym(paste0(exact_match_on_1[i], "_1")) := !!sym(exact_match_on_1[i]))
      dataset_2 = dataset_2 %>% rename(!!sym(paste0(exact_match_on_2[i], "_2")) := !!sym(exact_match_on_2[i]))
      exact_match_on_1[i] = paste0(exact_match_on_1[i], "_1")
      exact_match_on_2[i] = paste0(exact_match_on_2[i], "_2")
    }
  }
  
  if (!is.null(fuzzy_match_on_1) && fuzzy_match_on_1 == fuzzy_match_on_2){
    
    dataset_1 = dataset_1 %>% rename(!!sym(paste0(fuzzy_match_on_1, "_1")) := !!sym(fuzzy_match_on_1))
    dataset_2 = dataset_2 %>% rename(!!sym(paste0(fuzzy_match_on_2, "_2")) := !!sym(fuzzy_match_on_2))
    fuzzy_match_on_1 = paste0(fuzzy_match_on_1, "_1")
    fuzzy_match_on_2 = paste0(fuzzy_match_on_2, "_2")
  } 
  
  if (!is.null(date_match_on_1)){
    
    if (date_match_on_1[1] == date_match_on_2[1]){
      
      dataset_1 = dataset_1 %>% rename(!!sym(paste0(date_match_on_1[1], "_1")) := !!sym(date_match_on_1[1]))
      dataset_2 = dataset_2 %>% rename(!!sym(paste0(date_match_on_2[1], "_2")) := !!sym(date_match_on_2[1]))
      date_match_on_1[1] = paste0(date_match_on_1[1], "_1")
      date_match_on_2[1] = paste0(date_match_on_2[1], "_2")
      
    }
    
    if (date_match_on_1[2] == date_match_on_2[2]){
      
      dataset_1 = dataset_1 %>% rename(!!sym(paste0(date_match_on_1[2], "_1")) := !!sym(date_match_on_1[2]))
      dataset_2 = dataset_2 %>% rename(!!sym(paste0(date_match_on_2[2], "_2")) := !!sym(date_match_on_2[2]))
      date_match_on_1[2] = paste0(date_match_on_1[2], "_1")
      date_match_on_2[2] = paste0(date_match_on_2[2], "_2")
      
    }
  }
  
  # combine exact & fuzzy match columns
  match_on_1 = c(exact_match_on_1, fuzzy_match_on_1, date_match_on_1)
  match_on_2 = c(exact_match_on_2, fuzzy_match_on_2, date_match_on_2)
  
  # add an index column as identifier, select the matching columns to lower case
  dataset_1 = dataset_1 %>% dplyr::select(all_of(match_on_1)) %>% 
    mutate_all(., .funs = tolower) %>%
    add_column(index_1 = 1:nrow(.)) %>%
    replace(is.na(.), "")
  
  dataset_2 = dataset_2 %>% dplyr::select(all_of(match_on_2)) %>% 
    mutate_all(., .funs = tolower) %>%
    add_column(index_2 = 1:nrow(.)) %>%
    replace(is.na(.), "")
  
  # date columns to date format
  if (!is.null(date_match_on_1)){
    
    if (date_format != "year"){
      dataset_1 = dataset_1 %>% mutate(!!sym(date_match_on_1[1]) := as.Date(!!sym(date_match_on_1[1]), format = date_format),
                                       !!sym(date_match_on_1[2]) := as.Date(!!sym(date_match_on_1[2]), format = date_format))
      
      dataset_2 = dataset_2 %>% mutate(!!sym(date_match_on_2[1]) := as.Date(!!sym(date_match_on_2[1]), format = date_format),
                                       !!sym(date_match_on_2[2]) := as.Date(!!sym(date_match_on_2[2]), format = date_format))      
    }
    
  }
  
  
  # create an empty dataframe to hold the matching results
  df = data.frame()
  
  # create an empty dataframe for score reference
  score_reference = data.frame()
  
  # initialize a score
  score_max = -1
  
  # join the two datasets by the given columns in exact match (loop through all the exact match columns)
  for (i in 1:length(exact_match_on_1)){
    
    dataset_merge = dataset_1 %>% inner_join(dataset_2, by = setNames(exact_match_on_2[i], exact_match_on_1[i])) %>% 
                                  filter(!!sym(exact_match_on_1[i]) != "")
    
    if (nrow(dataset_merge) != 0){
      
      # add a fuzzy match score column
      if (!is.null(fuzzy_match_on_1)){
        
        dataset_merge = dataset_merge %>% rowwise() %>% 
          mutate(fuzzy_match_score = 
                   fuzz$token_sort_ratio(clean_name(!!sym(fuzzy_match_on_1)), clean_name(!!sym(fuzzy_match_on_2))))
      }
      
      # add the matching or not columns for each remaining pairs of columns ----- 1 : matched | 0: not matched
      
      c = 1 + i
      
      while (c <= length(exact_match_on_1)){
        
        column_name = paste0(exact_match_on_1[c], "-", exact_match_on_2[c])
        
        dataset_merge = dataset_merge %>% mutate(!!sym(column_name) := ifelse(!!sym(exact_match_on_1[c]) == !!sym(exact_match_on_2[c]), 1, 0))
        
        c = c + 1
        
      }
      
      if (!is.null(fuzzy_match_on_1)){
        
        column_name = paste0(fuzzy_match_on_1, "-", fuzzy_match_on_2)
        
        dataset_merge = dataset_merge %>% mutate(!!sym(column_name) := ifelse(fuzzy_match_score >= fuzzy_match_threshold, 1, 0))
        
      }
      
      if (!is.null(date_match_on_1)){
        
        column_name = "Date-date"
        
        if (date_1_within_date_2){
          dataset_merge = dataset_merge %>% mutate(!!sym(column_name) := ifelse((!!sym(date_match_on_1[1]) >= !!sym(date_match_on_2[1])) &
                                                                                  (!!sym(date_match_on_1[2]) <= !!sym(date_match_on_2[2])), 1, 0))
        }
        else{
          dataset_merge = dataset_merge %>% mutate(!!sym(column_name) := ifelse((!!sym(date_match_on_1[1]) <= !!sym(date_match_on_2[1])) &
                                                                                  (!!sym(date_match_on_1[2]) >= !!sym(date_match_on_2[2])), 1, 0))
        }
        
      }
      
      # add a column total: total number of matched pairs of columns (except the pairs used in join by)
      # add a column weighted_total: differentiate the cases when total is the same, but match on different columns (doesn't mean too much itself). 
      
      if (length(date_match_on_1) == 2){
        n_col = length(match_on_1) - 1
      }
      else{
        n_col = length(match_on_1)
      }
      
      if (i == n_col){
        
        dataset_merge = dataset_merge %>% mutate(total = 0, weighted_total = 0)
        
      }
      
      else{
        
        dataset_merge = dataset_merge %>% mutate(total = sum(c_across((ncol(.) - (n_col - i - 1)):ncol(.))))
        dataset_merge = dataset_merge %>% as.data.frame() %>% 
          mutate(weighted_total = as.matrix(select(., (ncol(.) - (n_col - i)):(ncol(.) - 1))) %*% seq(n_col - i, 1)^2)       
      }
      
      # add a score column
      score_table = dataset_merge %>% 
        group_by(total, weighted_total) %>% slice(1) %>% ungroup() %>% 
        arrange(desc(total), desc(weighted_total)) %>% 
        mutate(score = row_number() + score_max)
      
      # get matched_on_columns
      join_by_column = paste0(exact_match_on_1[i], "-", exact_match_on_2[i])
      
      if (i == n_col){
        score_table$matched_on_columns = join_by_column
      }
      
      else{
        subset_matched_columns = score_table[,(ncol(score_table) - n_col + i - 2):(ncol(score_table) - 3)]
        score_table$matched_on_columns = apply(subset_matched_columns, 1, function(x) paste(c(join_by_column, names(subset_matched_columns)[x > 0]), collapse = "-"))       
      }
      
      # what kind of matching is represented by each score?
      score_reference = rbind(score_reference, 
                              score_table %>% dplyr::select(score, matched_on_columns) %>% 
                                rowwise() %>%
                                mutate(dataset_1 = paste(str_split(matched_on_columns, "-")[[1]][seq_along(str_split(matched_on_columns, "-")[[1]]) %%2 == 1], collapse = "-"),
                                       dataset_2 = paste(str_split(matched_on_columns, "-")[[1]][seq_along(str_split(matched_on_columns, "-")[[1]]) %%2 == 0], collapse = "-")) %>%
                                dplyr::select(-matched_on_columns))
      
      # add score to the matched datasets
      dataset_merge = dataset_merge %>% left_join(score_table %>% dplyr::select(total, weighted_total, score), by = c("total", "weighted_total")) %>% 
        mutate(!!sym(exact_match_on_2[i]) := !!sym(exact_match_on_1[i])) %>% 
        dplyr::select(index_1, all_of(match_on_1), index_2, all_of(match_on_2), score)
      
      df = rbind(df, dataset_merge)
      
      # update score_max
      score_max = max(dataset_merge$score)
      
    }
    
  }
  
  if (!is.null(fuzzy_match_on_1)){
    dataset_1_remaining = dataset_1 %>% rowwise() %>% mutate(cleaned_name = clean_name(!!sym(fuzzy_match_on_1)))
    dataset_2_remaining = dataset_2 %>% rowwise() %>% mutate(cleaned_name = clean_name(!!sym(fuzzy_match_on_2)))
    
    remaining_join = dataset_1_remaining %>% inner_join(dataset_2_remaining, by = c("cleaned_name" = "cleaned_name"))
    
    if (nrow(remaining_join) != 0){
      if (!is.null(date_match_on_1)){
        if (date_1_within_date_2){
          remaining_join =  remaining_join %>% mutate(date_matched_or_not = ifelse((!!sym(date_match_on_1[1]) >= !!sym(date_match_on_2[1])) &
                                                                                   (!!sym(date_match_on_1[2]) <= !!sym(date_match_on_2[2])), 1, 0))
        }
        else{
          remaining_join = remaining_join %>% mutate(date_matched_or_not = ifelse((!!sym(date_match_on_1[1]) <= !!sym(date_match_on_2[1])) &
                                                                                  (!!sym(date_match_on_1[2]) >= !!sym(date_match_on_2[2])), 1, 0))
        }
        
        name_and_date = remaining_join %>% filter(date_matched_or_not == 1)
        only_name =  remaining_join %>% filter(date_matched_or_not == 0)
        
        if (nrow(name_and_date) != 0){
          score_reference = score_reference %>% 
            add_row(score = score_max + 1, dataset_1 = paste0(fuzzy_match_on_1, "-", "Date"), dataset_2 = paste0(fuzzy_match_on_2, "-", "date"))
          df = rbind(df, name_and_date %>% mutate(score = score_max + 1) %>% dplyr::select(-cleaned_name, -date_matched_or_not))
          if (nrow(only_name) != 0){
            score_reference = score_reference %>% 
              add_row(score = score_max + 2, dataset_1 = fuzzy_match_on_1, dataset_2 = fuzzy_match_on_2)
            df = rbind(df, only_name %>% mutate(score = score_max + 2) %>% dplyr::select(-cleaned_name, -date_matched_or_not))
            }
        }
        else{
          score_reference = score_reference %>% 
            add_row(score = score_max + 1, dataset_1 = fuzzy_match_on_1, dataset_2 = fuzzy_match_on_2)
          df = rbind(df, only_name %>% mutate(score = score_max + 1) %>% dplyr::select(-cleaned_name, -date_matched_or_not))
        }
      }
      else{
        score_reference = score_reference %>% 
          add_row(score = score_max + 1, dataset_1 = fuzzy_match_on_1, dataset_2 = fuzzy_match_on_2)
        
        df = rbind(df, remaining_join %>% mutate(score = score_max + 1) %>% dplyr::select(-cleaned_name))
      }
    }
  }
  
  df = df %>% group_by(index_1, index_2) %>% arrange(score, .by_group = TRUE) %>% slice(1) %>% ungroup() %>% arrange(index_1, score)
  
  if (drop_duplicates){
    
    if (unique_dataset_1){
      df = df %>% group_by(index_1) %>% arrange(score, .by_group = TRUE) %>% slice(1) %>% ungroup()
    }
    else{
      df = df %>% group_by(index_2) %>% arrange(score, .by_group = TRUE) %>% slice(1) %>% ungroup() %>% arrange(index_2, score)
    }
    
  }
  
  missing_percentage_dataset_1 = (1 - round(length(unique(df$index_1)) / nrow(dataset_1), 4)) * 100
  missing_percentage_dataset_2 = (1 - round(length(unique(df$index_2)) / nrow(dataset_2), 4)) * 100
  
  missing_links = data.frame(missing_percentage_dataset_1, missing_percentage_dataset_2)
  colnames(missing_links) = c("dataset_1", "dataset_2")
  rownames(missing_links) = "% of missing links"
  
  score_distribution = data.frame(table(df$score)) %>% mutate(Var1 = as.integer(as.character(Var1)))
  colnames(score_distribution) = c("score", "count")
  score_distribution = score_distribution %>% mutate(percent = round(count / sum(count), 4) * 100) %>%
    left_join(score_reference, by = c("score" = "score"))
  
  
  return(list(df, score_reference, missing_links, score_distribution))
}
