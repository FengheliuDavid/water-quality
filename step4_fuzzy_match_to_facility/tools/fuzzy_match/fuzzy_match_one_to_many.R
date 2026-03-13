library(fuzzyjoin)
library(dplyr)
library(stringr)
library(glue)
library(tidyverse)

fuzzy_match_one_to_many <- function(left, right, left_col, right_col, output_file, 
                        threshold = 5,   # Matching threshold for name_distance
                        chunking = FALSE, chunk_size = NULL) {
  
  # Ensure chunk_size is provided when chunking is enabled
  if (chunking && is.null(chunk_size)) {
    stop("When chunking is enabled, a valid chunk_size must be provided.")
  }
  
  # Prepare the right dataframe
  right <- right %>% 
    mutate(name = !!sym(right_col))
  
  # Initialize an empty dataframe to store results
  all_matches <- tibble()
  
  if (chunking) {
    # Split the left dataframe into chunks
    total_rows <- nrow(left)
    num_chunks <- ceiling(total_rows / chunk_size)
    
    for (i in seq_len(num_chunks)) {
      # Print progress
      cat(sprintf("Processing chunk %d of %d...\n", i, num_chunks))
      
      # Get the current chunk
      start_row <- (i - 1) * chunk_size + 1
      end_row <- min(i * chunk_size, total_rows)
      left_chunk <- left[start_row:end_row, ]
      
      # Add necessary columns to the current chunk
      left_chunk <- left_chunk %>% 
        mutate(name = !!sym(left_col),
               left_id = row_number() + start_row - 1)
      
      # Perform fuzzy join on the current chunk
      joined_data <- stringdist_left_join(
        left_chunk, right,
        by = "name",
        max_dist = threshold,  # Apply the threshold here
        method = "jw",  # Method for fuzzy matching
        distance_col = "name_distance"  # Column to store the string distance
      )
      
      # Keep only the matches that meet the threshold
      valid_matches <- joined_data %>%
        filter(name_distance <= threshold)
      
      # Append the valid matches to the result dataframe
      all_matches <- bind_rows(all_matches, valid_matches)
    }
  } else {
    # Process the entire dataframe without chunking
    left <- left %>% 
      mutate(name = !!sym(left_col),
             left_id = row_number())
    
    # Perform fuzzy join on the entire dataframe
    joined_data <- stringdist_left_join(
      left, right,
      by = "name",
      max_dist = threshold,  # Apply the threshold here
      method = "jw",  # Method for fuzzy matching
      distance_col = "name_distance"  # Column to store the string distance
    )
    
    # Keep only the matches that meet the threshold
    all_matches <- joined_data %>%
      filter(name_distance <= threshold)
  }
  
  # Arrange by distance within each left entity's group
  all_matches <- all_matches %>%
    arrange(left_id, name_distance)
  
  # Save the result to a CSV file
  write_csv(all_matches, output_file)
  
  return(all_matches)
}

# Example usage:
# sdc_fuzzy_matched <- fuzzy_match_one_to_many(sdc_e, 
#                                  fac_cleaned, 
#                                  "std_target_name", 
#                                  "org_name", 
#                                  "./matched_data.csv", 
#                                  threshold = 5,   # Set threshold value
#                                  chunking = TRUE, 
#                                  chunk_size = 10)
