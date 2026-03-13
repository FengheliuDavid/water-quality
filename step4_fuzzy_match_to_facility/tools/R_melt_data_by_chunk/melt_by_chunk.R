# this tool melt data by chunk

library(dplyr)
library(tidyverse)

melt_by_chunk <- function(df, chunk_size, cols_to_convert, index_col, add_keep_col, dedup = TRUE) {
  
  # Get total rows and calculate the number of chunks
  total_rows <- nrow(df)
  total_chunks <- ceiling(total_rows / chunk_size)
  
  # Initialize a list to store processed chunks
  processed_chunks <- list()
  
  # Process the dataframe in chunks
  for (i in seq_len(total_chunks)) {
    # Define chunk indices
    start_idx <- (i - 1) * chunk_size + 1
    end_idx <- min(i * chunk_size, total_rows)
    
    # Extract the chunk
    chunk <- df[start_idx:end_idx, ]
    
    # Melt the chunk
    chunk_long <- chunk %>%
      pivot_longer(
        cols = all_of(cols_to_convert),
        names_to = "org_name_type",
        values_to = "org_name"
      ) %>%
      select(!!sym(index_col), add_keep_col, org_name) 
      # %>% filter(!is.na(org_name) & org_name != "")
    
    # Optionally filter out NA/empty values and remove duplicates
    if (dedup) {
      chunk_long <- chunk_long  %>%
        distinct(!!sym(index_col), org_name, .keep_all = TRUE)
    }
    
    # Append the processed chunk to the list
    processed_chunks[[i]] <- chunk_long
    
    # Print progress percentage
    progress <- (i / total_chunks) * 100
    cat(sprintf("Progress: %.2f%%\n", progress))
  }
  
  # Combine all chunks and return the final dataframe
  final_data <- bind_rows(processed_chunks)
  return(final_data)
}

# Example usage:
# final_result <- melt_df_in_chunks(df = fac, 
#                                             chunk_size = 2, 
#                                             cols_to_convert = columns_to_convert, 
#                                             index_col = "REGISTRY_ID", 
#                                             add_keep_col = "PRIMARY_NAME", 
#                                             dedup = TRUE)
