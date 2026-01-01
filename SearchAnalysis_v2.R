R Programming Code

# Function to read all CSV files in a directory and search for values
search_values_in_csv_files <- function(values, directory_path) {
  # Get list of all CSV files in directory and subdirectories
  file_list <- list.files(directory_path, 
                          pattern = "\\.csv$", 
                          full.names = TRUE, 
                          recursive = TRUE)
  
  # Initialize results list
  results <- list()
  
  # Process each CSV file
  for (file_path in file_list) {
    tryCatch({
      # Read the CSV file
      dt <- fread(file_path, encoding = "Latin-1")
      
      # Skip if empty
      if (nrow(dt) == 0) next
      
      # Clean column names (remove spaces)
      setnames(dt, gsub(" ", "_", names(dt)))
      
      # Search for each value in each column
      for (value in values) {
        for (col_name in names(dt)) {
          # Convert column to character and trim whitespace for comparison
          col_values <- trimws(as.character(dt[[col_name]]))
          match_rows <- which(col_values == as.character(value))
          
          if (length(match_rows) > 0) {
            for (row_idx in match_rows) {
              additional_data <- dt[row_idx, ]
              
              # Create result row with all relevant information
              result_row <- data.table(
                file_name = basename(file_path),
                table = tools::file_path_sans_ext(basename(file_path)),
                column = col_name,
                value_found = value,
                row_number = row_idx+1,
                # Include date columns if they exist
                DATUM = if ("DATUM" %in% names(additional_data)) additional_data$DATUM else NA,
                OPNDAT = if ("OPNDAT" %in% names(additional_data)) additional_data$OPNDAT else NA,
                # Include other key columns
                CDX = if ("CDX" %in% names(additional_data)) additional_data$CDX else NA,
                KRFAKNO = if ("KRFAKNO" %in% names(additional_data)) additional_data$KRFAKNO else NA,
                DBBESTEL = if ("DBBESTEL" %in% names(additional_data)) additional_data$DBBESTEL else NA
              )
              
              # Add any additional date columns you want to include
              date_columns <- c("TRANSDATE", "BUDAT", "BLDAT", "CPUDT") # Add others as needed
              for (date_col in date_columns) {
                if (date_col %in% names(additional_data)) {
                  result_row[, (date_col) := additional_data[[date_col]]]
                } else {
                  result_row[, (date_col) := NA]
                }
              }
              
              results[[length(results) + 1]] <- result_row
            }
          }
        }
      }
    }, error = function(e) {
      message(sprintf("Error processing file %s: %s", file_path, e$message))
    })
  }
  
  if (length(results) > 0) {
    final_results <- rbindlist(results, fill = TRUE)
    
    # Convert date columns to consistent format
    date_cols <- c("DATUM", "OPNDAT", "BUDAT", "BLDAT", "CPUDT")
    for (col in date_cols) {
      if (col %in% names(final_results)) {
        final_results[, (col) := as.Date(get(col), origin = "1970-01-01")]
      }
    }
    
    return(final_results)
  } else {
    return(data.table()) # Return empty data.table if no matches found
  }
}



# Example usage
input_values <- c("846100570") # Values to search for
directory_path <- paste0(rawPath, "/USB data/Focus")

# Search all CSV files
results <- search_values_in_csv_files(input_values, directory_path)

# View results with date columns
if (nrow(results) > 0) {
  # Select and order columns for better presentation
  date_columns_present <- intersect(c("DATUM", "OPNDAT", "BDNO","DOKNR"), names(results))
  key_columns <- c("file_name", "table", "column", "value_found", "row_number", date_columns_present, "CDX", "KRFAKNO", "DBBESTEL")
  
  View(results[, ..key_columns])
} else {
  message("No matches found for the input values in any CSV file.")
}

write.xlsx(results,paste0(savedata,"846100570.xlsx"))

