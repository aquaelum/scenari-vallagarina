# generated using github copilot
# Function to convert DMS to decimal coordinates with flexible punctuation
dms_to_decimal <- function(coord_vector) {
  library(stringr)
  
  # Initialize data frame to store results
  results <- data.frame(
    latitude = numeric(),
    longitude = numeric(),
    original = character(),
    stringsAsFactors = FALSE
  )
  
  for (i in seq_along(coord_vector)) {
    coord_string <- coord_vector[i]
    
    # Split into latitude and longitude by finding the N/S and E/W directions
    # Look for pattern: ...N/S followed by whitespace and ...E/W
    lat_match <- str_match(coord_string, "^(.+[NS])\\s+(.+[EW])$")
    
    if (is.na(lat_match[1, 1])) {
      results[i, ] <- list(latitude = NA, longitude = NA, original = coord_string)
      next
    }
    
    lat_str <- lat_match[1, 2]
    lon_str <- lat_match[1, 3]
    
    # Function to parse individual coordinate
    parse_coordinate <- function(coord, direction) {
      # Extract direction letter (N, S, E, W)
      direction <- str_extract(coord, "[NSEW]$")
      
      # Remove direction letter
      coord <- str_remove(coord, "[NSEW]$")
      coord <- str_trim(coord)
      
      # Split by any punctuation (not alphanumeric or decimal point)
      # First, extract the degree symbol and split
      parts <- str_split(coord, "[^0-9.-]+", simplify = TRUE)
      parts <- parts[parts != ""]  # Remove empty strings
      
      if (length(parts) == 0) return(NA)
      
      degrees <- as.numeric(parts[1])
      
      # Extract minutes and seconds from remaining parts
      minutes <- ifelse(length(parts) >= 2, as.numeric(parts[2]), 0)
      seconds <- ifelse(length(parts) >= 3, as.numeric(parts[3]), 0)
      
      # Handle cases where there might be more precision
      if (is.na(minutes)) minutes <- 0
      if (is.na(seconds)) seconds <- 0
      
      # Convert to decimal
      decimal <- degrees + (minutes / 60) + (seconds / 3600)
      
      # Apply direction (S and W are negative)
      if (direction %in% c("S", "W")) {
        decimal <- -decimal
      }
      
      return(decimal)
    }
    
    # Parse coordinates
    lat <- parse_coordinate(lat_str, "")
    lon <- parse_coordinate(lon_str, "")
    
    results[i, ] <- list(
      latitude = lat,
      longitude = lon,
      original = coord_string
    )
  }
  
  return(results)
}
