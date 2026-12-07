#!/usr/bin/env Rscript

# clear_data.R - Command to delete AQI and hotspot data files

# Define the data directory
data_dir <- "D:/nanand/Projects/karhutla-probstat/data"

# List of files to delete
files_to_delete <- c(
  "kualitas_udara.rds",
  "kualitas-udara.rds",
  "hotspots.rds",
  "hotspots-download-*.rds"  # Pattern for all hotspot download files
)

# Check if files exist and delete them
for (file_pattern in files_to_delete) {
  # Use glob to match all files matching the pattern
  files <- list.files(data_dir, pattern = file_pattern, full.names = TRUE)
  for (file in files) {
    if (file.exists(file)) {
      cat("Deleting:", basename(file), "\n")
      file.remove(file)
    }
  }
}

cat("Data files deleted successfully.\n")