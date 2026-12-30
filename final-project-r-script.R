# ================================
# Initialization
# ================================

# Global variables
action <- "I"
file_name <- "student_records.csv"
in_memory_df <- NULL

# Initialize data
initialize <- function() {
  # Install and load necessary libraries
  if (!require(dplyr) || !require(ggplot2)) {
    install.packages(c("dplyr", "ggplot2"))
  }
  
  library(dplyr)
  library(ggplot2)
  
  # Data model specifications (column names)
  student_df <- data.frame(
    StudentId = integer(),
    FullName = character(),
    Program = character(),
    YearLevel = integer(),
    MidtermGrade = numeric(),
    FinalExamGrade = numeric(),
    AttendanceRate = numeric(),
    FinalAverage = numeric(),
    Remarks = character(),
    DateRecorded = as.Date(character())
  )
  
  if (!file.exists(file_name)) write.csv(student_df, file_name, row.names = FALSE)
  
  if (NROW(in_memory_df) == 0) {
    persistent_df <- load_from_csv()
    assign("in_memory_df", persistent_df, envir = globalenv())
  }
}

# Optional seeder (for faster demo)
seed_student_df <- function() {
  seeded_rows <- data.frame(
    StudentId = as.integer(c(
      2026001, 2026002, 2026003, 2026004, 2026005,
      2026006, 2026007, 2026008, 2026009, 2026010
    )),
    FullName = c(
      "Camille Santos",
      "Rafael Mendoza",
      "Bianca Cruz",
      "Marco Villanueva",
      "Sofia Reyes",
      "Gabriel Lim",
      "Denise Navarro",
      "Kenneth Tan",
      "Patricia Bautista",
      "Adrian Ramos"
    ),
    Program = c(
      rep("BSIT", 5),
      rep("BSCS", 5)
    ),
    YearLevel = as.integer(c(1, 2, 2, 3, 4, 1, 2, 3, 3, 4)),
    MidtermGrade = c(88.5, 79.0, 91.0, 72.5, 84.0, 94.0, 76.5, 85.0, 68.0, 89.5),
    FinalExamGrade = c(90.5, 76.0, 93.0, 70.5, 86.0, 96.0, 73.5, 83.0, 66.0, 91.5),
    AttendanceRate = c(96.0, 85.0, 98.0, 78.0, 92.0, 99.0, 81.0, 90.0, 72.0, 95.0),
    FinalAverage = c(89.5, 77.5, 92.0, 71.5, 85.0, 95.0, 75.0, 84.0, 67.0, 90.5),
    Remarks = c(
      "Passed", "Passed", "Passed", "Failed", "Passed",
      "Passed", "Passed", "Passed", "Failed", "Passed"
    ),
    DateRecorded = as.Date(c(
      "2026-09-14", "2026-09-15", "2026-09-16", "2026-09-17", "2026-09-18",
      "2026-09-14", "2026-09-15", "2026-09-16", "2026-09-17", "2026-09-18"
    )),
    stringsAsFactors = FALSE
  )
  
  assign("in_memory_df", seeded_rows, envir = globalenv())
}

# ================================
# Helper/Util Functions
# ================================

# Menu
show_menu <- function() {
  print("Student Performance & Academic Analytics System")
  print("Available Actions")
  print("1 - Add Record")
  print("2 - View All Records")
  print("3 - Filter or Search a Record")
  print("4 - Update Grades")
  print("5 - Delete Record")
  print("6 - Save to CSV")
  print("7 - Load from CSV (Automatic upon startup)")
  print("8 - Statistical Summary")
  print("9 - Data Visualization")
  print("Q - Quit")
}

# Unique ID generator
generate_uuid <- function() {
  
  existing <- in_memory_df
  current_year <- format(Sys.Date(), "%Y")
  
  # Get existing Student IDs as character values
  existing_ids <- as.character(existing$StudentId)
  
  # Filter IDs generated within the current year
  current_year_ids <- existing_ids[
    startsWith(existing_ids, current_year)
  ]
  
  # Generate the next sequential number
  if (length(current_year_ids) == 0) {
    
    next_num <- 1
    
  } else {
    
    suffixes <- as.integer(
      substring(current_year_ids, 5)
    )
    
    next_num <- max(suffixes, na.rm = TRUE) + 1
    
  }
  
  # Combine year and sequential number
  return(as.integer(
    paste0(current_year, sprintf("%03d", next_num))
  ))
}


# ================================
# CSV Persistence
# ================================





# ================================
# CRUD Functions
# ================================





# ================================
# Statistical Summary Modules
# ================================





# ================================
# Data Visualization
# ================================




# ================================
# CSV Persistence
# ================================

# Load and read csv file
load_from_csv <- function(csv_file = file_name) {
  loaded_df <- read.csv(file = csv_file, stringsAsFactors = FALSE)

  # Required CSV columns
  required_columns <- c(
    "StudentId", "FullName", "Program", "YearLevel",
    "MidtermGrade", "FinalExamGrade", "AttendanceRate",
    "FinalAverage", "Remarks", "DateRecorded"
  )

  # Validate CSV column structure
  if (!identical(names(loaded_df), required_columns)) {
    message("Error: Invalid CSV column structure.")
    return(invisible(in_memory_df))
  }

  assign("in_memory_df", loaded_df, envir = globalenv())
  print(sprintf("Data loaded from %s", csv_file))
  return(in_memory_df)
}

# Save in-memory df to csv file
save_to_csv <- function(df = in_memory_df, csv_file = file_name) {
  write.csv(df, file = csv_file, row.names = FALSE, quote = FALSE)
  print(sprintf("Data saved to %s", csv_file))
}

# ================================
# Main Function
# ================================

initialize()

# Optional for faster live demo
is_seed_data <- readline(prompt = "Do you want to seed the data frame [Y/N]? ")
if (is_seed_data == "Y") seed_student_df()

while(action != "Q") {
  show_menu()
  action <- readline(prompt = "Enter your action: ")
  
  if (action == "Q") break
  
  switch(
    action,
    "1" = add_record(),
    "2" = view_records(),
    "3" = search_records(),
    "4" = update_grades(),
    "5" = delete_record(),
    "6" = save_to_csv(),
    "7" = load_from_csv(),
    "8" = statistical_summary(),
    "9" = data_visualization(),
    print(sprintf("Invalid action: %s", action))
  )
}

