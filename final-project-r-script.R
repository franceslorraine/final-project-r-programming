# ================================
# Initialization
# ================================

# Global variables
action <- "I"
file_name <- file.path(
  "data",
  paste0(
    "student_performance_records_",
    format(Sys.Date(), "%Y-%m-%d"),
    ".csv"
  )
)
in_memory_df <- NULL

# Initialize Data
initialize <- function() {
  
  # Create project directories
  dir.create("data", showWarnings = FALSE)
  dir.create("plots", showWarnings = FALSE)

  # Install missing packages
  packages <- c("dplyr", "ggplot2")
  
  missing_packages <- packages[
    !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(missing_packages) > 0) {
    install.packages(missing_packages)
  }
  
  # Load necessary libraries
  library(dplyr)
  library(ggplot2)
  
  # Initialize empty data frame with 10 required columns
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
  
  # Assign empty data frame to global environment
  assign("in_memory_df", student_df, envir = globalenv())
  
  # Create an empty CSV file if it does not exist
  if (!file.exists(file_name)) {
    write.csv(
      student_df,
      file = file_name,
      row.names = FALSE,
      quote = TRUE
    )
  }
  
  # Initialize ID counter
  initialize_id_counter()
  
  cat("\n==============================================\n")
  cat("       SYSTEM INITIALIZED SUCCESSFULLY\n")
  cat("==============================================\n")
  cat("Dataset initialized with 0 student records.\n")
  cat("Number of attributes: 10\n")
  cat("----------------------------------------------\n\n")
  
  invisible(in_memory_df)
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
    FinalAverage = c(89.7, 77.2, 92.2, 71.3, 85.2, 95.2, 74.7, 83.8, 66.8, 90.7),
    Remarks = c(
      "Passed", "Passed", "Passed", "Failed", "Passed",
      "Passed", "Failed", "Passed", "Failed", "Passed"
    ),
    DateRecorded = as.Date(c(
      "2026-09-14", "2026-09-15", "2026-09-16", "2026-09-17", "2026-09-18",
      "2026-09-14", "2026-09-15", "2026-09-16", "2026-09-17", "2026-09-18"
    )),
    stringsAsFactors = FALSE
  )
  
  assign("in_memory_df", seeded_rows, envir = globalenv())
  # Synchronize ID counter with seeded records
  initialize_id_counter()
}

# ================================
# Helper/Util Functions
# ================================

# ================================
# Menu
# ================================

show_menu <- function() {
  
  cat("\n")
  cat("==============================================\n")
  cat("  STUDENT PERFORMANCE & ACADEMIC ANALYTICS\n")
  cat("==============================================")
  
  cat("\n")
  cat("                 MAIN MENU\n")
  cat("----------------------------------------------\n")
  cat("  [1] Add Student Record\n")
  cat("  [2] View All Records\n")
  cat("  [3] Search / Filter Records\n")
  cat("  [4] Update Student Grades\n")
  cat("  [5] Delete Student Record\n")
  cat("  [6] Save Records to CSV\n")
  cat("  [7] Load Records from CSV\n")
  cat("  [8] Statistical Summary\n")
  cat("  [9] Data Visualization\n")
  cat("  [Q] Quit Program\n")
  cat("----------------------------------------------")
}

# ID Counter for Persistent ID Generator
# Uses existing records for persistence

current_year <- 2026L
last_generated_id <- 0

initialize_id_counter <- function() {
  
  # Reset counter before checking existing records
  last_generated_id <<- 0
  
  if (nrow(in_memory_df) > 0) {
    
    existing_ids <- as.character(in_memory_df$StudentId)
    
    # Get IDs generated for the current year
    current_year_ids <- existing_ids[
      startsWith(existing_ids, as.character(current_year))
    ]
    
    if (length(current_year_ids) > 0) {
      
      # Extract the numeric suffix after the year
      suffixes <- suppressWarnings(
        as.integer(substring(current_year_ids, 5))
      )
      
      suffixes <- suffixes[!is.na(suffixes)]
      
      if (length(suffixes) > 0) {
        last_generated_id <<- max(suffixes)
      }
    }
  }
  
  invisible(last_generated_id)
}
# Unique ID generator
generate_uuid <- function() {
  
  last_generated_id <<- last_generated_id + 1
  
  as.integer(
    paste0(current_year, sprintf("%03d", last_generated_id))
  )
}

# ================================
# Student ID Validation
# ================================

get_existing_student_id <- function() {
  
  repeat {
    
    input_id <- trimws(
      readline(prompt = "Enter Student ID: ")
    )
    
    # Input validation
    if (
      input_id == "" ||
      !grepl("^[0-9]+$", input_id)
    ) {
      cat("Invalid input. Enter a valid numeric Student ID.\n")
      next
    }
    
    numeric_id <- suppressWarnings(as.numeric(input_id))
    
    if (
      !is.finite(numeric_id) ||
      numeric_id <= 0 ||
      numeric_id > .Machine$integer.max
    ) {
      cat("Invalid Student ID. Enter a positive integer.\n")
      next
    }
    
    student_id <- as.integer(numeric_id)
    
    # Record validation
    if (!(student_id %in% in_memory_df$StudentId)) {
      cat(sprintf("Student ID %s does not exist.\n", student_id))
      next
    }
    
    return(student_id)
  }
}

# ================================
# CSV Persistence
# ================================

# Load and read csv file
load_from_csv <- function(csv_file = NULL) {
  
  cat("\n==============================================\n")
  cat("             LOAD RECORDS FROM CSV\n")
  cat("==============================================\n")
  cat("Please select the CSV file you want to load.\n\n")
  
  # Select CSV file if no filename is provided
  if (is.null(csv_file)) {
    csv_file <- tryCatch(
      file.choose(),
      error = function(e) ""
    )
  }
  
  if (length(csv_file) != 1 || is.na(csv_file) || !nzchar(csv_file)) {
    cat("\nFile selection cancelled.\n\n")
    return(invisible(NULL))
  }
  
  if (!file.exists(csv_file)) {
    cat("\nSelected file does not exist.\n\n")
    return(invisible(NULL))
  }
  
  # Read CSV file with error handling
  loaded_df <- tryCatch(
    {
      read.csv(
        file = csv_file,
        stringsAsFactors = FALSE
      )
    },
    error = function(e) {
      cat("\n==============================================\n")
      cat("             CSV LOADING FAILED\n")
      cat("==============================================\n")
      cat("Unable to read the selected CSV file.\n")
      cat(sprintf("Error Details: %s\n", conditionMessage(e)))
      cat("----------------------------------------------\n\n")
      
      return(NULL)
    }
  )
  
  if (is.null(loaded_df)) {
    readline(prompt = "Press [Enter] to return to the main menu...")
    return(invisible(NULL))
  }
  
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
  
  # Restore expected data types for an empty CSV
  if (nrow(loaded_df) == 0) {
    
    loaded_df <- data.frame(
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
    
  } else {
    
    # Convert columns to their expected data types
    numeric_columns <- c(
      "StudentId", "YearLevel", "MidtermGrade",
      "FinalExamGrade", "AttendanceRate", "FinalAverage"
    )
    
    for (column in numeric_columns) {
      loaded_df[[column]] <- suppressWarnings(
        as.numeric(loaded_df[[column]])
      )
    }
    
    loaded_df$FullName <- as.character(loaded_df$FullName)
    loaded_df$Program <- as.character(loaded_df$Program)
    loaded_df$Remarks <- as.character(loaded_df$Remarks)
    
    # Convert DateRecorded to Date data type
    loaded_df$DateRecorded <- as.Date(
      loaded_df$DateRecorded,
      format = "%Y-%m-%d"
    )
    
    # Validate numeric values
    if (any(!is.finite(as.matrix(loaded_df[numeric_columns])))) {
      message("Error: CSV contains missing or invalid numeric values.")
      return(invisible(in_memory_df))
    }
    
    # Validate Student IDs
    if (any(
      loaded_df$StudentId <= 0 |
      loaded_df$StudentId != floor(loaded_df$StudentId)
    ) || anyDuplicated(loaded_df$StudentId)) {
      message("Error: CSV contains invalid or duplicate Student IDs.")
      return(invisible(in_memory_df))
    }
    
    # Validate Year Level
    if (any(
      loaded_df$YearLevel < 1 |
      loaded_df$YearLevel > 4 |
      loaded_df$YearLevel != floor(loaded_df$YearLevel)
    )) {
      message("Error: Year Level must be between 1 and 4.")
      return(invisible(in_memory_df))
    }
    
    # Validate grades and attendance
    grade_columns <- c(
      "MidtermGrade", "FinalExamGrade",
      "FinalAverage", "AttendanceRate"
    )
    
    if (any(
      as.matrix(loaded_df[grade_columns]) < 0 |
      as.matrix(loaded_df[grade_columns]) > 100
    )) {
      message("Error: Grades and Attendance Rate must be between 0 and 100.")
      return(invisible(in_memory_df))
    }
    
    # Validate text fields
    if (any(
      is.na(loaded_df$FullName) |
      !nzchar(trimws(loaded_df$FullName)) |
      is.na(loaded_df$Program) |
      !nzchar(trimws(loaded_df$Program))
    )) {
      message("Error: FullName and Program cannot be empty.")
      return(invisible(in_memory_df))
    }
    
    # Validate Remarks
    if (any(
      is.na(loaded_df$Remarks) |
      !loaded_df$Remarks %in% c("Passed", "Failed")
    )) {
      message("Error: Remarks must be Passed or Failed.")
      return(invisible(in_memory_df))
    }
    
    # Validate DateRecorded
    if (any(is.na(loaded_df$DateRecorded))) {
      message("Error: CSV contains invalid or missing dates.")
      return(invisible(in_memory_df))
    }
    
    # Validate FinalAverage and Remarks consistency
    expected_average <- (
      loaded_df$MidtermGrade * 0.40
    ) + (
      loaded_df$FinalExamGrade * 0.60
    )
    
    if (any(abs(loaded_df$FinalAverage - expected_average) > 0.01)) {
      message("Error: FinalAverage does not match the computed grades.")
      return(invisible(in_memory_df))
    }
    
    expected_remarks <- ifelse(
      expected_average >= 75,
      "Passed",
      "Failed"
    )
    
    if (any(loaded_df$Remarks != expected_remarks)) {
      message("Error: Remarks do not match the FinalAverage.")
      return(invisible(in_memory_df))
    }
    
    # Convert StudentId and YearLevel to integer
    loaded_df$StudentId <- as.integer(loaded_df$StudentId)
    loaded_df$YearLevel <- as.integer(loaded_df$YearLevel)
  }
  
  # Assign validated records to in-memory data frame
  assign("in_memory_df", loaded_df, envir = globalenv())
  
  # Synchronize ID counter with loaded records
  initialize_id_counter()
  
  cat("\n==============================================\n")
  cat("          DATA LOADED SUCCESSFULLY\n")
  cat("==============================================\n")
  cat(sprintf("File Loaded    : %s\n", basename(csv_file)))
  cat(sprintf("Records Loaded : %d\n", nrow(loaded_df)))
  cat("----------------------------------------------\n")
  cat("The selected CSV data is now available in memory.\n")
  cat("Your previous in-memory records have been replaced.\n")
  cat("----------------------------------------------\n\n")
  
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  return(in_memory_df)
}

# Save In-Memory Data Frame to CSV File
save_to_csv <- function(
    df = in_memory_df,
    csv_file = file_name
) {
  
  if (is.null(df)) {
    cat("\nNo dataset available to save.\n\n")
    return(invisible(NULL))
  }
  
  cat("\n==============================================\n")
  cat("             SAVE RECORDS TO CSV\n")
  cat("==============================================\n")
  
  # Ask user to choose a filename and save location
  if (is.null(csv_file)) {
    cat("Please choose where to save your CSV file.\n")
    
    csv_file <- tryCatch(
      file.choose(new = TRUE),
      error = function(e) ""
    )
  }
  
  # Check if file selection was cancelled
  if (length(csv_file) != 1 || is.na(csv_file) || !nzchar(csv_file)) {
    cat("\nFile saving cancelled.\n\n")
    return(invisible(NULL))
  }
  
  # Automatically add .csv extension if missing
  if (!grepl("\\.csv$", csv_file, ignore.case = TRUE)) {
    csv_file <- paste0(csv_file, ".csv")
  }
  
  # Save data frame
  tryCatch(
    {
      write.csv(
        df,
        file = csv_file,
        row.names = FALSE,
        quote = TRUE
      )
      
      cat("\n==============================================\n")
      cat("          DATA SAVED SUCCESSFULLY\n")
      cat("==============================================\n")
      cat(sprintf("Records Saved : %d\n", nrow(df)))
      cat(sprintf(
        "File Location : %s\n",
        normalizePath(csv_file, winslash = "/", mustWork = FALSE)
      ))
      cat("----------------------------------------------\n\n")
    },
    error = function(e) {
      cat("\nUnable to save the CSV file.\n")
      cat(sprintf("Error Details: %s\n\n", conditionMessage(e)))
    }
  )
  
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  invisible(TRUE)
}

# ================================
# CRUD Functions
# ================================

# Add Record
add_record <- function() {
  # Get input data with validations
  cat("\n==============================================\n")
  cat("              ADD STUDENT RECORD\n")
  cat("==============================================\n")
  cat("Please provide the student's information below.\n\n")
  
  full_name <- ""
  
  while (nchar(trimws(full_name)) == 0) {
    full_name <- readline(prompt = "Full Name: ")
    
    if (nchar(trimws(full_name)) == 0) {
      cat("Invalid input. Full name cannot be empty.\n")
    }
  }
  full_name <- trimws(full_name)
  
  program <- ""
  
  repeat {
    program <- trimws(readline(prompt = "Program: "))
    
    if (program == "") {
      cat("Invalid input. Program cannot be empty.\n")
      
    } else if (!grepl("^[A-Za-z][A-Za-z .&()'-]*$", program)) {
      cat("Invalid input. Program must contain letters and valid characters only.\n")
      
    } else {
      break
    }
  }
  
  program <- toupper(program)
  
  year_level <- NA_integer_
  
  while (is.na(year_level)) {
    
    input <- suppressWarnings(
      as.numeric(readline(prompt = "Year Level (1-4): "))
    )
    
    if (
      length(input) != 1 ||
      !is.finite(input) ||
      input %% 1 != 0 ||
      input < 1 ||
      input > 4
    ) {
      cat("Invalid input. Please enter a whole number between 1 and 4.\n")
      next
    }
    
    year_level <- as.integer(input)
  }
  
  midterm_grade <- NA_real_
  
  while (is.na(midterm_grade)) {
    
    input <- suppressWarnings(
      as.numeric(readline(prompt = "Midterm Grade (0-100): "))
    )
    
    if (
      length(input) != 1 ||
      !is.finite(input) ||
      input < 0 ||
      input > 100
    ) {
      cat("Invalid input. Please enter a grade between 0 and 100.\n")
      next
    }
    
    midterm_grade <- input
  }
  
  final_exam_grade <- NA_real_
  
  while (is.na(final_exam_grade)) {
    
    input <- suppressWarnings(
      as.numeric(readline(prompt = "Final Exam Grade (0-100): "))
    )
    
    if (
      length(input) != 1 ||
      !is.finite(input) ||
      input < 0 ||
      input > 100
    ) {
      cat("Invalid input. Please enter a grade between 0 and 100.\n")
      next
    }
    
    final_exam_grade <- input
  }
  
  attendance_rate <- NA_real_
  
  while (is.na(attendance_rate)) {
    
    input <- suppressWarnings(
      as.numeric(readline(prompt = "Attendance Rate (0-100): "))
    )
    
    if (
      length(input) != 1 ||
      !is.finite(input) ||
      input < 0 ||
      input > 100
    ) {
      cat("Invalid input. Please enter a percentage between 0 and 100.\n")
      next
    }
    
    attendance_rate <- input
  }
  
  final_average <- (midterm_grade * 0.40) +
    (final_exam_grade * 0.60)
  
  remarks <- if (final_average >= 75) {
    "Passed"
  } else {
    "Failed"
  }
  
  # Append to existing CSV
  new_student <- data.frame(
    StudentId = generate_uuid(),
    FullName = full_name,
    Program = program,
    YearLevel = year_level,
    MidtermGrade = midterm_grade,
    FinalExamGrade = final_exam_grade,
    AttendanceRate = attendance_rate,
    FinalAverage = final_average,
    Remarks = remarks,
    DateRecorded = Sys.Date(),
    stringsAsFactors = FALSE
  )
  
  assign("in_memory_df", rbind(in_memory_df, new_student), envir = globalenv())
  
  # Display success message
  cat("\n----------------------------------------------\n")
  cat("[SUCCESS] Student record added successfully!\n")
  cat("----------------------------------------------\n")
  
  cat(sprintf("Student ID: %s\n", new_student$StudentId))
  cat(sprintf("Student Name: %s\n", new_student$FullName))
  cat(sprintf("Final Average: %.2f\n", new_student$FinalAverage))
  cat(sprintf("Remarks: %s\n", new_student$Remarks))
  
  cat("\nReminder: Save your changes using option 6.\n\n")
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  invisible(new_student)
  
}

# View All Student Records
view_records <- function() {
  
  cat("\n==============================================\n")
  cat("              STUDENT RECORDS\n")
  cat("==============================================\n")
  
  if (is.null(in_memory_df)) {
    cat("No dataset available.\n\n")
    return(invisible(NULL))
  }
  
  if (nrow(in_memory_df) == 0) {
    cat("The student data frame is currently empty.\n")
    cat("Displaying the initialized data structure...\n\n")
  } else {
    cat(sprintf(
      "Displaying all %d student record(s)...\n\n",
      nrow(in_memory_df)
    ))
  }
  
  View(in_memory_df)
  
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  invisible(in_memory_df)
}

# Search or Filter Student Records
search_records <- function() {
  
  if (is.null(in_memory_df) || nrow(in_memory_df) == 0) {
    cat("\nNo student records available to search.\n")
    cat("Please add or load student records first.\n\n")
    return(invisible(NULL))
  }
  
  cat("\n==============================================\n")
  cat("          SEARCH / FILTER RECORDS\n")
  cat("==============================================\n")
  cat("You may filter records using Program or Remarks.\n")
  cat("Leave a field blank if you do not want to use it.\n\n")
  
  # Get and normalize user input
  program <- toupper(
    trimws(readline(prompt = "Program: "))
  )
  
  remarks <- ""
  
  while (TRUE) {
    remarks <- toupper(
      trimws(readline(prompt = "Remarks (Passed/Failed): "))
    )
    
    if (
      !nzchar(remarks) ||
      remarks %in% c("PASSED", "FAILED")
    ) {
      break
    }
    
    cat("Invalid input. Please enter Passed, Failed, or leave blank.\n")
  }
  
  # Apply filters
  filtered_student_df <- in_memory_df
  
  if (nzchar(program)) {
    filtered_student_df <- filtered_student_df |>
      dplyr::filter(
        toupper(trimws(Program)) == program
      )
  }
  
  if (nzchar(remarks)) {
    filtered_student_df <- filtered_student_df |>
      dplyr::filter(
        toupper(trimws(Remarks)) == remarks
      )
  }
  
  # Display results
  cat("\n----------------------------------------------\n")
  
  if (nrow(filtered_student_df) == 0) {
    cat("No matching student records found.\n")
  } else {
    cat(sprintf(
      "%d matching student record(s) found.\n",
      nrow(filtered_student_df)
    ))
    
    View(filtered_student_df)
  }
  
  cat("----------------------------------------------\n\n")
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  invisible(filtered_student_df)
}

# Update Student Grades
update_grades <- function() {
  
  if (is.null(in_memory_df) || nrow(in_memory_df) == 0) {
    cat("\nNo student records available for updating.\n\n")
    return(invisible(NULL))
  }
  
  cat("\n==============================================\n")
  cat("              UPDATE STUDENT GRADES\n")
  cat("==============================================\n")
  
  # Validate input and check record existence
  student_id <- get_existing_student_id()
  
  # Locate existing student record
  row_index <- which(in_memory_df$StudentId == student_id)
  
  if (length(row_index) == 0) {
    cat("\nStudent record not found.\n\n")
    return(invisible(NULL))
  }
  
  existing_record <- in_memory_df[row_index, , drop = FALSE]
  
  # Display existing student information
  cat("\n----------------------------------------------\n")
  cat("             EXISTING STUDENT RECORD\n")
  cat("----------------------------------------------\n")
  
  cat(sprintf("Student ID       : %s\n", existing_record$StudentId))
  cat(sprintf("Full Name        : %s\n", existing_record$FullName))
  cat(sprintf("Program          : %s\n", existing_record$Program))
  cat(sprintf("Year Level       : %d\n", existing_record$YearLevel))
  cat(sprintf("Midterm Grade    : %.2f\n", existing_record$MidtermGrade))
  cat(sprintf("Final Exam Grade : %.2f\n", existing_record$FinalExamGrade))
  cat(sprintf("Final Average    : %.2f\n", existing_record$FinalAverage))
  cat(sprintf("Remarks          : %s\n", existing_record$Remarks))
  
  cat("----------------------------------------------\n")
  cat("Enter the new grades below.\n")
  cat("The existing grades are shown for reference.\n\n")
  
  # Input validation for Midterm Grade
  midterm_grade <- NA_real_
  
  while (is.na(midterm_grade)) {
    
    input <- trimws(
      readline(prompt = sprintf(
        "New Midterm Grade (Current: %.2f): ",
        existing_record$MidtermGrade
      ))
    )
    
    value <- suppressWarnings(as.numeric(input))
    
    if (
      input == "" ||
      length(value) != 1 ||
      !is.finite(value) ||
      value < 0 ||
      value > 100
    ) {
      cat("Invalid grade. Please enter a number between 0 and 100.\n")
    } else {
      midterm_grade <- value
    }
  }
  
  # Input validation for Final Exam Grade
  final_exam_grade <- NA_real_
  
  while (is.na(final_exam_grade)) {
    
    input <- trimws(
      readline(prompt = sprintf(
        "New Final Exam Grade (Current: %.2f): ",
        existing_record$FinalExamGrade
      ))
    )
    
    value <- suppressWarnings(as.numeric(input))
    
    if (
      input == "" ||
      length(value) != 1 ||
      !is.finite(value) ||
      value < 0 ||
      value > 100
    ) {
      cat("Invalid grade. Please enter a number between 0 and 100.\n")
    } else {
      final_exam_grade <- value
    }
  }
  
  # Recalculate Final Average and Remarks
  final_average <- (midterm_grade * 0.40) +
    (final_exam_grade * 0.60)
  
  remarks <- if (final_average >= 75) {
    "Passed"
  } else {
    "Failed"
  }
  
  # Update the existing student record
  in_memory_df$MidtermGrade[row_index] <<- midterm_grade
  in_memory_df$FinalExamGrade[row_index] <<- final_exam_grade
  in_memory_df$FinalAverage[row_index] <<- final_average
  in_memory_df$Remarks[row_index] <<- remarks
  
  # Display update confirmation
  cat("\n==============================================\n")
  cat("       STUDENT GRADES UPDATED SUCCESSFULLY\n")
  cat("==============================================\n")
  
  cat(sprintf("Student ID       : %s\n", student_id))
  cat(sprintf(
    "Midterm Grade    : %.2f -> %.2f\n",
    existing_record$MidtermGrade,
    midterm_grade
  ))
  cat(sprintf(
    "Final Exam Grade : %.2f -> %.2f\n",
    existing_record$FinalExamGrade,
    final_exam_grade
  ))
  cat(sprintf(
    "Final Average    : %.2f -> %.2f\n",
    existing_record$FinalAverage,
    final_average
  ))
  cat(sprintf(
    "Remarks          : %s -> %s\n",
    existing_record$Remarks,
    remarks
  ))
  
  cat("----------------------------------------------\n")
  cat("Reminder: Save your changes using option 6.\n\n")
  
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  invisible(in_memory_df[row_index, , drop = FALSE])
}

# Delete Student Record
delete_record <- function() {
  
  if (is.null(in_memory_df) || nrow(in_memory_df) == 0) {
    cat("\nNo student records available for deletion.\n\n")
    return(invisible(NULL))
  }
  
  cat("\n==============================================\n")
  cat("              DELETE STUDENT RECORD\n")
  cat("==============================================\n")
  
  # Validate input and check record existence
  student_id <- get_existing_student_id()
  
  # Locate existing student record
  row_index <- which(in_memory_df$StudentId == student_id)
  
  if (length(row_index) == 0) {
    cat("\nStudent record not found.\n\n")
    return(invisible(NULL))
  }
  
  existing_record <- in_memory_df[row_index, , drop = FALSE]
  
  # Display student information before deletion
  cat("\n----------------------------------------------\n")
  cat("          STUDENT RECORD TO BE DELETED\n")
  cat("----------------------------------------------\n")
  
  cat(sprintf("Student ID       : %s\n", existing_record$StudentId))
  cat(sprintf("Full Name        : %s\n", existing_record$FullName))
  cat(sprintf("Program          : %s\n", existing_record$Program))
  cat(sprintf("Year Level       : %d\n", existing_record$YearLevel))
  cat(sprintf("Midterm Grade    : %.2f\n", existing_record$MidtermGrade))
  cat(sprintf("Final Exam Grade : %.2f\n", existing_record$FinalExamGrade))
  cat(sprintf("Final Average    : %.2f\n", existing_record$FinalAverage))
  cat(sprintf("Remarks          : %s\n", existing_record$Remarks))
  
  cat("----------------------------------------------\n")
  
  # Ask for deletion confirmation
  confirmation <- ""
  
  while (!(confirmation %in% c("Y", "N"))) {
    
    confirmation <- toupper(
      trimws(
        readline(
          prompt = sprintf(
            "Are you sure you want to delete this student record? [Y/N]: "
          )
        )
      )
    )
    
    if (!(confirmation %in% c("Y", "N"))) {
      cat("Invalid input. Please enter Y or N.\n")
    }
  }
  
  # Cancel deletion
  if (confirmation == "N") {
    cat("\nRecord deletion cancelled.\n")
    readline(prompt = "\nPress [Enter] to return to the main menu...")
    return(invisible(NULL))
  }
  
  # Delete the existing record
  assign(
    "in_memory_df",
    in_memory_df[-row_index, , drop = FALSE],
    envir = globalenv()
  )
  
  # Display deletion confirmation
  cat("\n==============================================\n")
  cat("       STUDENT RECORD DELETED SUCCESSFULLY\n")
  cat("==============================================\n")
  
  cat(sprintf("Deleted Student ID : %s\n", student_id))
  cat(sprintf(
    "Deleted Student    : %s\n",
    existing_record$FullName
  ))
  cat(sprintf(
    "Remaining Records  : %d\n",
    nrow(in_memory_df)
  ))
  
  cat("----------------------------------------------\n")
  cat("Reminder: Save your changes using option 6.\n\n")
  
  readline(prompt = "Press [Enter] to return to the main menu...")
  
  invisible(NULL)
}

# ================================
# Statistical Summary Modules
# ================================

compute_summary_metrics <- function(df) {
  
  df |>
    dplyr::summarise(
      
      Records = dplyr::n(),
      
      Mean = if (sum(is.finite(FinalAverage)) > 0) {
        round(mean(FinalAverage, na.rm = TRUE), 2)
      } else {
        NA_real_
      },
      
      Median = if (sum(is.finite(FinalAverage)) > 0) {
        round(stats::median(FinalAverage, na.rm = TRUE), 2)
      } else {
        NA_real_
      },
      
      SD = if (sum(is.finite(FinalAverage)) >= 2) {
        round(stats::sd(FinalAverage, na.rm = TRUE), 2)
      } else {
        NA_real_
      },
      
      HighestFinalAverage = if (sum(is.finite(FinalAverage)) > 0) {
        max(FinalAverage, na.rm = TRUE)
      } else {
        NA_real_
      },
      
      LowestFinalAverage = if (sum(is.finite(FinalAverage)) > 0) {
        min(FinalAverage, na.rm = TRUE)
      } else {
        NA_real_
      },
      
      PassingRate = if (sum(!is.na(Remarks)) > 0) {
        mean(Remarks[!is.na(Remarks)] == "Passed") * 100
      } else {
        NA_real_
      }
    )
}


# ================================
# Summary Table Formatter
# ================================

print_summary_table <- function(summary_df, include_program = FALSE) {
  
  if (is.null(summary_df) || nrow(summary_df) == 0) {
    cat("\nNo summary data available.\n")
    return(invisible(NULL))
  }
  
  # Prepare display values
  display_df <- data.frame(
    Records = as.character(summary_df$Records),
    Mean = formatC(summary_df$Mean, format = "f", digits = 2),
    Median = formatC(summary_df$Median, format = "f", digits = 2),
    SD = formatC(summary_df$SD, format = "f", digits = 2),
    Highest = formatC(summary_df$HighestFinalAverage, format = "f", digits = 2),
    Lowest = formatC(summary_df$LowestFinalAverage, format = "f", digits = 2),
    PassingRate = paste0(
      formatC(summary_df$PassingRate, format = "f", digits = 2),
      "%"
    ),
    check.names = FALSE
  )
  
  # Replace missing values with N/A
  display_df[] <- lapply(display_df, function(x) {
    x[is.na(x) | trimws(x) == "NA"] <- "N/A"
    x
  })
  
  if (include_program) {
    display_df <- cbind(
      Program = as.character(summary_df$Program),
      display_df
    )
  }
  
  # Define column headers
  headers <- c(
    if (include_program) "Program",
    "Records",
    "Mean",
    "Median",
    "SD",
    "Highest",
    "Lowest",
    "Passing Rate"
  )
  
  # Calculate appropriate column widths
  column_widths <- mapply(
    function(header, values) {
      max(nchar(header), nchar(values))
    },
    headers,
    display_df
  )
  
  # Generate table borders
  border <- paste0(
    "+",
    paste(
      vapply(column_widths, function(width) {
        paste(rep("-", width + 2), collapse = "")
      }, character(1)),
      collapse = "+"
    ),
    "+"
  )
  
  # Generate table rows
  format_row <- function(values, widths, left_align = FALSE) {
    
    formatted_values <- mapply(
      function(value, width, column) {
        
        if (left_align && column == 1) {
          sprintf(paste0("%-", width, "s"), value)
        } else {
          sprintf(paste0("%", width, "s"), value)
        }
        
      },
      values,
      widths,
      seq_along(values),
      USE.NAMES = FALSE
    )
    
    paste0("| ", paste(formatted_values, collapse = " | "), " |")
  }
  
  # Display table
  cat("\n")
  cat(border, "\n")
  cat(format_row(headers, column_widths, TRUE), "\n")
  cat(border, "\n")
  
  for (i in seq_len(nrow(display_df))) {
    cat(
      format_row(
        as.character(display_df[i, ]),
        column_widths,
        include_program
      ),
      "\n"
    )
  }
  
  cat(border, "\n\n")
  
  invisible(display_df)
}


# ================================
# Overall Statistical Summary
# ================================

summarize_overall <- function(df = in_memory_df) {
  
  if (nrow(df) == 0) {
    cat("\nNo records available for summary.\n")
    return(invisible(NULL))
  }
  
  summary_df <- compute_summary_metrics(df)
  
  cat("\n==============================================\n")
  cat("          OVERALL STATISTICAL SUMMARY\n")
  cat("==============================================\n")
  
  print_summary_table(summary_df)
  
  invisible(summary_df)
}


# ================================
# Per-Program Statistical Summary
# ================================

summarize_by_program <- function(df = in_memory_df) {
  
  if (nrow(df) == 0) {
    cat("\nNo records available for summary.\n")
    return(invisible(NULL))
  }
  
  summary_df <- df |>
    dplyr::group_by(Program) |>
    compute_summary_metrics() |>
    dplyr::ungroup()
  
  cat("\n==============================================\n")
  cat("        STATISTICAL SUMMARY BY PROGRAM\n")
  cat("==============================================\n")
  
  print_summary_table(summary_df, include_program = TRUE)
  
  invisible(summary_df)
}


# ================================
# Statistical Summary Menu
# ================================

statistical_summary <- function() {
  
  if (is.null(in_memory_df) || nrow(in_memory_df) == 0) {
    cat("\nNo student records available for statistical summary.\n")
    cat("Please add or load student records first.\n\n")
    return(invisible(NULL))
  }
  
  repeat {
    
    cat("\n==============================================\n")
    cat("           STATISTICAL SUMMARY\n")
    cat("==============================================\n")
    
    cat("  [1] Overall Summary\n")
    cat("  [2] Per-Program Summary\n")
    cat("  [3] Both Summaries\n")
    cat("  [Q] Return to Main Menu\n")
    
    cat("----------------------------------------------\n")
    
    choice <- toupper(
      trimws(readline(prompt = "Select an option: "))
    )
    
    if (choice == "Q") {
      cat("\nReturning to the main menu...\n\n")
      break
    }
    
    if (!(choice %in% c("1", "2", "3"))) {
      cat("\nInvalid selection. Please choose 1, 2, 3, or Q.\n")
      next
    }
    
    cat("\nGenerating selected statistical summary...\n")
    
    switch(
      choice,
      "1" = summarize_overall(),
      "2" = summarize_by_program(),
      "3" = {
        summarize_overall()
        summarize_by_program()
      }
    )
    
    cat("\nStatistical summary generation completed.\n")
    cat("You may select another summary or return to the main menu.\n")
    readline(prompt = "Press [Enter] to continue...")
  }
  
  invisible(NULL)
}

# ================================
# Data Visualization
# ================================

# Themes
project_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold",
        size = 16
      ),
      plot.subtitle = ggplot2::element_text(
        hjust = 0.5,
        size = 10,
        color = "gray40"
      ),
      plot.caption = ggplot2::element_text(
        hjust = 0.5,
        size = 9,
        color = "gray50"
      ),
      axis.title = ggplot2::element_text(face = "bold"),
      axis.text = ggplot2::element_text(color = "gray25"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(15, 20, 15, 20)
    )
}

# Bar Chart: Passed vs Failed by Program
visualize_bar_chart <- function(
    df = in_memory_df,
    out_file = "plots/passed_vs_failed_by_program.png",
    save_plot = TRUE
) {
  if (is.null(df) || nrow(df) == 0) {
    cat("No records available for visualization.\n")
    return(invisible(NULL))
  }
  
  plot_data <- df |>
    dplyr::mutate(
      Program = toupper(trimws(as.character(Program))),
      Remarks = dplyr::case_when(
        tolower(trimws(as.character(Remarks))) == "passed" ~ "Passed",
        tolower(trimws(as.character(Remarks))) == "failed" ~ "Failed",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::filter(!is.na(Program), nzchar(Program), !is.na(Remarks)) |>
    dplyr::mutate(
      Program = factor(Program),
      Remarks = factor(Remarks, levels = c("Passed", "Failed"))
    ) |>
    dplyr::count(Program, Remarks, name = "Count", .drop = FALSE)
  
  if (nrow(plot_data) == 0) {
    cat("No valid Program/Remarks records available for visualization.\n")
    return(invisible(NULL))
  }
  
  dodge_pos <- ggplot2::position_dodge(width = 0.72)
  
  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = Program, y = Count, fill = Remarks)
  ) +
    ggplot2::geom_col(position = dodge_pos, width = 0.65) +
    ggplot2::geom_text(
      ggplot2::aes(label = Count),
      position = dodge_pos,
      vjust = -0.5,
      size = 4,
      fontface = "bold"
    ) +
    ggplot2::scale_fill_manual(
      values = c("Passed" = "#2A9D8F", "Failed" = "#E76F51"),
      drop = FALSE
    ) +
    ggplot2::scale_y_continuous(
      breaks = function(x) unique(floor(pretty(x))),
      expand = ggplot2::expansion(mult = c(0, 0.15))
    ) +
    ggplot2::labs(
      title = "Student Performance by Academic Program",
      subtitle = sprintf(
        "Distribution of passing and failing students (n = %d)",
        sum(plot_data$Count)
      ),
      x = "Academic Program",
      y = "Number of Students",
      fill = "Academic Result"
    ) +
    project_theme() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  
  print(p)
  
  if (save_plot) {
    ggplot2::ggsave(
      filename = out_file,
      plot = p,
      width = 9,
      height = 6,
      dpi = 300,
      bg = "white"
    )
    cat(sprintf("Graph saved to %s\n", out_file))
  }
  invisible(p)
}

# Scatter Plot: Attendance Rate vs Final Average
visualize_scatter_plot <- function(
    df = in_memory_df,
    out_file = "plots/attendance_vs_final_average.png",
    save_plot = TRUE,
    full_scale = TRUE
) {
  if (is.null(df) || nrow(df) == 0) {
    cat("No records available for visualization.\n")
    return(invisible(NULL))
  }
  
  plot_data <- df |>
    dplyr::mutate(
      AttendanceRate = suppressWarnings(as.numeric(AttendanceRate)),
      FinalAverage = suppressWarnings(as.numeric(FinalAverage)),
      Remarks = dplyr::case_when(
        tolower(trimws(as.character(Remarks))) == "passed" ~ "Passed",
        tolower(trimws(as.character(Remarks))) == "failed" ~ "Failed",
        TRUE ~ NA_character_
      ),
      Remarks = factor(Remarks, levels = c("Passed", "Failed"))
    ) |>
    dplyr::filter(!is.na(AttendanceRate), !is.na(FinalAverage))
  
  if (nrow(plot_data) == 0) {
    cat("No valid AttendanceRate/FinalAverage records available for visualization.\n")
    return(invisible(NULL))
  }
  
  n_obs <- nrow(plot_data)
  has_trend <- n_obs >= 2 && dplyr::n_distinct(plot_data$AttendanceRate) >= 2
  has_variance_y <- dplyr::n_distinct(plot_data$FinalAverage) >= 2
  
  if (has_trend && has_variance_y) {
    r_val <- stats::cor(plot_data$AttendanceRate, plot_data$FinalAverage)
    r2_val <- r_val^2
    subtitle_text <- sprintf(
      "Linear regression trend (r = %.2f, R^2 = %.2f, n = %d)",
      r_val, r2_val, n_obs
    )
  } else if (has_trend) {
    subtitle_text <- sprintf(
      "Constant FinalAverage across attendance values (n = %d)",
      n_obs
    )
  } else {
    subtitle_text <- sprintf(
      "At least 2 distinct AttendanceRate values are needed for a trendline (n = %d)",
      n_obs
    )
  }
  
  caption_text <- if (n_obs >= 3 && has_trend) {
    "Each point represents one student. The line represents the linear regression trend.\nShaded band shows the 95% confidence interval. Dashed line marks the 75.00 passing threshold."
  } else if (has_trend) {
    "Each point represents one student. The line represents the linear regression trend.\nDashed line marks the 75.00 passing threshold."
  } else {
    "Each point represents one student. Dashed line marks the 75.00 passing threshold."
  }
  
  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = AttendanceRate, y = FinalAverage)
  ) +
    ggplot2::geom_hline(
      yintercept = 75,
      linetype = "dashed",
      color = "gray45",
      linewidth = 0.6
    ) +
    ggplot2::geom_point(
      ggplot2::aes(color = Remarks),
      size = 3.5,
      alpha = 0.85
    ) +
    ggplot2::scale_color_manual(
      values = c("Passed" = "#2A9D8F", "Failed" = "#E76F51"),
      na.value = "gray50",
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Attendance and Academic Performance",
      subtitle = subtitle_text,
      x = "Attendance Rate (%)",
      y = "Final Average",
      color = "Academic Result",
      caption = caption_text
    ) +
    project_theme()
  
  if (has_trend) {
    p <- p + ggplot2::geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = (n_obs >= 3),
      color = "#264653",
      linewidth = 1.1
    )
  }
  
  if (full_scale) {
    p <- p +
      ggplot2::scale_x_continuous(
        breaks = seq(0, 100, 20),
        labels = function(x) paste0(x, "%")
      ) +
      ggplot2::scale_y_continuous(breaks = seq(0, 100, 20)) +
      ggplot2::coord_cartesian(xlim = c(0, 100), ylim = c(0, 100))
  } else {
    p <- p +
      ggplot2::scale_x_continuous(labels = function(x) paste0(x, "%"))
  }
  
  print(p)
  
  if (save_plot) {
    ggplot2::ggsave(
      filename = out_file,
      plot = p,
      width = 9,
      height = 6,
      dpi = 300,
      bg = "white"
    )
    cat(sprintf("Graph saved to %s\n", out_file))
  }
  invisible(p)
}

# ================================
# Data Visualization Menu
# ================================

data_visualization <- function() {
  
  if (is.null(in_memory_df) || nrow(in_memory_df) == 0) {
    cat("\nNo student records available for visualization.\n")
    cat("Please add or load student records first.\n\n")
    return(invisible(NULL))
  }
  
  repeat {
    
    cat("\n==============================================\n")
    cat("              DATA VISUALIZATION\n")
    cat("==============================================\n")
    
    cat("  [1] Bar Chart - Passed vs. Failed Students\n")
    cat("  [2] Scatter Plot - Attendance vs. Final Average\n")
    cat("  [3] Generate Both Visualizations\n")
    cat("  [Q] Return to Main Menu\n")
    
    cat("----------------------------------------------\n")
    
    choice <- toupper(
      trimws(readline(prompt = "Select an option: "))
    )
    
    if (choice == "Q") {
      cat("\nReturning to the main menu...\n\n")
      break
    }
    
    if (!(choice %in% c("1", "2", "3"))) {
      cat("\nInvalid selection. Please choose 1, 2, 3, or Q.\n")
      next
    }
    
    cat("\nGenerating selected visualization(s)...\n\n")
    
    switch(
      choice,
      "1" = visualize_bar_chart(),
      "2" = visualize_scatter_plot(),
      "3" = {
        visualize_bar_chart()
        visualize_scatter_plot()
      }
    )
    
    cat("\nVisualization process completed.\n")
    cat("You may select another visualization or return to the main menu.\n")
    readline(prompt = "Press [Enter] to continue...")
  }
  
  invisible(NULL)
}

# ================================
# Main Function
# ================================

initialize()

# Optional for faster live demo
is_seed_data <- readline(prompt = "Do you want to seed the data frame [Y/N]? ")
if (is_seed_data == "Y") seed_student_df()

while(TRUE) {
  show_menu()
  action <- toupper(
    trimws(readline(prompt = "Select an option: "))
  )
  
  if (action == "Q") {
    
    cat("You may have unsaved changes.\n")
    cat("To keep your latest changes, save your records using option 6 before exiting.\n")
    
    confirmation <- ""
    
    while (!(confirmation %in% c("Y", "N"))) {
      confirmation <- toupper(
        trimws(
          readline(prompt = "Are you sure you want to exit the program? [Y/N]: ")
        )
      )
      
      if (!(confirmation %in% c("Y", "N"))) {
        cat("Invalid response. Please enter Y for Yes or N for No.\n")
      }
    }
    
    if (confirmation == "Y") {
      cat("Exiting... Thank you for using the Student Performance & Academic Analytics System!\n")
      break
    } else {
      cat("Exit cancelled. Returning to the main menu...\n")
      next
    }
  }
  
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
    cat(sprintf("Invalid action: %s. Please choose an option from the menu.\n", action))  )
}
