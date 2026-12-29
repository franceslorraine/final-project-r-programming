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
