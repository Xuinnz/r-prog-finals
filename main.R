# Student Performance & Academic Analytics System
# Final Project - R Programming

library(dplyr)
library(ggplot2)

CSV_PATH <- "data/student_records.csv"

# ---- SHARED SETUP (agree on this together, then do not change it) ----

# Empty 10-column data.frame: 0 pre-defined records
create_empty_records <- function() {
  data.frame(
    StudentId      = integer(),
    FullName       = character(),
    Program        = character(),
    YearLevel      = integer(),
    MidtermGrade   = numeric(),
    FinalExamGrade = numeric(),
    AttendanceRate = numeric(),
    FinalAverage   = numeric(),
    Remarks        = character(),
    DateRecorded   = as.Date(character()),
    stringsAsFactors = FALSE
  )
}

# Rounded to 2 decimals so that 75.00 is always treated as 75.00
compute_average <- function(midterm, final_exam) {
  round(midterm * 0.40 + final_exam * 0.60, 2)
}

get_remarks <- function(average) {
  ifelse(average >= 75, "Passed", "Failed")
}

# ---- MEMBER 1: Add Record ----
add_record <- function(df) {
  cat("Add Record: not built yet\n")
  df
}

# ---- MEMBER 2: View, Search/Filter, Save, Load ----
view_records <- function(df) {
  cat("View All Records: not built yet\n")
}

search_filter <- function(df) {
  cat("Search/Filter: not built yet\n")
}

save_csv <- function(df, path = CSV_PATH) {
  cat("Save CSV: not built yet\n")
}

load_csv <- function(path = CSV_PATH) {
  cat("Load CSV: not built yet\n")
  create_empty_records()
}

# ---- MEMBER 3: Update, Delete ----
update_grades <- function(df) {
  cat("Update Grades: not built yet\n")
  df
}

delete_record <- function(df) {
  cat("Delete Record: not built yet\n")
  df
}

# ---- MEMBER 4: Statistics ----
show_statistics <- function(df) {
  
  # Check if there are student records
  if (nrow(df) == 0) {
    cat("\nNo student records available.\n")
    return(invisible(NULL))
  }
  
  # Calculate the required descriptive statistics
  calculate_stats <- function(data) {
    data %>%
      summarise(
        Students = n(),
        Mean = sprintf("%.2f", mean(FinalAverage)),
        Median = sprintf("%.2f", median(FinalAverage)),
        SD = if (n() > 1) {
          sprintf("%.2f", sd(FinalAverage))
        } else {
          "N/A"
        },
        Highest = sprintf("%.2f", max(FinalAverage)),
        Lowest = sprintf("%.2f", min(FinalAverage)),
        PassingRate = sprintf("%.2f%%",
                              sum(Remarks == "Passed") / n() * 100),
        .groups = "drop"
      )
  }
  
  # Calculate overall statistics
  overall_stats <- calculate_stats(df)
  
  # Calculate statistics per program
  program_stats <- df %>%
    group_by(Program) %>%
    calculate_stats()
  
  # Display the statistical summary
  cat("\n========== STATISTICAL SUMMARY ==========\n")
  
  cat("\nOverall Statistics\n")
  print(as.data.frame(overall_stats), row.names = FALSE)
  
  cat("\nStatistics per Program\n")
  print(as.data.frame(program_stats), row.names = FALSE)
  
  cat("\n=========================================\n")
  
  invisible(NULL)
}

# ---- MEMBER 5: Charts ----
plot_pass_fail <- function(df) {
  cat("Bar Chart: not built yet\n")
}

plot_attendance <- function(df) {
  cat("Scatter Plot: not built yet\n")
}

# ---- MAIN MENU (shared) ----
main <- function() {
  student_records <- create_empty_records()

  repeat {
    cat("\n=== Student Performance & Academic Analytics System ===\n")
    cat("Records in memory:", nrow(student_records), "\n")
    cat("1. Add Record\n2. View All Records\n3. Search/Filter\n")
    cat("4. Update Grades\n5. Delete Record\n6. Save to CSV\n")
    cat("7. Load from CSV\n8. Statistical Summary\n9. Generate Charts\n0. Exit\n")
    choice <- trimws(readline("Choose an option: "))

    if (choice == "0") {
      cat("Goodbye!\n")
      break
    }

    switch(choice,
      "1" = student_records <- add_record(student_records),
      "2" = view_records(student_records),
      "3" = search_filter(student_records),
      "4" = student_records <- update_grades(student_records),
      "5" = student_records <- delete_record(student_records),
      "6" = save_csv(student_records),
      "7" = student_records <- load_csv(),
      "8" = show_statistics(student_records),
      "9" = {
        plot_pass_fail(student_records)
        plot_attendance(student_records)
      },
      cat("Invalid option. Enter a number from 0 to 9.\n")
    )
  }

  invisible(student_records)
}

# To start the system, type main() in the Console after sourcing this file.
