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
  
  # check if there are records
  if (nrow(df) == 0) {
    cat("No student records available to update.\n")
    return(df)
  }
  
  cat("\n=== UPDATE STUDENT GRADES ===\n")
  
  # ask for student id
  repeat {
    id_input <- trimws(readline("Enter Student ID (or Q to cancel): "))
    
    if (toupper(id_input) == "Q") {
      cat("Update cancelled.\n")
      return(df)
    }
    
    id_number <- suppressWarnings(as.numeric(id_input))
    
    if (is.na(id_number) || !is.finite(id_number) ||
        id_number != floor(id_number) || id_number < 1) {
      cat("Invalid Student ID. Please enter a valid ID.\n")
      next
    }
    
    student_id <- as.integer(id_number)
    break
  }
  
  # find student record
  index <- which(df$StudentId == student_id)
  
  if (length(index) == 0) {
    cat("Student ID", student_id, "not found.\n")
    return(df)
  }
  
  # display current student information
  cat("\nStudent Record Found:\n")
  print(df[index, , drop = FALSE])
  
  # ask for new Midterm Grade
  repeat {
    midterm_input <- trimws(
      readline("Enter new Midterm Grade (0-100, or Q to cancel): ")
    )
    
    if (toupper(midterm_input) == "Q") {
      cat("Update cancelled.\n")
      return(df)
    }
    
    new_midterm <- suppressWarnings(as.numeric(midterm_input))
    
    if (is.na(new_midterm) || !is.finite(new_midterm) ||
        new_midterm < 0 || new_midterm > 100) {
      cat("Invalid grade. Enter a number from 0 to 100.\n")
      next
    }
    
    break
  }
  
  # ask for new final exam grade
  repeat {
    final_input <- trimws(
      readline("Enter new Final Exam Grade (0-100, or Q to cancel): ")
    )
    
    if (toupper(final_input) == "Q") {
      cat("Update cancelled.\n")
      return(df)
    }
    
    new_final <- suppressWarnings(as.numeric(final_input))
    
    if (is.na(new_final) || !is.finite(new_final) ||
        new_final < 0 || new_final > 100) {
      cat("Invalid grade. Enter a number from 0 to 100.\n")
      next
    }
    
    break
  }
  
  # store previous grades
  old_midterm <- df$MidtermGrade[index]
  old_final <- df$FinalExamGrade[index]
  old_average <- df$FinalAverage[index]
  old_remarks <- df$Remarks[index]
  
  # update grades
  df$MidtermGrade[index] <- new_midterm
  df$FinalExamGrade[index] <- new_final
  
  # recalculate average and remarks
  df$FinalAverage[index] <- compute_average(
    new_midterm, new_final
  )
  
  df$Remarks[index] <- get_remarks(
    df$FinalAverage[index]
  )
  
  # display before & after
  cat("\n=== GRADE UPDATE SUMMARY ===\n")
  
  cat("\nPrevious Grades:\n")
  cat("Midterm:", old_midterm, "\n")
  cat("Final Exam:", old_final, "\n")
  cat("Final Average:", old_average, "\n")
  cat("Remarks:", old_remarks, "\n")
  
  cat("\nUpdated Grades:\n")
  cat("Midterm:", df$MidtermGrade[index], "\n")
  cat("Final Exam:", df$FinalExamGrade[index], "\n")
  cat("Final Average:", df$FinalAverage[index], "\n")
  cat("Remarks:", df$Remarks[index], "\n")
  
  cat("\nStudent grades successfully updated!\n")
  
  return(df)
}


delete_record <- function(df) {
  
  # check if there are records
  if (nrow(df) == 0) {
    cat("No student records available to delete.\n")
    return(df)
  }
  
  cat("\n=== DELETE STUDENT RECORD ===\n")
  
  # ask for Student ID
  repeat {
    id_input <- trimws(readline("Enter Student ID (or Q to cancel): "))
    
    if (toupper(id_input) == "Q") {
      cat("Deletion cancelled.\n")
      return(df)
    }
    
    id_number <- suppressWarnings(as.numeric(id_input))
    
    if (is.na(id_number) || !is.finite(id_number) ||
        id_number != floor(id_number) || id_number < 1) {
      cat("Invalid Student ID. Please enter a valid ID.\n")
      next
    }
    
    student_id <- as.integer(id_number)
    break
  }
  
  # find student record
  index <- which(df$StudentId == student_id)
  
  if (length(index) == 0) {
    cat("Student ID", student_id, "not found.\n")
    return(df)
  }
  
  # display record before deletion
  cat("\nStudent Record Found:\n")
  print(df[index, , drop = FALSE])
  
  repeat {
    confirm <- toupper(trimws(
      readline("\nAre you sure? (Y/N): ")
    ))
    
    if (confirm == "Y") {
      break
    } else if (confirm == "N") {
      cat("Deletion cancelled. Record was not removed.\n")
      return(df)
    } else {
      cat("Invalid input. Please enter Y or N.\n")
    }
  }
  
  # delete the selected record
  df <- df[-index, , drop = FALSE]
  
  cat("\nStudent ID", student_id, "successfully deleted!\n")
  cat("Remaining records:", nrow(df), "\n")
  
  return(df)
}


# ---- MEMBER 4: Statistics ----
show_statistics <- function(df) {
  cat("Statistical Summary: not built yet\n")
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
