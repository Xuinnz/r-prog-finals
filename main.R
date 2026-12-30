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

# Keeps asking until the user enters a number from min to max
ask_number <- function(prompt, min, max, whole = FALSE) {
  repeat {
    value <- suppressWarnings(as.numeric(trimws(readline(prompt))))
    if (!is.na(value) && value >= min && value <= max &&
        (!whole || value == round(value))) {
      return(value)
    }
    cat("Invalid input. Enter a", if (whole) "whole number" else "number",
        "from", min, "to", max, "\n")
  }
}

add_record <- function(df) {
  cat("\n--- Add Record ---\n")
  
  repeat {
    full_name <- trimws(readline("Full name: "))
    if (full_name != "") break
    cat("Name cannot be empty.\n")
  }
  
  repeat {
    program <- toupper(trimws(readline("Program (BSIT/BSCS/BSIS): ")))
    if (program %in% c("BSIT", "BSCS", "BSIS")) break
    cat("Invalid program. Enter BSIT, BSCS or BSIS.\n")
  }
  
  year_level <- ask_number("Year level (1-4): ", 1, 4, whole = TRUE)
  midterm    <- ask_number("Midterm grade (0-100): ", 0, 100)
  final_exam <- ask_number("Final exam grade (0-100): ", 0, 100)
  attendance <- ask_number("Attendance rate (0-100): ", 0, 100)
  
  new_id  <- if (nrow(df) == 0) 2026001L else as.integer(max(df$StudentId) + 1)
  average <- compute_average(midterm, final_exam)
  
  new_record <- data.frame(
    StudentId      = new_id,
    FullName       = full_name,
    Program        = program,
    YearLevel      = as.integer(year_level),
    MidtermGrade   = midterm,
    FinalExamGrade = final_exam,
    AttendanceRate = attendance,
    FinalAverage   = average,
    Remarks        = get_remarks(average),
    DateRecorded   = Sys.Date(),
    stringsAsFactors = FALSE
  )
  
  df <- rbind(df, new_record)
  cat("Record added! ID:", new_id, "| Average:", average,
      "| Remarks:", new_record$Remarks, "\n")
  df
}

# ---- MEMBER 2: View, Search/Filter, Save, Load ----
view_records <- function(df) {
  if (nrow(df) == 0) {
    cat("No records found\n")
  } else {
    print(df, row.names = FALSE)
  }
}

search_filter <- function(df) {
  if (nrow(df) == 0) {
    return(view_records(df))
  }

  program <- trimws(readline("Program (press Enter for all): "))
  remarks <- trimws(readline("Remarks (Passed/Failed, press Enter for all): "))

  if (program != "") {
    df <- dplyr::filter(df, toupper(Program) == toupper(program))
  }
  if (remarks != "") {
    df <- dplyr::filter(df, toupper(Remarks) == toupper(remarks))
  }

  view_records(df)
}

save_csv <- function(df, path = CSV_PATH) {
  if (!dir.exists(dirname(path))) {
    dir.create(dirname(path), recursive = TRUE)
  }

  write.csv(df, path, row.names = FALSE)
  cat("Records saved to", path, "\n")
}

load_csv <- function(path = CSV_PATH, fallback = create_empty_records()) {
  if (!file.exists(path)) {
    cat("CSV file not found:", path, "\n")
    return(fallback)
  }

  df <- read.csv(path, stringsAsFactors = FALSE)
  if (nrow(df) == 0) {
    cat("No records found\n")
    return(create_empty_records())
  }

  df$DateRecorded <- as.Date(df$DateRecorded)
  cat("Records loaded from", path, "\n")
  df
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
  if (nrow(df) == 0) {
    cat("No records available for the bar chart.\n")
    return(invisible(NULL))
  }

  chart_data <- as.data.frame(
    table(
      Program = factor(df$Program, levels = c("BSIT", "BSCS", "BSIS")),
      Remarks = factor(df$Remarks, levels = c("Passed", "Failed"))
    )
  )

  p <- ggplot(chart_data, aes(x = Program, y = Freq, fill = Remarks)) +
    geom_col(position = "dodge") +
    scale_fill_manual(
      values = c(
        "Passed" = "#00BFC4",
        "Failed" = "#F8766D"
      )
    ) +
    labs(
      title = "Passed vs. Failed Students by Program",
      x = "Academic Program",
      y = "No. of Students",
      fill = NULL
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(face = "bold"),
      legend.position = "bottom"
    )

  print(p)

  dir.create("plots", showWarnings = FALSE, recursive = TRUE)

  ggsave(
    filename = "plots/pass_fail_chart.png",
    plot = p,
    dpi = 300
  )

  invisible(p)
}

plot_attendance <- function(df) {
  if (nrow(df) == 0) {
    cat("No records available for the scatter plot.\n")
    return(invisible(NULL))
  }
  
  p <- ggplot(df, aes(x = AttendanceRate, y = FinalAverage)) +
    geom_point() +
    geom_smooth(method = "lm") +
    labs(
      title = "Attendance Rate vs. Final Average",
      x = "Attendance Rate (%)",
      y = "Final Average"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(face = "bold")
    )
  
  print(p)
  
  dir.create("plots", showWarnings = FALSE, recursive = TRUE)
  
  ggsave(
    filename = "plots/attendance_chart.png",
    plot = p,
    dpi = 300
  )
  
  invisible(p)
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
      "7" = student_records <- load_csv(fallback = student_records),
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
