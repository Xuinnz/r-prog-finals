# Shared sample students for testing one module at a time.
# Run source("main.R") first, then source("test_data.R").
# Never source this file inside main.R: the system must start with 0 records.

test_records <- data.frame(
  StudentId      = 2026001:2026010,
  FullName       = paste("Sample Student", LETTERS[1:10]),
  Program        = c("BSIT", "BSIT", "BSIT", "BSIT", "BSCS",
                     "BSCS", "BSCS", "BSIS", "BSIS", "BSIS"),
  YearLevel      = c(1L, 2L, 3L, 3L, 1L, 2L, 4L, 1L, 3L, 4L),
  MidtermGrade   = c(88, 75, 62, 91, 79, 58, 94, 70, 83, 66),
  FinalExamGrade = c(90, 75, 68, 94, 82, 64, 96, 74, 86, 81),
  AttendanceRate = c(95, 84, 68, 98, 88, 62, 97, 76, 91, 80),
  stringsAsFactors = FALSE
)
test_records$FinalAverage <- compute_average(test_records$MidtermGrade,
                                             test_records$FinalExamGrade)
test_records$Remarks      <- get_remarks(test_records$FinalAverage)
test_records$DateRecorded <- Sys.Date()
