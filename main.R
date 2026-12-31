suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

# ---------- Constants ----------
DATA_FILE      <- "student_records.csv"
PLOT_DIR       <- "plots"
PASSING_GRADE  <- 75
VALID_PROGRAMS <- c("BSIT", "BSCS", "BSIS")
START_ID       <- 2026001L

# ---------- Data model: student_records (10 columns, 0 rows) ----------
# Module owner: RAMIRO, John Ronie
empty_records <- function() {
  data.frame(
    StudentId      = integer(),    # 1  auto-increment from 2026001
    FullName       = character(),  # 2  non-empty
    Program        = character(),  # 3  BSIT / BSCS / BSIS
    YearLevel      = integer(),    # 4  1 to 4
    MidtermGrade   = numeric(),    # 5  0 to 100
    FinalExamGrade = numeric(),    # 6  0 to 100
    AttendanceRate = numeric(),    # 7  0 to 100
    FinalAverage   = numeric(),    # 8  Midterm*0.40 + Final*0.60
    Remarks        = character(),  # 9  Passed (>= 75) / Failed
    DateRecorded   = as.Date(character()),  # 10 Sys.Date()
    stringsAsFactors = FALSE
  )
}

student_records <- empty_records()
last_id <- START_ID - 1L

# ---------- Input helpers (with validation) ----------
# Module owner: RAMIRO, John Ronie
ask_text <- function(prompt) {
  repeat {
    x <- trimws(readline(prompt))
    if (nzchar(x)) return(x)
    cat("  Input cannot be empty.\n")
  }
}

ask_program <- function(prompt) {
  repeat {
    x <- toupper(trimws(readline(prompt)))
    if (x %in% VALID_PROGRAMS) return(x)
    cat("  Invalid program. Choose from:", paste(VALID_PROGRAMS, collapse = ", "), "\n")
  }
}

# keep = current value; pressing Enter returns it (used by Update)
ask_number <- function(prompt, lo, hi, integer_only = FALSE, keep = NULL) {
  repeat {
    raw <- trimws(readline(prompt))
    if (!nzchar(raw) && !is.null(keep)) return(keep)
    x <- suppressWarnings(as.numeric(raw))
    ok <- !is.na(x) && x >= lo && x <= hi && (!integer_only || x == round(x))
    if (ok) return(if (integer_only) as.integer(x) else x)
    cat(sprintf("  Enter a valid %s between %s and %s.\n",
                if (integer_only) "whole number" else "number", lo, hi))
  }
}

# ---------- Business rules ----------
compute_average <- function(mid, fin) round((mid * 0.40) + (fin * 0.60), 2)
compute_remarks <- function(avg) ifelse(avg >= PASSING_GRADE, "Passed", "Failed")

show_table <- function(df) {
  if (nrow(df) == 0) {
    cat("\nNo records found.\n")
  } else {
    cat("\n")
    print(df, row.names = FALSE)
  }
}

# ==========================================================
# CREATE
# Module owner: ACO, Cris Jericho DL.
# ==========================================================
add_record <- function() {
  cat("\n--- Add Record ---\n")
  name <- ask_text("Full name: ")
  prog <- ask_program(paste0("Program (", paste(VALID_PROGRAMS, collapse = "/"), "): "))
  yr   <- ask_number("Year level (1-4): ", 1, 4, integer_only = TRUE)
  mid  <- ask_number("Midterm grade (0-100): ", 0, 100)
  fin  <- ask_number("Final exam grade (0-100): ", 0, 100)
  att  <- ask_number("Attendance rate (0-100): ", 0, 100)

  avg <- compute_average(mid, fin)
  last_id <<- last_id + 1L

  new_row <- data.frame(
    StudentId      = last_id,
    FullName       = name,
    Program        = prog,
    YearLevel      = yr,
    MidtermGrade   = mid,
    FinalExamGrade = fin,
    AttendanceRate = att,
    FinalAverage   = avg,
    Remarks        = compute_remarks(avg),
    DateRecorded   = Sys.Date(),
    stringsAsFactors = FALSE
  )
  student_records <<- rbind(student_records, new_row)
  cat(sprintf("\nRecord added. StudentId: %d | FinalAverage: %.2f | %s\n",
              new_row$StudentId, avg, new_row$Remarks))
}

# ==========================================================
# READ
# Module owner: ACO, Cris Jericho DL.
# ==========================================================
view_all <- function() {
  cat("\n--- All Records ---\n")
  show_table(student_records)
}

# ==========================================================
# SEARCH / FILTER  (dplyr::filter by Program or Remarks)
# Module owner: ACO, Cris Jericho DL.
# ==========================================================
search_filter <- function() {
  cat("\n--- Search / Filter ---\n")
  cat("1. By Program\n2. By Remarks (Passed / Failed)\n")
  ch <- trimws(readline("Choice: "))

  if (ch == "1") {
    p <- toupper(trimws(readline("Program: ")))
    show_table(dplyr::filter(student_records, Program == p))
  } else if (ch == "2") {
    r <- tools::toTitleCase(tolower(trimws(readline("Remarks (Passed/Failed): "))))
    show_table(dplyr::filter(student_records, Remarks == r))
  } else {
    cat("Invalid choice.\n")
  }
}

# ==========================================================
# UPDATE  (grades; auto-recalculates FinalAverage & Remarks)
# Module owner: RITO, Thaddeus Simon O.
# ==========================================================
update_record <- function() {
  cat("\n--- Update Grades ---\n")
  id <- ask_number("StudentId to update: ", 1, .Machine$integer.max, integer_only = TRUE)
  i  <- which(student_records$StudentId == id)
  if (length(i) == 0) {
    cat("Student not found.\n")
    return(invisible())
  }

  cat("Press Enter to keep the current value.\n")
  mid <- ask_number(sprintf("Midterm grade [%.2f]: ", student_records$MidtermGrade[i]),
                    0, 100, keep = student_records$MidtermGrade[i])
  fin <- ask_number(sprintf("Final exam grade [%.2f]: ", student_records$FinalExamGrade[i]),
                    0, 100, keep = student_records$FinalExamGrade[i])
  att <- ask_number(sprintf("Attendance rate [%.1f]: ", student_records$AttendanceRate[i]),
                    0, 100, keep = student_records$AttendanceRate[i])

  avg <- compute_average(mid, fin)
  student_records$MidtermGrade[i]   <<- mid
  student_records$FinalExamGrade[i] <<- fin
  student_records$AttendanceRate[i] <<- att
  student_records$FinalAverage[i]   <<- avg
  student_records$Remarks[i]        <<- compute_remarks(avg)

  cat(sprintf("Updated. New FinalAverage: %.2f (%s)\n", avg, compute_remarks(avg)))
}

# ==========================================================
# DELETE
# Module owner: RITO, Thaddeus Simon O.
# ==========================================================
delete_record <- function() {
  cat("\n--- Delete Record ---\n")
  id <- ask_number("StudentId to delete: ", 1, .Machine$integer.max, integer_only = TRUE)
  i  <- which(student_records$StudentId == id)
  if (length(i) == 0) {
    cat("Student not found.\n")
    return(invisible())
  }

  conf <- tolower(trimws(readline(sprintf("Delete %s? (y/n): ", student_records$FullName[i]))))
  if (conf == "y") {
    student_records <<- student_records[-i, , drop = FALSE]
    rownames(student_records) <<- NULL
    cat("Record deleted.\n")
  } else {
    cat("Deletion cancelled.\n")
  }
}

# ==========================================================
# SAVE / LOAD CSV  (write.csv / read.csv)
# Module owner: RITO, Thaddeus Simon O.
# ==========================================================
save_csv <- function() {
  write.csv(student_records, DATA_FILE, row.names = FALSE)
  cat(sprintf("Saved %d record(s) to %s\n", nrow(student_records), DATA_FILE))
}

load_csv <- function() {
  if (!file.exists(DATA_FILE)) {
    cat("File", DATA_FILE, "not found. Save first.\n")
    return(invisible())
  }
  df <- read.csv(DATA_FILE, stringsAsFactors = FALSE)
  if (nrow(df) == 0) {
    student_records <<- empty_records()
    cat("The CSV file has no records.\n")
    return(invisible())
  }
  df$StudentId    <- as.integer(df$StudentId)
  df$YearLevel    <- as.integer(df$YearLevel)
  df$DateRecorded <- as.Date(df$DateRecorded)
  student_records <<- df[, names(empty_records())]
  last_id <<- max(student_records$StudentId)
  cat(sprintf("Loaded %d record(s) from %s\n", nrow(student_records), DATA_FILE))
}

# ==========================================================
# DESCRIPTIVE STATISTICS  (overall + per program)
# Module owner: RITO, Thaddeus Simon O.
# ==========================================================
summary_stats <- function() {
  cat("\n--- Summary Statistics (FinalAverage) ---\n")
  if (nrow(student_records) == 0) {
    cat("No records to analyze.\n")
    return(invisible())
  }

  overall <- student_records %>%
    summarise(
      Count    = n(),
      Mean     = round(mean(FinalAverage), 2),
      Median   = round(median(FinalAverage), 2),
      SD       = round(sd(FinalAverage), 2),
      Highest  = max(FinalAverage),
      Lowest   = min(FinalAverage),
      PassRate = round(mean(Remarks == "Passed") * 100, 2)
    )
  cat("\nOVERALL\n")
  print(as.data.frame(overall), row.names = FALSE)

  top <- student_records[which.max(student_records$FinalAverage), ]
  low <- student_records[which.min(student_records$FinalAverage), ]
  cat(sprintf("\nHighest FinalAverage: %s (%.2f)\n", top$FullName, top$FinalAverage))
  cat(sprintf("Lowest  FinalAverage: %s (%.2f)\n", low$FullName, low$FinalAverage))
  cat(sprintf("Passing Rate: %.2f%%\n", overall$PassRate))

  by_program <- student_records %>%
    group_by(Program) %>%
    summarise(
      Count    = n(),
      Mean     = round(mean(FinalAverage), 2),
      Median   = round(median(FinalAverage), 2),
      SD       = round(sd(FinalAverage), 2),
      Highest  = max(FinalAverage),
      Lowest   = min(FinalAverage),
      PassRate = round(mean(Remarks == "Passed") * 100, 2),
      .groups  = "drop"
    )
  cat("\nPER PROGRAM\n")
  print(as.data.frame(by_program), row.names = FALSE)
  cat("\n(SD shows NA when a program has only one student.)\n")
}

# ==========================================================
# DATA VISUALIZATION  (ggplot2, saved to plots/)
# Module owner: SANTIAGO, Coleen C.
# ==========================================================
make_plots <- function() {
  cat("\n--- Generating Plots ---\n")
  if (nrow(student_records) == 0) {
    cat("No records to plot.\n")
    return(invisible())
  }
  if (!dir.exists(PLOT_DIR)) dir.create(PLOT_DIR)

  # Plot 1: Bar chart - Passed vs Failed counts grouped by Program
  p1 <- student_records %>%
    count(Program, Remarks) %>%
    ggplot(aes(x = Program, y = n, fill = Remarks)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    geom_text(aes(label = n), position = position_dodge(width = 0.8), vjust = -0.4) +
    scale_fill_manual(values = c(Passed = "#2e7d32", Failed = "#c62828")) +
    labs(title = "Passed vs Failed Students by Program",
         x = "Program", y = "Number of Students") +
    theme_minimal(base_size = 13)
  file1 <- file.path(PLOT_DIR, "bar_passed_failed_by_program.png")
  ggsave(file1, p1, width = 7, height = 5, dpi = 150)
  print(p1)

  # Plot 2: Scatter plot with regression trendline - AttendanceRate vs FinalAverage
  p2 <- ggplot(student_records, aes(x = AttendanceRate, y = FinalAverage)) +
    geom_point(aes(color = Remarks), size = 3, alpha = 0.85) +
    scale_color_manual(values = c(Passed = "#2e7d32", Failed = "#c62828")) +
    labs(title = "Attendance Rate vs Final Average",
         x = "Attendance Rate (%)", y = "Final Average") +
    theme_minimal(base_size = 13)
  if (nrow(student_records) >= 2) {
    p2 <- p2 + geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                           color = "#1565c0", linewidth = 1)
  }
  file2 <- file.path(PLOT_DIR, "scatter_attendance_vs_average.png")
  ggsave(file2, p2, width = 7, height = 5, dpi = 150)
  print(p2)

  cat("Plots saved:\n ", file1, "\n ", file2, "\n")
}

# ==========================================================
# MAIN MENU
# Module owner: DAVID, Abdurasheed
# ==========================================================
main_menu <- function() {
  repeat {
    cat("\n==========================================\n")
    cat("  STUDENT PERFORMANCE & ACADEMIC ANALYTICS SYSTEM (BSCS 4-1)\n")
    cat("==========================================\n")
    cat(" 1. Add Record\n")
    cat(" 2. View All Records\n")
    cat(" 3. Search / Filter\n")
    cat(" 4. Update Grades\n")
    cat(" 5. Delete Record\n")
    cat(" 6. Summary Statistics\n")
    cat(" 7. Generate Plots\n")
    cat(" 8. Save to CSV\n")
    cat(" 9. Load from CSV\n")
    cat(" 0. Exit\n")
    ch <- trimws(readline("Choose an option: "))

    if (ch == "0") {
      cat("Goodbye!\n")
      break
    }
    switch(ch,
      "1" = add_record(),
      "2" = view_all(),
      "3" = search_filter(),
      "4" = update_record(),
      "5" = delete_record(),
      "6" = summary_stats(),
      "7" = make_plots(),
      "8" = save_csv(),
      "9" = load_csv(),
      cat("Invalid option. Try again.\n")
    )
  }
}

# readline() only works in an interactive session (RStudio Console)
if (interactive()) main_menu()
