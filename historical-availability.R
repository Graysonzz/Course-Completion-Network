
# Historical course availability
# Appendix E and Section 4.6

# Set working directory to script location
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)

if (length(file_arg) > 0) {
  setwd(dirname(normalizePath(
    sub("^--file=", "", file_arg[1])
  )))
}

years <- c("2023/24", "2024/25", "2025/26", "2026/27")
terms <- c("Winter 1", "Winter 2")

create_availability_table <- function(program, table_number) {

  folder <- paste0(program, "-data")

  availability <- read.csv(
    file.path(folder,
              paste0(program, "-historical-availability.csv")),
    stringsAsFactors = FALSE
  )

  # Clean relevant fields
  availability$course_code <- trimws(availability$course_code)
  availability$academic_year <- trimws(availability$academic_year)
  availability$term <- trimws(availability$term)
  availability$offered <- tolower(trimws(availability$offered))

  # Retain the selected academic years and winter terms
  availability <- subset(
    availability,
    academic_year %in% years &
      term %in% terms &
      !is.na(course_code) &
      course_code != ""
  )

  # Convert offering status into table values
  availability$status <- "?"

  availability$status[which(availability$offered == "yes")] <- "1"
  availability$status[which(availability$offered == "no")] <- "0"

  availability$status[
    which(availability$offered %in%
            c("not applicable", "n/a"))
  ] <- "N/A"

  # Create one row per course
  courses <- sort(unique(availability$course_code))

  result <- data.frame(
    Course = courses,
    stringsAsFactors = FALSE
  )

  # Create one column per academic year and term
  for (year in years) {
    for (term in terms) {

      column_name <- paste(
        year,
        ifelse(term == "Winter 1", "T1", "T2")
      )

      result[[column_name]] <- vapply(
        courses,
        function(course) {

          values <- unique(availability$status[
            availability$course_code == course &
              availability$academic_year == year &
              availability$term == term
          ])

          if (length(values) == 1) {
            return(values)
          }

          if (length(values) > 1) {
            warning(paste("Conflicting records:", course,
                          year, term))
          }

          return("?")
        },
        character(1)
      )
    }
  }

  # Export appendix table
  write.csv(
    result,
    paste0("Table-", table_number, "-", program,
           "-availability.csv"),
    row.names = FALSE
  )

  # Calculate course-level offering frequency
  status_matrix <- as.matrix(result[, -1])

  summary <- data.frame(
    Course = courses,
    Terms_offered = rowSums(status_matrix == "1"),
    Terms_not_offered = rowSums(status_matrix == "0"),
    Terms_unknown = rowSums(status_matrix == "?"),
    Terms_not_applicable = rowSums(status_matrix == "N/A")
  )

  summary$Confirmed_terms <-
    summary$Terms_offered + summary$Terms_not_offered

  summary$Offering_frequency <- ifelse(
    summary$Confirmed_terms > 0,
    round(
      100 * summary$Terms_offered /
        summary$Confirmed_terms,
      1
    ),
    NA_real_
  )

  summary <- summary[
    order(summary$Offering_frequency,
          summary$Course,
          na.last = TRUE),
  ]

  write.csv(
    summary,
    paste0(program, "-availability-summary.csv"),
    row.names = FALSE
  )

  # Print appendix table
  cat("\n====================================\n")
  cat("Table", table_number, "-", program, "\n")
  cat("====================================\n")

  print(result, row.names = FALSE)

  # Print summary statistics
  cat("\nHistorical availability summary\n")
  cat("Courses or requirements:", nrow(result), "\n")
  cat("Confirmed offerings:", sum(status_matrix == "1"), "\n")
  cat("Confirmed non-offerings:", sum(status_matrix == "0"), "\n")
  cat("Unknown observations:", sum(status_matrix == "?"), "\n")
  cat("Not applicable:", sum(status_matrix == "N/A"), "\n")

  cat("\nCourses with no confirmed offerings",
      "and at least one confirmed observation:\n")

  print(
    subset(summary,
           Terms_offered == 0 & Confirmed_terms > 0),
    row.names = FALSE
  )

  cat("\nCourses with the lowest offering frequency:\n")

  print(
    head(subset(summary, Confirmed_terms > 0), 10),
    row.names = FALSE
  )

  return(result)
}

# Generate Appendix E tables
commerce_availability <- create_availability_table(
  "Commerce", "E1"
)

chemistry_availability <- create_availability_table(
  "Chemistry", "E2"
)
