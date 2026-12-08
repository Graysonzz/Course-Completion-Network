
# Set working directory to script location
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)

if (length(file_arg) > 0) {
  setwd(dirname(normalizePath(
    sub("^--file=", "", file_arg[1])
  )))
}


# Compare centrality and downstream disruption
analyze_disruption <- function(program, scenario) {

  folder <- paste0(program, "-data")

  # Load matching centrality and removal results
  centrality <- read.csv(
    file.path(
      folder,
      paste0(program, "-", scenario, "-centrality.csv")
    )
  )

  removal <- read.csv(
    file.path(
      folder,
      paste0(program, "-", scenario, "-removal.csv")
    )
  )

  # Validate matching course codes
  if (
    anyDuplicated(centrality$course_code) ||
    anyDuplicated(removal$course_code)
  ) {
    stop("Duplicate course codes detected.")
  }

  if (!all(removal$course_code %in% centrality$course_code)) {
    stop("Centrality and removal course codes do not match.")
  }

  # Check downstream reach matches in both files
  matched <- match(
    removal$course_code,
    centrality$course_code
  )

  if (!all(
    removal$downstream_reach ==
    centrality$downstream_reach[matched]
  )) {
    stop("Downstream reach differs between scenario files.")
  }

  # Avoid duplicate downstream reach columns
  centrality$downstream_reach <- NULL

  # Merge datasets
  combined <- merge(
    centrality,
    removal,
    by = "course_code"
  )

  # Centrality and structural measures
  measures <- c(
    "in_degree",
    "out_degree",
    "betweenness",
    "closeness",
    "downstream_reach"
  )

  # Disruption outcomes
  outcomes <- c(
    "courses_blocked",
    "required_and_alternatives_blocked",
    "required_courses_blocked"
  )

  # Create correlation results table
  correlations <- expand.grid(
    measure = measures,
    outcome = outcomes,
    stringsAsFactors = FALSE
  )

  correlations$spearman_rho <- NA_real_
  correlations$n <- NA_integer_

  # Calculate Spearman correlations
  for (i in seq_len(nrow(correlations))) {

    x <- combined[[correlations$measure[i]]]
    y <- combined[[correlations$outcome[i]]]

    valid <- is.finite(x) & is.finite(y)

    correlations$n[i] <- sum(valid)

    # Correlation requires variation in both variables
    if (
      sum(valid) > 1 &&
      length(unique(x[valid])) > 1 &&
      length(unique(y[valid])) > 1
    ) {

      correlations$spearman_rho[i] <- cor(
        x[valid],
        y[valid],
        method = "spearman"
      )
    }
  }

  correlations$program <- program
  correlations$scenario <- scenario

  # Save combined course-level results
  write.csv(
    combined,
    file.path(
      folder,
      paste0(program, "-", scenario, "-combined.csv")
    ),
    row.names = FALSE
  )

  # Save scenario-specific correlations
  write.csv(
    correlations,
    file.path(
      folder,
      paste0(program, "-", scenario, "-correlations.csv")
    ),
    row.names = FALSE
  )

  # Display primary correlation results
  cat("\n====================================\n")
  cat("Program:", program, "\n")
  cat("Scenario:", scenario, "\n")
  cat("Courses analyzed:", nrow(combined), "\n")
  cat("====================================\n")

  primary <- subset(
    correlations,
    outcome == "courses_blocked"
  )

  primary <- primary[
    order(-primary$spearman_rho),
  ]

  print(
    primary[, c("measure", "spearman_rho", "n")],
    row.names = FALSE
  )

  return(correlations)
}


# Run all four scenarios
commerce_inclusive <- analyze_disruption(
  "Commerce", "inclusive"
)

commerce_restricted <- analyze_disruption(
  "Commerce", "restricted"
)

chemistry_inclusive <- analyze_disruption(
  "Chemistry", "inclusive"
)

chemistry_strict <- analyze_disruption(
  "Chemistry", "strict"
)


# Combine all correlation results
all_results <- rbind(
  commerce_inclusive,
  commerce_restricted,
  chemistry_inclusive,
  chemistry_strict
)

write.csv(
  all_results,
  "centrality-disruption-summary.csv",
  row.names = FALSE
)


# Create primary RQ3 summary
primary_summary <- subset(
  all_results,
  outcome == "courses_blocked"
)

write.csv(
  primary_summary,
  "RQ3-primary-correlations.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("PRIMARY RQ3 CORRELATION RESULTS\n")
cat("====================================\n")

print(
  primary_summary[, c(
    "program",
    "scenario",
    "measure",
    "spearman_rho",
    "n"
  )],
  row.names = FALSE
)

cat("\nAll correlation calculations complete.\n")
