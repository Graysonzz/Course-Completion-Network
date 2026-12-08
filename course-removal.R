
library(igraph)
options(warn = 1)

# Set working directory to the project folder
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)

if (length(file_arg) > 0) {
  setwd(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
}

# Determine which courses are accessible
get_accessible <- function(courses, groups, removed = character(0)) {

  accessible <- character(0)

  repeat {

    previous <- accessible

    for (course in setdiff(courses, c(accessible, removed))) {

      requirements <- groups[[course]]

      # Courses without prerequisites are accessible
      if (is.null(requirements)) {
        accessible <- c(accessible, course)
        next
      }

      # Check every prerequisite group
      satisfied <- vapply(requirements, function(group) {

        available_count <- sum(group$courses %in% accessible)

        available_count >= group$min_required

      }, logical(1))

      # All mandatory groups must be satisfied
      if (all(satisfied)) {
        accessible <- c(accessible, course)
      }
    }

    # Stop when no additional courses become accessible
    if (length(accessible) == length(previous)) {
      break
    }
  }

  return(accessible)
}


# Run removal analysis for one degree
run_removal <- function(program, include_reference = TRUE, exclude_mgmt = FALSE) {

  folder <- paste0(program, "-data")

  nodes <- read.csv(
    file.path(folder, paste0(program, "-nodes.csv")),
    stringsAsFactors = FALSE
  )

  edges <- read.csv(
    file.path(folder, paste0(program, "-edges.csv")),
    stringsAsFactors = FALSE
  )

  nodes$course_code <- trimws(nodes$course_code)
  nodes$requirement_type <- trimws(nodes$requirement_type)

  edges$from_course <- trimws(edges$from_course)
  edges$to_course <- trimws(edges$to_course)
  edges$group_logic <- toupper(trimws(edges$group_logic))

  nodes <- nodes[!duplicated(nodes$course_code), ]

  courses <- nodes$course_code

  # Identify unavailable legacy Management courses
  unavailable <- character(0)

  if (program == "Commerce" && exclude_mgmt) {
    unavailable <- courses[grepl("^MGMT ", courses)]
  }

  # Keep prerequisite relationships only
  prereqs <- edges[
    edges$relationship == "Prerequisite", ]

  # Optional exclusion of reference-only relationships
  if (!include_reference) {
    prereqs <- prereqs[
      prereqs$edge_model_status != "Reference only", ]
  }

  # Validate endpoints
  if (any(!prereqs$from_course %in% courses) ||
      any(!prereqs$to_course %in% courses)) {
    stop("Prerequisite endpoints missing from nodes.")
  }

  # Identify individual mandatory courses
  required_courses <- nodes$course_code[
    which(nodes$requirement_type == "Required")
  ]

  # Include required courses and approved alternatives
  required_and_alternatives <- nodes$course_code[
    which(nodes$requirement_type %in%
      c("Required", "Alternative Required"))
  ]

  # Organize prerequisite groups by dependent course
  groups <- list()

  for (course in unique(prereqs$to_course)) {

    course_edges <- prereqs[
      prereqs$to_course == course, ]

    course_groups <- split(
      course_edges, course_edges$group_id
    )

    groups[[course]] <- lapply(course_groups, function(group) {

      logic <- unique(group$group_logic)
      prerequisites <- unique(group$from_course)

      # Handle mixed AND/OR groups provisionally
      if (length(logic) > 1) {

        if (setequal(logic, c("AND", "OR"))) {

          warning(paste(
            program, course, group$group_id[1],
            "contains mixed AND/OR logic. Treating as OR."
          ))

          logic <- "OR"

        } else {
          stop("Unsupported mixed prerequisite logic.")
        }
      }

      if (logic == "AND") {

        min_required <- length(prerequisites)

      } else if (logic == "OR") {

        min_required <- 1

      } else if (logic == "K_OF_N") {

        # Existing Chemistry groups require two courses
        if (program != "Chemistry" ||
            !course %in% c("CHEM 462", "CHEM 464")) {
          stop("Unknown K_OF_N requirement.")
        }

        min_required <- 2

      } else {

        stop(paste("Unknown prerequisite logic:", logic))
      }

      list(
        courses = prerequisites,
        min_required = min_required
      )
    })
  }

  # Construct structural prerequisite graph
  graph_edges <- unique(
    prereqs[, c("from_course", "to_course")]
  )

  g <- graph_from_data_frame(
    graph_edges,
    directed = TRUE,
    vertices = data.frame(name = courses)
  )

  # Remove unavailable courses from the structural graph
  if (length(unavailable) > 0) {
    g <- delete_vertices(g, unavailable)
  }

  # Establish baseline accessibility
  baseline <- get_accessible(
    courses,
    groups,
    removed = unavailable
  )

  baseline_required <- intersect(
    baseline, required_courses
  )

  cat("\nProgram:", program, "\n")
  cat("Total nodes:", length(courses), "\n")
  cat("Baseline accessible:", length(baseline), "\n")
  cat("Baseline required:", length(baseline_required), "\n")

  if (length(baseline) < length(courses)) {
    cat("Initially inaccessible courses:\n")
    print(setdiff(courses, baseline))
  }

  # Exclude aggregate English requirement from removal targets
  removal_targets <- setdiff(
    baseline, "ENGL 3 credits (requirement)"
  )

  # Simulate removal of each individual course
  results <- lapply(removal_targets, function(course) {

    accessible_after <- get_accessible(
      courses,
      groups,
      removed = c(unavailable, course)
    )

    # Newly inaccessible courses, excluding removed course
    blocked <- setdiff(
      baseline, c(accessible_after, course)
    )

    required_blocked <- intersect(
      blocked, required_courses
    )

    required_alt_blocked <- intersect(
      blocked, required_and_alternatives
    )

    # Structural descendants, excluding removed course
    descendants <- as_ids(
      subcomponent(g, course, mode = "out")
    )

    downstream_reach <- length(
      setdiff(descendants, course)
    )

    percent_disruption <- if (
      length(baseline_required) > 0
    ) {
      100 * length(required_blocked) /
        length(baseline_required)
    } else {
      NA_real_
    }

    data.frame(
      course_code = course,
      downstream_reach = downstream_reach,
      courses_blocked = length(blocked),
      required_courses_blocked = length(required_blocked),
      required_and_alternatives_blocked =
        length(required_alt_blocked),
      percent_disruption = percent_disruption,
      blocked_courses = paste(blocked, collapse = "; "),
      stringsAsFactors = FALSE
    )
  })

  results <- do.call(rbind, results)

  # Rank courses by downstream disruption
  results <- results[
    order(
      -results$required_courses_blocked,
      -results$courses_blocked
    ), ]

  # Export results
  output_file <- file.path(
    folder,
    paste0(program, "-removal-results.csv")
  )

  write.csv(results, output_file, row.names = FALSE)

  cat("\nTop 10 most disruptive courses:\n")

  print(head(results[, c(
    "course_code",
    "downstream_reach",
    "courses_blocked",
    "required_courses_blocked",
    "percent_disruption"
  )], 10))

  cat("\nResults saved to:", output_file, "\n")

  return(results)
}



# Commerce inclusive model
commerce_results <- run_removal("Commerce")

write.csv(
  commerce_results,
  "Commerce-data/Commerce-inclusive-removal.csv",
  row.names = FALSE
)

# Commerce without legacy Management courses
commerce_restricted <- run_removal(
  "Commerce",
  exclude_mgmt = TRUE
)

write.csv(
  commerce_restricted,
  "Commerce-data/Commerce-restricted-removal.csv",
  row.names = FALSE
)

# Restore original Commerce results
write.csv(
  commerce_results,
  "Commerce-data/Commerce-removal-results.csv",
  row.names = FALSE
)

# Chemistry inclusive model
chemistry_results <- run_removal(
  "Chemistry",
  include_reference = TRUE
)

write.csv(
  chemistry_results,
  "Chemistry-data/Chemistry-inclusive-removal.csv",
  row.names = FALSE
)

# Chemistry strict model
chemistry_strict <- run_removal(
  "Chemistry",
  include_reference = FALSE
)

write.csv(
  chemistry_strict,
  "Chemistry-data/Chemistry-strict-removal.csv",
  row.names = FALSE
)

# Restore original Chemistry results
write.csv(
  chemistry_results,
  "Chemistry-data/Chemistry-removal-results.csv",
  row.names = FALSE
)

