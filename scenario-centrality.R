
library(igraph)

# Set working directory to script location
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)

if (length(file_arg) > 0) {
  setwd(dirname(normalizePath(
    sub("^--file=", "", file_arg[1])
  )))
}


# Calculate longest prerequisite chain
longest_chain <- function(g) {

  if (!is_dag(g)) {
    return(NA_integer_)
  }

  order <- as_ids(topo_sort(g, mode = "out"))

  path_lengths <- setNames(
    rep(0, vcount(g)),
    V(g)$name
  )

  for (course in order) {

    successors <- as_ids(
      neighbors(g, course, mode = "out")
    )

    for (next_course in successors) {

      path_lengths[next_course] <- max(
        path_lengths[next_course],
        path_lengths[course] + 1
      )
    }
  }

  return(max(path_lengths))
}


# Calculate structural statistics and centrality
run_centrality <- function(
  program,
  scenario,
  include_reference = TRUE,
  exclude_mgmt = FALSE
) {

  folder <- paste0(program, "-data")

  # Load data
  nodes <- read.csv(
    file.path(folder, paste0(program, "-nodes.csv")),
    stringsAsFactors = FALSE
  )

  edges <- read.csv(
    file.path(folder, paste0(program, "-edges.csv")),
    stringsAsFactors = FALSE
  )

  # Clean course codes
  nodes$course_code <- trimws(nodes$course_code)
  edges$from_course <- trimws(edges$from_course)
  edges$to_course <- trimws(edges$to_course)

  nodes <- nodes[!duplicated(nodes$course_code), ]

  # Only include prerequisite relationships
  prereqs <- edges[
    edges$relationship == "Prerequisite", 
  ]

  # Exclude reference-only Chemistry relationships
  if (!include_reference) {

    prereqs <- prereqs[
      prereqs$edge_model_status != "Reference only",
    ]
  }

  # Exclude legacy Management courses
  if (program == "Commerce" && exclude_mgmt) {

    unavailable <- nodes$course_code[
      grepl("^MGMT ", nodes$course_code)
    ]

    nodes <- nodes[
      !nodes$course_code %in% unavailable,
    ]

    prereqs <- prereqs[
      !prereqs$from_course %in% unavailable &
      !prereqs$to_course %in% unavailable,
    ]
  }

  # Remove duplicate structural edges
  graph_edges <- unique(
    prereqs[, c("from_course", "to_course")]
  )

  # Check that every edge has valid endpoints
  if (
    any(!graph_edges$from_course %in% nodes$course_code) ||
    any(!graph_edges$to_course %in% nodes$course_code)
  ) {
    stop("Prerequisite endpoints missing from nodes.")
  }

  # Construct directed graph
  g <- graph_from_data_frame(
    d = graph_edges,
    directed = TRUE,
    vertices = nodes
  )


  # Structural statistics
  structural_results <- data.frame(
    program = program,
    scenario = scenario,
    nodes = vcount(g),
    edges = ecount(g),
    density = edge_density(g),
    average_degree = mean(degree(g, mode = "all")),
    average_in_degree = mean(degree(g, mode = "in")),
    average_out_degree = mean(degree(g, mode = "out")),
    weak_components = components(g, mode = "weak")$no,
    largest_component = max(
      components(g, mode = "weak")$csize
    ),
    isolated_nodes = sum(degree(g, mode = "all") == 0),
    is_dag = is_dag(g),
    longest_chain = longest_chain(g)
  )


  # Centrality measures
  in_degree <- degree(g, mode = "in")

  out_degree <- degree(g, mode = "out")

  betweenness_values <- betweenness(
    g,
    directed = TRUE,
    normalized = TRUE
  )

  closeness_values <- closeness(
    g,
    mode = "out",
    normalized = TRUE
  )

  # Replace undefined closeness with NA
  closeness_values[
    !is.finite(closeness_values)
  ] <- NA_real_

  # Calculate downstream reach
  downstream_reach <- sapply(
    V(g)$name,
    function(course) {
      length(subcomponent(g, course, mode = "out")) - 1
    }
  )

  # Combine centrality measures
  centrality_results <- data.frame(
    course_code = V(g)$name,
    in_degree = as.numeric(in_degree),
    out_degree = as.numeric(out_degree),
    betweenness = as.numeric(betweenness_values),
    closeness = as.numeric(closeness_values),
    downstream_reach = as.numeric(downstream_reach)
  )

  # Sort by betweenness
  centrality_results <- centrality_results[
    order(-centrality_results$betweenness),
  ]


  # Save scenario-specific centrality results
  output_file <- file.path(
    folder,
    paste0(
      program, "-", scenario, "-centrality.csv"
    )
  )

  write.csv(
    centrality_results,
    output_file,
    row.names = FALSE
  )


  # Display results
  cat("\n====================================\n")
  cat("Program:", program, "\n")
  cat("Scenario:", scenario, "\n")
  cat("====================================\n")

  print(structural_results, row.names = FALSE)

  cat("\nTop 10 courses by betweenness:\n")

  print(
    head(centrality_results, 10),
    row.names = FALSE
  )

  cat("\nResults saved to:", output_file, "\n")

  return(structural_results)
}


# Commerce inclusive model
commerce_inclusive <- run_centrality(
  program = "Commerce",
  scenario = "inclusive"
)

# Commerce restricted model
commerce_restricted <- run_centrality(
  program = "Commerce",
  scenario = "restricted",
  exclude_mgmt = TRUE
)

# Chemistry inclusive model
chemistry_inclusive <- run_centrality(
  program = "Chemistry",
  scenario = "inclusive",
  include_reference = TRUE
)

# Chemistry strict model
chemistry_strict <- run_centrality(
  program = "Chemistry",
  scenario = "strict",
  include_reference = FALSE
)


# Combine structural statistics
structural_summary <- rbind(
  commerce_inclusive,
  commerce_restricted,
  chemistry_inclusive,
  chemistry_strict
)

# Save combined structural statistics
write.csv(
  structural_summary,
  "scenario-structural-summary.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("COMBINED STRUCTURAL SUMMARY\n")
cat("====================================\n")

print(structural_summary, row.names = FALSE)

cat("\nAll scenario centrality calculations complete.\n")
