
library(igraph)
library(dplyr)


nodes <- read.csv("node - Sheet1.csv", header = TRUE)
edges <- read.csv("PRE-REQ - relationships.csv", header = TRUE)

#makes sure theat the file is clean 
nodes$node_id <- trimws(nodes$node_id)
edges$from_node <- trimws(edges$from_node)
edges$to_node <- trimws(edges$to_node)

edges$relationship_type <- trimws(edges$relationship_type)
edges$group_logic <- trimws(edges$group_logic)

g <- graph_from_data_frame(
  d = edges,
  vertices = data.frame(name = nodes$node_id),
  directed = TRUE
)

# Blue = prerequisite
# Orange = corequisite

E(g)$color <- ifelse(
  E(g)$relationship_type == "corequisite",
  "darkorange",
  "steelblue"
)

# Dashed = OR requirement
# Solid = AND requirement

E(g)$lty <- ifelse(
  E(g)$group_logic == "OR",
  "dashed",
  "solid"
)


set.seed(123)

graph_layout <- layout_with_fr(
  g,
  niter = 5000,
  area = vcount(g)^2 * 20,
  repulserad = vcount(g)^3 * 20
)

par(mar = c(2, 2, 4, 2))

plot(
  g,
  layout = graph_layout,
  rescale = TRUE,
  vertex.size = 22,
  vertex.label.cex = 0.9,
  vertex.label.color = "black",
  vertex.frame.color = "black",
  edge.arrow.size = 0.4,
  edge.width = 1.5,
  edge.curved = 0.2,
  margin = 0.2,
  main = "CS Prerequisite Network"
)

legend(
  "topleft",
  legend = c(
    "Prerequisite",
    "Corequisite",
    "AND requirement",
    "OR requirement"
  ),
  col = c("steelblue", "darkorange", "black", "black"),
  lty = c(1, 1, 1, 2),
  lwd = 2,
  bty = "n",
  cex = 0.9
)


# network statstics 
cat("Number of Nodes:", vcount(g), "\n")
cat("Number of Edges:", ecount(g), "\n")

network_density <- edge_density(g, loops = FALSE)

cat("Network Density:", network_density, "\n")

average_degree <- mean(degree(g, mode = "all"))

cat("Average Degree:", average_degree, "\n")


#centrality calculation
in_degree <- degree(g, mode = "in")

out_degree <- degree(g, mode = "out")

betweenness_centrality <- betweenness(
  g,
  directed = TRUE,
  normalized = TRUE
)

closeness_centrality <- closeness(
  g,
  mode = "out",
  normalized = TRUE
)


#downstreams 
prerequisite_edges <- edges %>%
  filter(tolower(relationship_type) == "prerequisite")

g_prereq <- graph_from_data_frame(
  d = prerequisite_edges,
  vertices = data.frame(name = nodes$node_id),
  directed = TRUE
)

dist_matrix <- distances(
  g_prereq,
  mode = "out"
)

descendant_count <- rowSums(
  is.finite(dist_matrix) & dist_matrix > 0
)

#table of calculations
centrality_results <- data.frame(
  Course = V(g)$name,
  In_Degree = in_degree,
  Out_Degree = out_degree,
  Betweenness = betweenness_centrality,
  Closeness = closeness_centrality,
  Descendants = descendant_count[
    match(V(g)$name, V(g_prereq)$name)
  ]
)

centrality_results <- centrality_results[
  order(-centrality_results$Descendants),
]
print(centrality_results)

write.csv(
  centrality_results,
  "CS_Centrality_Results.csv",
  row.names = FALSE
)


# course removal 
course_to_remove <- "MATH 200"

cat("\n========== COURSE REMOVAL SIMULATION ==========\n")

if (course_to_remove %in% V(g_prereq)$name) {

  distances_from_course <- distances(
    g_prereq,
    v = course_to_remove,
    mode = "out"
  )

  affected_courses <- names(
    distances_from_course[1, ]
  )[
    is.finite(distances_from_course[1, ]) &
    distances_from_course[1, ] > 0
  ]

  cat("Course Removed:", course_to_remove, "\n")

  cat(
    "Potential Downstream Courses:",
    length(affected_courses),
    "\n"
  )

  cat("Downstream Courses:\n")
  print(affected_courses)


  write.csv(
    data.frame(Affected_Course = affected_courses),
    "Course_Removal_Affected_Courses.csv",
    row.names = FALSE
  )

  g_removed <- delete_vertices(
    g_prereq,
    course_to_remove
  )


  cat("\nBEFORE REMOVAL\n")

  cat("Nodes:", vcount(g_prereq), "\n")
  cat("Edges:", ecount(g_prereq), "\n")
  cat("Density:", edge_density(g_prereq), "\n")

  cat("\nAFTER REMOVAL\n")

  cat("Nodes:", vcount(g_removed), "\n")
  cat("Edges:", ecount(g_removed), "\n")
  cat("Density:", edge_density(g_removed), "\n")

  before_component <- max(
    components(g_prereq, mode = "weak")$csize
  )

  after_component <- max(
    components(g_removed, mode = "weak")$csize
  )

  cat("\nLARGEST CONNECTED COMPONENT\n")

  cat("Before Removal:", before_component, "\n")
  cat("After Removal:", after_component, "\n")

} else {

  cat("Course not found in the prerequisite network.\n")

}

#prereqs impacts
direct_impacts <- prerequisite_edges %>%
  group_by(to_node, requirement_group, group_logic) %>%
  summarise(
    total_prerequisites = n(),

    removed_prerequisites = sum(
      from_node == course_to_remove
    ),

    .groups = "drop"
  ) %>%
  filter(
    (group_logic == "AND" & removed_prerequisites > 0) |
    (group_logic == "OR" &
       removed_prerequisites == total_prerequisites)
  )

blocked_courses <- unique(direct_impacts$to_node)

cat(
  "Courses with at least one failed prerequisite group:",
  length(blocked_courses),
  "\n"
)

print(blocked_courses)

# Save the results
write.csv(
  direct_impacts,
  "Course_Removal_AND_OR_Results.csv",
  row.names = FALSE
)



offerings <- read.csv("offerings.csv")

offerings$course <- trimws(offerings$course)
offerings$academic_year <- trimws(offerings$academic_year)



offering_summary <- offerings %>%
  group_by(course) %>%
  summarise(

    Years_Recorded = n_distinct(academic_year),

    W1_Years_Offered = sum(
      winter_1_offerings > 0,
      na.rm = TRUE
    ),

    W2_Years_Offered = sum(
      winter_2_offerings > 0,
      na.rm = TRUE
    ),

    W1_Years = paste(
      academic_year[winter_1_offerings > 0],
      collapse = ", "
    ),

    W2_Years = paste(
      academic_year[winter_2_offerings > 0],
      collapse = ", "
    ),

    Both_Terms_Count = sum(
      winter_1_offerings > 0 &
      winter_2_offerings > 0,
      na.rm = TRUE
    ),

    .groups = "drop"
  )




print(offering_summary)

# Save course offering results

write.csv(
  offering_summary,
  "Course_Offering_Summary.csv",
  row.names = FALSE
)

