
library(igraph)
library(dplyr)
setwd("C:/Users/mikam/OneDrive/Documents/datasci-data")
nodes <- read.csv("nodes - D.csv", header = TRUE)
edges <- read.csv("data_science_relationships.csv", header = TRUE)

# cleaning up the files 
nodes$node_id <- trimws(nodes$node_id)
edges$from_node <- trimws(edges$from_node)
edges$to_node <- trimws(edges$to_node)
edges$relationship_type <- trimws(edges$relationship_type)
edges$group_logic <- trimws(edges$group_logic)

edge_courses <- unique(c(edges$from_node, edges$to_node))
node_courses <- unique(nodes$node_id)

missing_courses <- setdiff(edge_courses, node_courses)

missing_courses
<<<<<<< Updated upstream
nodes$node_id <- trimws(nodes$node_id)

edges$from_node <- trimws(edges$from_node)
edges$to_node <- trimws(edges$to_node)

# Fix common naming inconsistencies
nodes$node_id <- gsub("PHSY", "PHYS", nodes$node_id)
edges$from_node <- gsub("PHSY", "PHYS", edges$from_node)
edges$to_node <- gsub("PHSY", "PHYS", edges$to_node)

nodes$node_id <- gsub("^MATH220$", "MATH 220", nodes$node_id)
edges$from_node <- gsub("^MATH220$", "MATH 220", edges$from_node)
edges$to_node <- gsub("^MATH220$", "MATH 220", edges$to_node)

new_courses <- data.frame(
  name = c("DATA 488", "DATA 499")
)

nodes <- rbind(
  nodes,
  data.frame(node_id = new_courses$name)
)

nodes <- unique(nodes)
=======

courses_to_check <- c(
  "MATH 220", "PHYS 121", "DATA 488",
  "DATA 499", "PHYS 420"
)

cat("Missing from nodes:\n")
print(setdiff(courses_to_check, nodes$node_id))

cat("\nMissing from edge connections:\n")
connected_courses <- unique(c(edges$from_node, edges$to_node))
print(setdiff(courses_to_check, connected_courses))
>>>>>>> Stashed changes
#graphing 
g_full <- graph_from_data_frame(
  d = edges,
  vertices = data.frame(name = nodes$node_id),
  directed = TRUE
)

E(g_full)$color <- ifelse(
  tolower(E(g_full)$relationship_type) == "corequisite",
  "darkorange",
  "steelblue"
)

E(g_full)$lty <- ifelse(
  toupper(E(g_full)$group_logic) == "OR",
  "dashed",
  "solid"
)

set.seed(123)

graph_layout <- layout_with_fr(
  g_full,
  niter = 5000,
  area = vcount(g_full)^2 * 20,
  repulserad = vcount(g_full)^3 * 20
)

par(mar = c(2, 2, 4, 2))

plot(
  g_full,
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

prerequisite_edges <- edges %>%
  filter(tolower(relationship_type) == "prerequisite")

g_prereq <- graph_from_data_frame(
  d = prerequisite_edges,
  vertices = data.frame(name = nodes$node_id),
  directed = TRUE
)

# NETWORK STATISTICS 

cat("Nodes:", vcount(g_prereq), "\n")
cat("Edges:", ecount(g_prereq), "\n")
cat("Density:", edge_density(g_prereq), "\n")
cat("Average Degree:", mean(degree(g_prereq, mode = "all")), "\n")

in_degree <- degree(g_prereq, mode = "in")
out_degree <- degree(g_prereq, mode = "out")

betweenness_centrality <- betweenness(
  g_prereq,
  directed = TRUE,
  normalized = TRUE
)

closeness_centrality <- closeness(
  g_prereq,
  mode = "out",
  normalized = TRUE
)

centrality_results <- data.frame(
  Course = V(g_prereq)$name,
  In_Degree = in_degree,
  Out_Degree = out_degree,
  Betweenness = betweenness_centrality,
  Closeness = closeness_centrality
)

centrality_results <- centrality_results %>%
  mutate(
    In_Degree_Rank = min_rank(desc(In_Degree)),
    Out_Degree_Rank = min_rank(desc(Out_Degree)),
    Betweenness_Rank = min_rank(desc(Betweenness)),
    Closeness_Rank = min_rank(desc(Closeness))
  ) %>%
  arrange(In_Degree_Rank)

print(centrality_results)
print(
  centrality_results %>%
    arrange(desc(In_Degree)) %>%
    select(Course, In_Degree) %>%
    head(10)
)
print(
  centrality_results %>%
    arrange(desc(Out_Degree)) %>%
    select(Course, Out_Degree) %>%
    head(10)
)
print(
  centrality_results %>%
    arrange(desc(Betweenness)) %>%
    select(Course, Betweenness) %>%
    head(10)
)
print(
  centrality_results %>%
    arrange(desc(Closeness)) %>%
    select(Course, Closeness) %>%
    head(10)
)
print(
  centrality_results %>%
    select(
      Course,
      In_Degree_Rank,
      Out_Degree_Rank,
      Betweenness_Rank,
      Closeness_Rank
    ) %>%
    arrange(In_Degree_Rank)
)

write.csv(
  centrality_results,
  "D-Centrality_Rankings.csv",
  row.names = FALSE
)

write.csv(
  centrality_results %>%
    arrange(desc(In_Degree)) %>%
    select(Course, In_Degree) %>%
    head(10),
  "D-Highest_In_Degree.csv",
  row.names = FALSE
)

write.csv(
  centrality_results %>%
    arrange(desc(Out_Degree)) %>%
    select(Course, Out_Degree) %>%
    head(10),
  "D-Highest_Out_Degree.csv",
  row.names = FALSE
)

write.csv(
  centrality_results %>%
    arrange(desc(Betweenness)) %>%
    select(Course, Betweenness) %>%
    head(10),
  "D-Highest_Betweenness.csv",
  row.names = FALSE
)

write.csv(
  centrality_results %>%
    arrange(desc(Closeness)) %>%
    select(Course, Closeness) %>%
    head(10),
  "D-Highest_Closeness.csv",
  row.names = FALSE
)

# course removal
course_to_remove <- "DATA 419"

if (course_to_remove %in% V(g_prereq)$name) {
  
  distances_from_course <- distances(
    g_prereq,
    v = course_to_remove,
    mode = "out"
  )
  
  affected_courses <- names(distances_from_course[1, ])[
    is.finite(distances_from_course[1, ]) &
      distances_from_course[1, ] > 0
  ]
  
  cat("Course Removed:", course_to_remove, "\n")
  cat("Potential Downstream Courses:", length(affected_courses), "\n")
  print(affected_courses)
  
  write.csv(
    data.frame(Affected_Course = affected_courses),
    "D-Removal_Affected_Courses.csv",
    row.names = FALSE
  )
  
  g_removed <- delete_vertices(g_prereq, course_to_remove)
  
  before_component <- max(components(g_prereq, mode = "weak")$csize)
  after_component <- max(components(g_removed, mode = "weak")$csize)
  
  cat("\nBEFORE REMOVAL\n")
  cat("Nodes:", vcount(g_prereq), "\n")
  cat("Edges:", ecount(g_prereq), "\n")
  cat("Density:", edge_density(g_prereq), "\n")
  
  cat("\nAFTER REMOVAL\n")
  cat("Nodes:", vcount(g_removed), "\n")
  cat("Edges:", ecount(g_removed), "\n")
  cat("Density:", edge_density(g_removed), "\n")
  
  cat("\nLARGEST CONNECTED COMPONENT\n")
  cat("Before Removal:", before_component, "\n")
  cat("After Removal:", after_component, "\n")
  
  cat("\nNETWORK CHANGES\n")
  cat("Nodes Lost:", vcount(g_prereq) - vcount(g_removed), "\n")
  cat("Edges Lost:", ecount(g_prereq) - ecount(g_removed), "\n")
  cat("Largest Component Reduction:", before_component - after_component, "\n")
  
  direct_impacts <- prerequisite_edges %>%
    group_by(to_node, requirement_group, group_logic) %>%
    summarise(
      total_prerequisites = n_distinct(from_node),
      removed_prerequisites = sum(from_node == course_to_remove, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(
      (toupper(group_logic) == "AND" & removed_prerequisites > 0) |
        (toupper(group_logic) == "OR" & removed_prerequisites == total_prerequisites)
    )
  
  blocked_courses <- unique(direct_impacts$to_node)
  
  cat("\nCOURSES WITH FAILED REQUIREMENT GROUPS\n")
  print(blocked_courses)
  
  cat(
    "\nCourses with at least one failed prerequisite group:",
    length(blocked_courses),
    "\n"
  )
  
  write.csv(
    direct_impacts,
    "D-Course_Removal_AND_OR_Results.csv",
    row.names = FALSE
  )
  
  write.csv(
    data.frame(Blocked_Course = blocked_courses),
    "D-Course_Removal_Blocked_Courses.csv",
    row.names = FALSE
  )
  
} else {
  
  cat("Course not found in the prerequisite network.\n")
  
}
node_connections <- data.frame(
  course = V(g_full)$name,
  degree = degree(g_full, mode = "all")
)

nodes_without_edges <- node_connections %>%
  filter(degree == 0)

print(nodes_without_edges)

# impacts 
cat(
  "Courses with at least one failed prerequisite group:",
  length(blocked_courses),
  "\n"
)
print(blocked_courses)

cat("\nCOURSE REMOVAL SUMMARY\n")
cat("Potential downstream courses:", length(affected_courses), "\n")
cat("Courses with failed requirement groups:", length(blocked_courses), "\n")

write.csv(
  direct_impacts,
  "D-Course_Removal_AND_OR_Results.csv",
  row.names = FALSE
)

write.csv(
  data.frame(Blocked_Course = blocked_courses),
  "D-Course_Removal_Blocked_Courses.csv",
  row.names = FALSE
)

offerings <- read.csv("offerings - D.csv")

offerings$course <- trimws(offerings$course)
offerings$academic_year <- trimws(offerings$academic_year)

offering_summary <- offerings %>%
  group_by(course) %>%
  summarise(
    Years_Recorded = n_distinct(academic_year),
    W1_Years_Offered = sum(winter_1_offerings > 0, na.rm = TRUE),
    W2_Years_Offered = sum(winter_2_offerings > 0, na.rm = TRUE),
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

# offering summary 
print(offering_summary)

write.csv(
  offering_summary,
  "Course_Offering_Summary.csv",
  row.names = FALSE
)

network_metrics <- function(graph) {
  
  component_info <- components(graph, mode = "weak")
  
  isolated <- sum(degree(graph, mode = "all") == 0)
  
  longest_chain <- NA
  
  if (is_dag(graph)) {
    
    vertex_order <- as.integer(
      topo_sort(graph, mode = "out")
    )
    
    longest_paths <- rep(0, vcount(graph))
    
    for (vertex in vertex_order) {
      
      next_vertices <- as.integer(
        neighbors(graph, vertex, mode = "out")
      )
      
      if (length(next_vertices) > 0) {
        longest_paths[next_vertices] <- pmax(
          longest_paths[next_vertices],
          longest_paths[vertex] + 1
        )
      }
    }
    
    longest_chain <- max(longest_paths)
    
  }
  
  data.frame(
    Nodes = vcount(graph),
    Edges = ecount(graph),
    Density = edge_density(graph, loops = FALSE),
    Average_Degree = mean(degree(graph, mode = "all")),
    Weak_Components = component_info$no,
    Largest_Component = max(component_info$csize),
    Isolated_Nodes = isolated,
    Longest_Chain_Edges = longest_chain
  )
}


#before and after 
metrics_before <- network_metrics(g_prereq)
print(metrics_before)

write.csv(
  metrics_before,
  "D-Network_Metrics_Before_Removal.csv",
  row.names = FALSE
)

if (exists("g_removed")) {
  
  metrics_after <- network_metrics(g_removed)
  print(metrics_after)
  
  metrics_comparison <- bind_rows(
    Before_Removal = metrics_before,
    After_Removal = metrics_after,
    .id = "Network"
  )
  
  print(metrics_comparison)
  
  write.csv(
    metrics_after,
    "D-Network_Metrics_After_Removal.csv",
    row.names = FALSE
  )
  
  write.csv(
    metrics_comparison,
    "D-Network_Metrics_Comparison.csv",
    row.names = FALSE
  )
}


