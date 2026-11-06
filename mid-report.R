
library(igraph)
library(dplyr)


# Reload updated CSV files
nodes <- read.csv("node - Sheet1.csv", header = TRUE)
edges <- read.csv("PRE-REQ - relationships.csv", header = TRUE)

# Clean names
nodes$node_id <- trimws(nodes$node_id)
edges$from_node <- trimws(edges$from_node)
edges$to_node <- trimws(edges$to_node)

# Rebuild graph
g <- graph_from_data_frame(
  d = edges,
  vertices = data.frame(name = nodes$node_id),
  directed = TRUE
)

# Edge colours by relationship type
E(g)$color <- ifelse(
  E(g)$relationship_type == "corequisite",
  "darkorange",
  "steelblue"
)

# Edge styles by AND / OR
E(g)$lty <- ifelse(
  E(g)$group_logic == "OR",
  "dashed",
  "solid"
)

# Make graph more spread out
set.seed(123)

graph_layout <- layout_with_fr(
  g,
  niter = 5000,
  area = vcount(g)^2 * 20,
  repulserad = vcount(g)^3 * 20
)

# Give the plotting window more room
par(mar = c(2, 2, 4, 2))

# Plot the graph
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

# Legend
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

# Check updated statistics
cat("Number of Nodes:", vcount(g), "\n")
cat("Number of Edges:", ecount(g), "\n")
density <- edge_density(g, loops = FALSE)
cat("Network Density:", density, "\n")
average_degree <- mean(degree(g, mode = "all"))
cat("Average Degree:", average_degree, "\n")

# Calculate centrality measures

# In-degree: number of incoming prerequisite relationships
in_degree <- degree(g, mode = "in")

# Out-degree: number of courses depending on this course
out_degree <- degree(g, mode = "out")

# Betweenness centrality
betweenness_centrality <- betweenness(
  g,
  directed = TRUE,
  normalized = TRUE
)

# Closeness centrality
closeness_centrality <- closeness(
  g,
  mode = "out",
  normalized = TRUE
)

# Combine results into a table
centrality_results <- data.frame(
  Course = V(g)$name,
  In_Degree = in_degree,
  Out_Degree = out_degree,
  Betweenness = betweenness_centrality,
  Closeness = closeness_centrality
)

# Sort by out-degree
centrality_results <- centrality_results[
  order(-centrality_results$Out_Degree),
]


print(centrality_results)

# Export results
write.csv(
  centrality_results,
  "CS_Centrality_Results.csv",
  row.names = FALSE
)




# Read historical offerings
offerings <- read.csv("offerings.csv")

# Clean course names
offerings$course <- trimws(offerings$course)
offerings$academic_year <- trimws(offerings$academic_year)

# Summarize offerings by course
offering_summary <- offerings %>%
  group_by(course) %>%
  summarise(
    Years_Recorded = n_distinct(academic_year),
    
    W1_Years_Offered = sum(winter_1_offerings > 0),
    W2_Years_Offered = sum(winter_2_offerings > 0),
    
    W1_Years = paste(
      academic_year[winter_1_offerings > 0],
      collapse = ", "
    ),
    
    W2_Years = paste(
      academic_year[winter_2_offerings > 0],
      collapse = ", "
    ),
    
    Both_Terms_Count = sum(
      winter_1_offerings > 0 & winter_2_offerings > 0
    ),
    
    .groups = "drop"
  )

# Display results
print(offering_summary)

# Export results
write.csv(
  offering_summary,
  "Course_Offering_Summary.csv",
  row.names = FALSE
)

