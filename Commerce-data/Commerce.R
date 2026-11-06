library(igraph)

# Locate data when run with Rscript, sourced, or run from the project root.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
source_file <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
if (!is.null(source_file)) {
  data_dir <- dirname(normalizePath(source_file))
} else if (length(script_arg)) {
  data_dir <- dirname(normalizePath(sub("^--file=", "", script_arg[1])))
} else if (file.exists("Commerce-data/Commerce-nodes.csv")) {
  data_dir <- normalizePath("Commerce-data")
} else {
  data_dir <- getwd()
}

# Import datasets
nodes <- read.csv(file.path(data_dir, "Commerce-nodes.csv"))
edges <- read.csv(file.path(data_dir, "Commerce-edges.csv"))
availability <- read.csv(file.path(data_dir, "Commerce-historical-availability.csv"))

# Inspect the data
head(nodes)
head(edges)
head(availability)

# Check column names
names(nodes)
names(edges)
names(availability)

# Check dimensions
dim(nodes)
dim(edges)
dim(availability)

# Keep one record per course; the input has no scope_decision column.
nodes_clean <- nodes[!duplicated(nodes$course_code), , drop = FALSE]

# Filter prerequisite edges
edges_clean <- edges[edges$relationship == "Prerequisite", , drop = FALSE]
edges_clean <- edges_clean[
  !duplicated(edges_clean[c("from_course", "to_course")]), , drop = FALSE
]

# Keep edges between included courses
edges_clean <- edges_clean[
  edges_clean$from_course %in% nodes_clean$course_code &
    edges_clean$to_course %in% nodes_clean$course_code,
  , drop = FALSE
]

# Create directed network
g <- graph_from_data_frame(
  d = edges_clean,
  directed = TRUE,
  vertices = nodes_clean
)

# Basic network measures
vcount(g)                      # Number of nodes
ecount(g)                      # Number of edges
edge_density(g)               # Density
mean(degree(g, mode = "all"))  # Average total degree

# Centrality
in_degree <- degree(g, mode = "in")
out_degree <- degree(g, mode = "out")

betweenness_scores <- betweenness(
  g,
  directed = TRUE,
  normalized = TRUE
)

closeness_scores <- closeness(
  g,
  mode = "out",
  normalized = TRUE
)

# Create results table
results <- data.frame(
  course_code = V(g)$name,
  in_degree = in_degree,
  out_degree = out_degree,
  betweenness = betweenness_scores,
  closeness = closeness_scores
)

# Rank by betweenness
results <- results[order(results$betweenness, decreasing = TRUE), ]

print(results)

# Save results
write.csv(
  results,
  file.path(data_dir, "Commerce-centrality-results.csv"),
  row.names = FALSE
)

# Colour nodes by course level.
course_number <- as.numeric(sub(".*?([0-9]{3}).*", "\\1", V(g)$name))
year_level <- floor(course_number / 100)
year_colors <- c(
  "1" = "lightblue",
  "2" = "lightgreen",
  "3" = "orange",
  "4" = "plum"
)
node_colors <- unname(year_colors[as.character(year_level)])
node_colors[is.na(node_colors)] <- "gray80"

# Identify the top 10 courses by out-degree.

out_deg <- degree(g, mode = "out")

top_courses <- names(
  sort(out_deg, decreasing = TRUE)
)[1:10]

node_labels <- rep(NA_character_, vcount(g))

for (i in seq_along(top_courses)) {
  node_labels[V(g)$name == top_courses[i]] <- as.character(i)
}

# Create a spaced-out layout.

set.seed(421)

layout_spaced <- layout_with_graphopt(
  g,
  niter = 3000,
  charge = 0.02,
  mass = 30,
  spring.length = 100
)

# Create two panels.

if (interactive()) {
  dev.new(width = 18, height = 11)
} else {
  pdf(file.path(data_dir, "Commerce-network.pdf"), width = 18, height = 11)
}

layout(
  matrix(c(1, 2), nrow = 1),
  widths = c(4, 1)
)

# Plot the network.

par(mar = c(2, 2, 4, 1))

plot(
  g,
  layout = layout_spaced,

  # Same size for all nodes
  vertex.size = 7,
  vertex.shape = "circle",
  vertex.color = node_colors,
  vertex.frame.color = "gray50",

  # Numbered labels
  vertex.label = node_labels,
  vertex.label.cex = 0.75,
  vertex.label.color = "black",
  vertex.label.dist = 0,

  # Edges
  edge.arrow.size = 0.12,
  edge.color = adjustcolor("gray50", alpha.f = 0.25),
  edge.width = 0.5,

  margin = 0.15,
  main = "Commerce Prerequisite Network"
)

# Draw the legends in a separate panel.

par(mar = c(2, 1, 4, 1))

plot.new()

legend(
  "topleft",
  legend = c(
    "100-level",
    "200-level",
    "300-level",
    "400-level"
  ),
  col = year_colors,
  pch = 19,
  pt.cex = 1.3,
  cex = 0.9,
  bty = "n"
)

course_key <- paste(
  seq_along(top_courses),
  top_courses,
  sep = " = "
)

legend(
  x = 0,
  y = 0.65,
  legend = course_key,
  title = "Top 10 by Out-Degree",
  cex = 0.8,
  bty = "n"
)

# Reset panel layout
layout(1)

if (!interactive()) dev.off()

# Commerce network summary
cat("Nodes:", vcount(g), "\n")
cat("Edges:", ecount(g), "\n")
cat("Density:", round(edge_density(g), 4), "\n")
cat("Average degree:",
    round(mean(degree(g)), 4), "\n")

# Top 5 by out-degree
head(
  sort(degree(g, mode = "out"), decreasing = TRUE),
  5
)

# Top 5 by betweenness
head(
  sort(betweenness(g, directed = TRUE),
       decreasing = TRUE),
  5
)

# Create a standardized relationship CSV
commerce_relationships <- data.frame(
  from_node = edges$from_course,
  to_node = edges$to_course,
  relationship_type = tolower(edges$relationship),
  requirement_group = edges$group_id,
  group_logic = edges$group_logic
)

# Export
write.csv(
  commerce_relationships,
  file.path(data_dir, "Commerce-prerequisite-relationships.csv"),
  row.names = FALSE
)