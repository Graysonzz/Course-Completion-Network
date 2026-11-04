library(igraph)
# Read CSV files
nodes <- read.csv("node - Sheet1.csv", header = TRUE)
edges <- read.csv("PRE-REQ - relationships.csv", header = TRUE)


# Create graph
g <- graph_from_data_frame(
  d = edges,
  vertices = nodes,
  directed = TRUE
)

plot(g)
# Network statistics
num_nodes <- vcount(g)
num_edges <- ecount(g)

cat("Number of Nodes:", num_nodes, "\n")
cat("Number of Edges:", num_edges, "\n")

average_degree <- mean(degree(g))

cat("Average Degree:", average_degree, "\n")

