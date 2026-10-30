library(igraph)
library(dplyr)

# Import datasets
nodes <- read.csv("Commerce-nodes.csv")
edges <- read.csv("Commerce-edges.csv")
availability <- read.csv("Commerce-historical-availability.csv")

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