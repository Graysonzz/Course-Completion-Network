# Course-Completion-Network

R analysis and visualization of the Commerce prerequisite network.

Install the required package once in R:

```r
install.packages("igraph")
```

Run from the project root:

```sh
Rscript Commerce-data/Commerce.R
```

You can also source `Commerce-data/Commerce.R` in an interactive R session.
The script opens a plot window interactively and saves a PDF when run with
`Rscript`.

Files in `Commerce-data/`:

- `Commerce.R`: data loading, network analysis, and plotting.
- `Commerce-nodes.csv`: course records.
- `Commerce-edges.csv`: course relationships.
- `Commerce-historical-availability.csv`: historical course availability.
- `Commerce-centrality-results.csv`: generated centrality results.
- `Commerce-network.pdf`: generated network plot.

Computer science and data science have one script each. 
- <course>_Removal_Affected_courses  This is the file that will show which courses are affected in downstream 
- Network_Meteric_Removal_<course>   This compared the metrics before and after the removal. 

Computer Science data set
- offerings
- node
- PRE_REQ relations

Data Science data set
- offerings
- node
- data_Science_relationships
