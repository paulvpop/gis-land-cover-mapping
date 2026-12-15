# A network plot can be used to visually depict the most important co-occurring parameters of a model.
# As hundreds of models have been run for this study, the parameterisation of the top models can be
# used to create these network plots.

# Set the working directory:
# ctrl+Shift+H or setwd("D:/GIS/LULC-SIANG")

# Load the confusion matrices and parameter summaries:
lnd_conf <- read.csv("landsat_confusion_matrix.csv", check.names = FALSE)
sent_conf <- read.csv("sentinel_confusion_matrix.csv", check.names = FALSE)

lnd_sum <- read.csv("landsat_parameter_summary.csv", check.names = FALSE)
sent_sum <- read.csv("sentinel_parameter_summary.csv", check.names = FALSE)

## For Landsat ####

# This is an upper triangular matrix that needs to be converted to a full matrix (so
# the values in the upper triangle needs to be mirrored in the lower triangle too)

# Convert to matrix (excluding the first column which has row names)

mat <- as.matrix(lnd_conf[, -1])
rownames(mat) <- lnd_conf[[1]]

# Fill lower triangular portion by transposing upper triangular
mat[lower.tri(mat)] <- t(mat)[lower.tri(mat)]

# Convert back to dataframe
lnd_conf_complete <- data.frame(X = rownames(mat), mat, check.names = FALSE)

# Load a necessary library:
library(dplyr)

# Create a named vector for easy lookup
count_lookup <- setNames(lnd_sum$count_normalised, lnd_sum$parameter)

# Create a copy of the confusion dataframe to preserve the original
lnd_conf2 <- lnd_conf_complete

# Get the parameter names
row_params <- lnd_conf[[1]]
col_params <- colnames(lnd_conf)[2:(ncol(lnd_conf))]

# Apply normalization
for(i in seq_along(row_params)) {
  for(j in seq_along(col_params)) {
    # Skip if it's the same parameter (diagonal) - should be 1
    if(i == j) {
      lnd_conf2[i, j+1] <- 1
      next
    }
    
    # Get the co-occurrence value (check both upper and lower triangular)
    cooccur_value <- lnd_conf2[i, j+1]
    
    # If NA in current position, check the symmetric position
    if(is.na(cooccur_value)) {
      cooccur_value <- lnd_conf2[j, which(colnames(lnd_conf2) == row_params[i])]
    }
    
    # Normalise any valid co-occurrence value that are found
    if(!is.na(cooccur_value)) {
      param1 <- row_params[i]
      param2 <- col_params[j]
      
      min_count <- min(count_lookup[param1], count_lookup[param2])
      #sum_count <- count_lookup[param1]+count_lookup[param2]
      
      lnd_conf2[i, j+1] <- cooccur_value / min_count
      #lnd_conf2[i, j+1] <- cooccur_value / sum_count
    }
  }
}

# Network graph creation based on https://r-graph-gallery.com/250-correlation-network-with-igraph.html
# and https://r-graph-gallery.com/251-network-with-node-size-based-on-edges-number.html

# Load the igraph library for network graph creation:
library(igraph)

# Create a clean version of the network by removing NA edges

# To do that, first convert the data frame to matrix and give the row names from sent_conf2
mat_lnd <- as.matrix(lnd_conf2[, -1])
rownames(mat_lnd) <- lnd_conf2$X

# Select a threshold for correlations. Ideally keep only high correlations above 0.5, but
# if the graph looks bad, reduce it. In this case, I have used a threshold of 0.4.
mat_lnd[mat_lnd<0.4] <- 0

# Replace NA with 0 or remove NA edges
mat_lnd[is.na(mat_lnd)] <- 0

# Create a new network without NA values
network_clean <- graph_from_adjacency_matrix(mat_lnd, 
                                             mode = "undirected", 
                                             weighted = TRUE,
                                             diag = FALSE)

# Remove isolated nodes if any
network_clean <- delete_vertices(network_clean, degree(network_clean) == 0)

# Now plot the clean network

set.seed(7) # Set and run with the same random seed number to generate the 
# exact same plot again next time

png("landsat_network_fr_layout.png", width = 1400, height = 1400, res = 300)

par(mar = c(0, 0, 2, 0), cex.main = 0.8)

deg <- degree(network_clean, mode = "all")
plot(network_clean, 
     layout = layout_with_fr(network_clean),
     vertex.size = deg * 4, 
     vertex.color = rgb(0.1, 0.7, 0.8, 0.5),
     vertex.label.cex = 0.6,
     edge.color = "red",
     #edge.width = E(network_clean)$weight * 3,  # Scale edge width by weight
     main = "Network graph of parameters in top models of Landsat",
     margin = c(0, 0, 0, 0))

dev.off()

## For Sentinel ####

# This is an upper triangular matrix that needs to be converted to a full matrix (so
# the values in the upper triangle needs to be mirrored in the lower triangle too)

# Convert to matrix (excluding the first column which has row names)
mat2 <- as.matrix(sent_conf[, -1])
rownames(mat2) <- sent_conf[[1]]

# Fill lower triangular portion by transposing upper triangular
mat2[lower.tri(mat2)] <- t(mat2)[lower.tri(mat2)]

# Convert back to dataframe
sent_conf_complete <- data.frame(X = rownames(mat2), mat2, check.names = FALSE)

# Create a named vector for easy lookup
count_lookup2 <- setNames(sent_sum$count_normalised, sent_sum$parameter)

# Create a copy of the confusion dataframe to preserve the original
sent_conf2 <- sent_conf_complete

# Get the parameter names
row_params2 <- sent_conf[[1]]
col_params2 <- colnames(sent_conf)[2:(ncol(sent_conf))]

# Apply normalization
for(i in seq_along(row_params2)) {
  for(j in seq_along(col_params2)) {
    # Skip if it's the same parameter (diagonal) - should be 1
    if(i == j) {
      sent_conf2[i, j+1] <- 1 
      next
    }
    
    # Get the co-occurrence value (check both upper and lower triangular)
    cooccur_value <- sent_conf2[i, j+1]
    
    # If NA in current position, check the symmetric position
    if(is.na(cooccur_value)) {
      cooccur_value <- sent_conf2[j, which(colnames(sent_conf2) == row_params2[i])]
    }
    
    # Normalise any valid co-occurrence value that are found
    if(!is.na(cooccur_value)) {
      param1 <- row_params2[i]
      param2 <- col_params2[j]
      
      min_count <- min(count_lookup2[param1], count_lookup2[param2])
      sent_conf2[i, j+1] <- cooccur_value / min_count
    }
  }
}

# Create a clean version of the network by removing NA edges

# For that, first convert to matrix and give the row names from sent_conf2
mat_sent <- as.matrix(sent_conf2[, -1])
rownames(mat_sent) <- sent_conf2[[1]]

# Select a threshold for correlations. Ideally keep only high correlations above 0.5, but
# if the graph looks bad, reduce it. In this case, I have used a low threshold of 0.1.
mat_sent[mat_sent<0.1] <- 0

# Replace NA with 0 or remove NA edges
mat_sent[is.na(mat_sent)] <- 0

# Create a new network without NA values
network_clean2 <- graph_from_adjacency_matrix(mat_sent, 
                                             mode = "undirected", 
                                             weighted = TRUE,
                                             diag = FALSE)


# Remove isolated nodes if any
network_clean2 <- delete.vertices(network_clean2, degree(network_clean2) == 0)

# Now plot the clean network

set.seed(42) # Set and run with the same random seed number to generate the 
# exact same plot again next time

png("sent_network_fr_layout.png", width = 1400, height = 1400, res = 300)

par(mar = c(0, 0, 2, 0), cex.main = 0.8)

deg <- degree(network_clean2, mode = "all")
plot(network_clean2, 
     layout = layout_with_fr(network_clean2),
     vertex.size = deg * 4, 
     vertex.color = rgb(0.1, 0.7, 0.8, 0.5),
     vertex.label.cex = 0.6,
     edge.color = "red",
     edge.width = E(network_clean2)$weight * 2,  # Scale edge width by weight
     main = "Network graph of parameters in top models of Sentinel",
     margin = c(0, 0, 0, 0))

dev.off()

# Note: Every time, you re-run the plotting step, it produces a variant of the plot with the
# same sizes of bubbles/nodes and overlaps but with different orientations of the networks.
If you want a consistently reproducible plot, set a seed during the step.**

