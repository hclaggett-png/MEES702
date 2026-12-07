# Network mapping
# a network is a set of vertices connected by edges
# (A-B)(B-C) etc is an edge list
# A chain is a line of sequence connections with no shortcuts
# installing packages
install.packages(c(
    "tidyverse",   # Data wrangling and ggplot2
    "igraph",      # Core network analysis engine
    "tidygraph",   # Tidyverse-friendly wrapper for igraph
    "ggraph",      # ggplot2-style static network visualization
    "visNetwork",  # Interactive HTML/JavaScript network graphs
    "lmtest",      # Granger causality testing (grangertest)
    "network",     # Network object class required by statnet/ergm
    "ergm",        # Exponential Random Graph Models
    "snowboot"     # Vertex and patchwork bootstrap for network inference
))

library(dplyr)
library(readr)
library(igraph)
library(tidygraph)
library(ggraph)
library(visNetwork)

# Chesapeake Bay food web data.
# `group.type` codes the trophic category of each node (1-5); `stock` is the biomass.
nodes <- read_csv("Ches_Bay_nodes.csv", show_col_types = FALSE) |>
    mutate(
        group.type = factor(group.type,
                            levels = 1:5,
                            labels = c("Primary Producers & Detritus", "Primary Consumers",
                                       "Secondary Consumers", "Tertiary Consumers", "Apex Predator"))
    )

edges <- read_csv("Ches_Bay_edges.csv", show_col_types = FALSE) |>
    distinct(from, to, .keep_all = TRUE)

fw_graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

#1
fw_graph |> activate(nodes) |> as_tibble() |> arrange(desc(stock))

#2
row_layout <- fw_graph |>
    activate(nodes) |>
    as_tibble() |>
    mutate(y = as.integer(group.type)) |>  # row number = the numeric code behind group.type
    group_by(y) |>
    mutate(x = row_number() - (n() + 1) / 2) |>  # spread nodes within a row around x = 0
    ungroup() |>
    transmute(x, y)
summary(row_layout)

ggraph(fw_graph, layout = "manual", x = row_layout$x, y = row_layout$y) +
    ggraph::geom_node_point(aes(color = group.type, size = log10(stock + 10))) +
    ggraph::geom_edge_diagonal(color = "gray30",
                               end_cap = circle(2, "mm"),
                               arrow = arrow(length = unit(2, "mm"))) +
    geom_node_text(aes(label = group), repel = TRUE, size = 3)

#5 test

ggraph(fw_graph, layout = "fr") +
    ggraph::geom_node_point(aes(size = log10(stock + 1), color = group.type)) +
    ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5,
                               end_cap = circle(2, "mm"),
                               arrow = arrow(length = unit(2, "mm"))) +
    geom_node_text(aes(label = group), repel = TRUE, size = 3)
theme_void()

# Building an interactive network
vis_nodes <- fw_graph |>
    as_tibble() |>
    mutate(
        label = group,
        level = as.integer(group.type),
        group = group.type,
        value = log10(stock + 10),
        title = paste0("<b>", label, "</b><br>Group: ", group, "<br>Stock: ", stock)
    )

visNetwork(vis_nodes, edges) |>
    visEdges(arrows = "to", color = list(opacity = 0.3)) |>
    visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) |>
    visGroups(groupname = "Primary Producers & Detritus", color = "skyblue") |>
    visGroups(groupname = "Primary Consumers", color = "coral") |>
    visGroups(groupname = "Secondary Consumers", color = "green") |>
    visGroups(groupname = "Tertiary Consumers", color = "pink") |>
    visGroups(groupname = "Apex Predator", color = "maroon") |>
    visLegend() |>
    visHierarchicalLayout(direction = "UD") # up to down direction
# completion of excercise 1
library(dplyr)
library(readr)
library(igraph)
library(tidygraph)
library(ggraph)

# Reuse the Chesapeake Bay food web (same nodes/edges as Exercise 1)
nodes <- read_csv("Ches_Bay_nodes.csv", show_col_types = FALSE) |>
    mutate(
        group.type = factor(group.type,
                            levels = 1:5,
                            labels = c("Primary Producers & Detritus", "Primary Consumers",
                                       "Secondary Consumers", "Tertiary Consumers", "Apex Predator"))
    )

edges <- read_csv("Ches_Bay_edges.csv", show_col_types = FALSE) |>
    distinct(from, to, .keep_all = TRUE)

fw_graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

fw_stats <- fw_graph |>
    activate(nodes) |>
    mutate(
        in_degree     = centrality_degree(mode = "in"),
        out_degree    = centrality_degree(mode = "out"),
        total_degree  = centrality_degree(mode = "all"),
        betweenness   = centrality_betweeness(directed = TRUE, normalized = TRUE),
        closeness_in  = centrality_closeness(mode = "in"),
        closeness_out = centrality_closeness(mode = "out"),
        eigen         = centrality_eigen(directed = TRUE, scale = TRUE)
    ) |>
    as_tibble()

fw_stats |> slice_max(in_degree, n = 5)

fw_stats |> slice_max(betweenness, n = 5)

#2
G = as.igraph(fw_graph)

# order
vcount(G)

#Size
ecount(G)

# Density
igraph::edge_density(G)

transitivity(G)
