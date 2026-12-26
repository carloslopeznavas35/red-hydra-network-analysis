# ==============================================================================
# Red Hydra: helper functions
# Common starter code provided by the course instructor; it is not the project
# group's own work. Loaded by final2_red_hydra_project.R with source().
# ==============================================================================

library(igraph)
library(collections)

# ------------------------------------------------------------------------------
# Data loading and validation
# ------------------------------------------------------------------------------

# Reads the four CSV files of a dataset folder. Returns a list with
# locations, connections, events and measurements.
load_project_data <- function(base_dir) {
  list(
    locations    = read.csv(file.path(base_dir, "locations.csv"), stringsAsFactors = FALSE),
    connections  = read.csv(file.path(base_dir, "connections.csv"), stringsAsFactors = FALSE),
    events       = read.csv(file.path(base_dir, "events.csv"), stringsAsFactors = FALSE),
    measurements = read.csv(file.path(base_dir, "measurements.csv"), stringsAsFactors = FALSE)
  )
}

# Checks keys, references, weights and priorities. Returns TRUE or stops
# with an error.
validate_project_data <- function(data) {
  if (anyDuplicated(data$locations$location_id)) stop("duplicated location_id")
  if (anyDuplicated(data$events$event_id)) stop("duplicated event_id")
  if (anyDuplicated(data$measurements$measurement_id)) stop("duplicated measurement_id")
  ids <- data$locations$location_id
  if (!all(c(data$connections$source, data$connections$target) %in% ids))
    stop("connection refers to an unknown location")
  if (!all(c(data$events$origin, data$events$destination) %in% ids))
    stop("event refers to an unknown location")
  if (!all(data$measurements$location_id %in% ids))
    stop("measurement refers to an unknown location")
  if (!all(is.finite(data$connections$weight))) stop("non-finite weight")
  if (any(data$connections$weight < 0)) stop("negative weight: Dijkstra is not valid")
  if (any(data$events$priority < 1)) stop("priority must be >= 1")
  TRUE
}

# ------------------------------------------------------------------------------
# Latest reliable measurement lookup (D1)
# ------------------------------------------------------------------------------

# Linear baseline: inspects every row. Returns the row of `id` with
# quality "ok" and the largest time_min, or NULL.
latest_reliable_linear <- function(measurements, id) {
  best <- NULL
  for (i in seq_len(nrow(measurements))) {
    row <- measurements[i, ]
    if (row$location_id == id && row$quality == "ok") {
      if (is.null(best) || row$time_min > best$time_min) best <- row
    }
  }
  best
}

# Index as a hash table: an environment with one entry per location,
# holding its latest reliable row.
build_index_environment <- function(measurements) {
  reliable <- measurements[measurements$quality == "ok", ]
  ordered <- reliable[order(reliable$time_min), ]
  index <- new.env(hash = TRUE, parent = emptyenv())
  for (i in seq_len(nrow(ordered))) {
    row <- ordered[i, ]
    index[[row$location_id]] <- row
  }
  index
}

# Index as a sorted table: one row per location (its latest reliable
# row), with the location_id as row name.
build_index_sorted_table <- function(measurements) {
  reliable <- measurements[measurements$quality == "ok", ]
  ordered <- reliable[order(reliable$location_id, -reliable$time_min), ]
  latest <- ordered[!duplicated(ordered$location_id), ]
  rownames(latest) <- latest$location_id
  latest
}

# Latest reliable row of `id` from either index, or NULL.
lookup_latest_reliable <- function(index, id) {
  if (is.environment(index)) {
    if (exists(id, envir = index, inherits = FALSE)) index[[id]] else NULL
  } else {
    if (id %in% rownames(index)) index[id, ] else NULL
  }
}

# ------------------------------------------------------------------------------
# Event prioritisation (D2)
# ------------------------------------------------------------------------------
# Order: priority (1 = most urgent), then time_min, then event_id.

# Pending events sorted once with order().
prioritize_with_order <- function(events) {
  pending <- events[events$status == "pending", , drop = FALSE]
  pending[order(pending$priority, pending$time_min, pending$event_id), , drop = FALSE]
}

# Pending events inserted one by one in a priority queue and extracted
# from the most urgent. priority_queue() extracts the largest key first,
# so the key is negated.
prioritize_with_queue <- function(events) {
  pending <- events[events$status == "pending", , drop = FALSE]
  key <- -(pending$priority * 1e9 + pending$time_min * 1e4 + rank(pending$event_id))
  queue <- priority_queue()
  for (i in seq_len(nrow(pending))) queue$push(i, priority = key[i])
  served <- integer(0)
  while (queue$size() > 0) served <- c(served, queue$pop())
  pending[served, , drop = FALSE]
}

# ------------------------------------------------------------------------------
# Network construction, routing and plotting (D3-D5)
# ------------------------------------------------------------------------------

# Undirected weighted igraph object built from the two tables.
build_network <- function(locations, connections) {
  vertices <- locations
  colnames(vertices)[colnames(vertices) == "name"] <- "location_name"
  colnames(vertices)[colnames(vertices) == "location_id"] <- "name"
  graph_from_data_frame(connections, directed = FALSE, vertices = vertices)
}

# Route of one event that minimises `weights` (Dijkstra). With
# weights = NA every connection counts 1 (fewest links, BFS). Returns
# the nodes, the edge ids and the total weight (Inf if unreachable).
route_event <- function(network, event, weights = E(network)$weight) {
  if (event$origin == event$destination) {
    return(list(nodes = event$origin, edge_ids = integer(0), total_weight = 0))
  }
  result <- suppressWarnings(shortest_paths(network, from = event$origin,
                                            to = event$destination, weights = weights, output = "both"))
  nodes <- as_ids(result$vpath[[1]])
  edge_ids <- as.integer(result$epath[[1]])
  total <- if (length(nodes) == 0) Inf else sum(weights[edge_ids])
  list(nodes = nodes, edge_ids = edge_ids, total_weight = total)
}

# Network drawn at the x_km, y_km coordinates, with `route` highlighted.
draw_route <- function(network, route, title) {
  on_route <- seq_len(ecount(network)) %in% route$edge_ids
  plot(network,
       layout = cbind(V(network)$x_km, V(network)$y_km),
       vertex.color = as.integer(factor(V(network)$type)) + 1,
       vertex.size = 14, vertex.label.cex = 0.7,
       edge.label = E(network)$weight, edge.label.cex = 0.6,
       edge.color = ifelse(on_route, "orange", "grey60"),
       edge.width = ifelse(on_route, 4, 1),
       main = title)
}

# ------------------------------------------------------------------------------
# Larger inputs for time and memory measurements
# ------------------------------------------------------------------------------

# Measurements table repeated `factor` times, with new measurement ids.
grow_measurements <- function(measurements, factor) {
  grown <- measurements[rep(seq_len(nrow(measurements)), times = factor), ]
  grown$measurement_id <- paste0(grown$measurement_id, "_", seq_len(nrow(grown)))
  rownames(grown) <- NULL
  grown
}

# Random undirected network with V locations and E connections.
random_network <- function(V, E) {
  ids <- paste0("N", seq_len(V))
  edges <- data.frame(from = sample(ids, 6 * E, TRUE), to = sample(ids, 6 * E, TRUE))
  edges <- unique(edges[edges$from < edges$to, ])
  if (nrow(edges) < E) stop("E is too large for V")
  graph_from_data_frame(edges[seq_len(E), ], directed = FALSE, vertices = data.frame(name = ids))
}

# ------------------------------------------------------------------------------
# Validation tests
# ------------------------------------------------------------------------------

# Returns a named logical vector with one result per test. Requires
# build_latest_reliable_index() and prioritize_events() to be defined by the
# calling script. `cases` holds the dataset-specific test inputs.
run_project_tests <- function(data, cases) {
  index <- build_latest_reliable_index(data$measurements)
  baseline <- latest_reliable_linear(data$measurements, cases$trap_location)
  normal_case <- !is.null(baseline) && identical(baseline$measurement_id,
                                                 lookup_latest_reliable(index, cases$trap_location)$measurement_id)
  
  missing_identifier <- is.null(latest_reliable_linear(data$measurements, cases$absent_id)) &&
    is.null(lookup_latest_reliable(index, cases$absent_id))
  
  order_ids <- prioritize_events(data$events)$event_id
  tie <- sort(cases$tie_events)
  deterministic_tie <- match(tie[1], order_ids) < match(tie[2], order_ids)
  
  network <- build_network(data$locations, data$connections)
  selected <- prioritize_events(data$events)[1, ]
  edge_id <- suppressWarnings(get.edge.ids(network, cases$removed_connection))
  modified_connection <- edge_id > 0 && !identical(route_event(network, selected)$nodes,
                                                   route_event(delete_edges(network, edge_id), selected)$nodes)
  
  invalid <- data
  invalid$connections$weight[1] <- -1
  negative_weight_rejected <- inherits(try(validate_project_data(invalid), silent = TRUE),
                                       "try-error")
  
  c(normal_case = normal_case, missing_identifier = missing_identifier,
    deterministic_tie = deterministic_tie, modified_connection = modified_connection,
    negative_weight_rejected = negative_weight_rejected)
}