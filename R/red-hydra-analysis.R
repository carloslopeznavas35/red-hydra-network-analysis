# ==============================================================================
# Red Hydra: water distribution network analysis
# University group project
#
# Covers data validation, measurement lookup, event prioritisation, network
# routing, a burst-warning scenario, validation tests and timing benchmarks.
#
# Requirements: the igraph and collections packages, project_functions.R and the
# four Red Hydra CSV files (locations, connections, events, measurements) in the
# same folder as this script.
# Output: three PNG figures and summary tables printed to the console.
# ==============================================================================

# ------------------------------------------------------------------------------
# Section 1: Setup, data loading and validation
# ------------------------------------------------------------------------------

# When run with Rscript, use the script's own folder as the working directory.
# In an interactive session, set the working directory to that folder first.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_arg) && !interactive()) {
  setwd(dirname(normalizePath(sub("^--file=", "", script_arg[1]))))
}
# Load the course-provided helper functions
source("project_functions.R")

# Load the four Red Hydra CSV files into a named list
data <- load_project_data("data")

# Validate unique keys, location references, weights (>= 0) and priorities (>= 1)
stopifnot(validate_project_data(data))

# ------------------------------------------------------------------------------
# Section 2: Linear baseline, O(n) per query
# ------------------------------------------------------------------------------
# Two reference cases:
#   - W05 returns M025 (time_min = 30) and ignores the later reading M042
#     (time_min = 45), whose quality is "suspect".
#   - W08 returns NULL because it has no reliable measurement.
print(latest_reliable_linear(data$measurements, "W05"))
print(latest_reliable_linear(data$measurements, "W08"))

# ------------------------------------------------------------------------------
# Section 3.1: Latest reliable measurement with a hash table (D1)
# ------------------------------------------------------------------------------
# Cost: O(n log n) to build the index, then O(1) expected time per query.
# The dataset documentation cites about 40,000 lookups per day, so the index is
# built once and reused instead of scanning every row for each query.

# Bind the interface used by run_project_tests() to the chosen D1 structure
# (an R environment used as a hash table)
build_latest_reliable_index <- build_index_environment

# Build the hash index once from measurements.csv
index <- build_latest_reliable_index(data$measurements)

# Verify exact agreement with the linear baseline on W05, W08, and all locations
stopifnot(identical(latest_reliable_linear(data$measurements, "W05"), lookup_latest_reliable(index, "W05")))
stopifnot(identical(latest_reliable_linear(data$measurements, "W08"), lookup_latest_reliable(index, "W08")))
all_ok <- all(sapply(data$locations$location_id, function(id) {
  identical(latest_reliable_linear(data$measurements, id), lookup_latest_reliable(index, id))
}))
stopifnot(all_ok)

# ------------------------------------------------------------------------------
# Section 3.2: Event prioritisation (D2)
# ------------------------------------------------------------------------------
# All pending events are known in advance, so they are sorted once with order()
# (priority, then time_min, then event_id). The first event is used in the
# routing sections below.
prioritize_events <- prioritize_with_order
attention <- prioritize_events(data$events)
print(attention)
selected <- attention[1, ]
print(selected)


# ------------------------------------------------------------------------------
# Section 3.3: Network representation and memory use (D3)
# ------------------------------------------------------------------------------
# Build an undirected weighted graph, then compare the in-memory size of its
# adjacency matrix and adjacency list.
network <- build_network(data$locations, data$connections)
stopifnot(is_simple(network), !is_directed(network), all(E(network)$weight >= 0))
adj_list <- as_adj_list(network)
density <- edge_density(network)
cat("Network density:", round(100 * density, 2), "%\n")

measure_space <- function(g, neighbours = as_adj_list(g)) {
  mat <- as_adjacency_matrix(g, sparse = FALSE)
  stopifnot(sum(mat) == 2 * ecount(g), sum(lengths(neighbours)) == sum(mat))
  data.frame(V = vcount(g), E = ecount(g),
             matrix_bytes = as.numeric(object.size(mat)),
             list_bytes = as.numeric(object.size(neighbours)))
}

# Hold the average degree close to Hydra's 82/27 while increasing V.
set.seed(2026)
sizes <- c(100, 200, 500, 1000)
larger <- lapply(sizes, function(n) {
  g <- random_network(n, round(n * ecount(network) / vcount(network)))
  measure_space(g)
})
memory_table <- rbind(measure_space(network, adj_list), do.call(rbind, larger))
print(memory_table)
cat("R", as.character(getRversion()), "igraph", as.character(packageVersion("igraph")), "\n")


# ------------------------------------------------------------------------------
# Section 3.4: Routing by fewest pipes or least transit time (D4)
# ------------------------------------------------------------------------------
# BFS (weights = NA) minimises the number of pipes; Dijkstra minimises the total
# transit time in minutes.
bfs_route <- route_event(network, selected, weights = NA)
dijk_route <- route_event(network, selected)
# The unweighted call ignores minutes. Recover them from the original edges.
route_summary <- function(method, route) {
  stopifnot(length(route$nodes) > 0)
  minutes <- E(network)$weight[route$edge_ids]
  data.frame(method, path = paste(route$nodes, collapse = " -> "),
             links = length(minutes), legs = paste(minutes, collapse = " + "),
             total_min = sum(minutes))
}
routes <- rbind(route_summary("BFS", bfs_route),
                route_summary("Dijkstra", dijk_route))
print(routes)
stopifnot(routes$total_min[2] == dijk_route$total_weight,
          routes$total_min[2] <= routes$total_min[1],
          routes$links[1] <= routes$links[2])
cat("Minutes saved:", diff(rev(routes$total_min)), "\n")
print(distances(network, v = selected$origin, weights = E(network)$weight))
cat("Minimum route capacity (L/s):", min(E(network)$capacity[dijk_route$edge_ids]), "\n")

# Figure 1: network map with the recommended route highlighted.
# Coordinates are in kilometres; edge labels are transit times in minutes.
xy <- cbind(V(network)$x_km, V(network)$y_km)
colours <- c(treatment_plant = "#93C5FD", intake = "#A5F3FC", reservoir = "#69D6B0",
             pumping_station = "#F5BE67", junction = "#DEE5ED",
             district_meter = "#F9E770", demand_point = "#E8A7CF")
on_route <- seq_len(ecount(network)) %in% dijk_route$edge_ids
png("Figure_1_Red_Hydra.png", width = 2700, height = 1800, res = 240)
par(mar = rep(0, 4), family = "sans")
plot(network, layout = xy, rescale = FALSE, asp = NA,
     xlim = c(-0.25, 8.7), ylim = c(-0.3, 5.75),
     vertex.size = 37, vertex.color = colours[V(network)$type],
     vertex.frame.color = "#334155", vertex.label.color = "#102A43",
     vertex.label.family = "sans", vertex.label.cex = 0.79,
     edge.width = ifelse(on_route, 5, 1.5),
     edge.color = ifelse(on_route, "#D45505", "#94A3B8"),
     edge.label = E(network)$weight, edge.label.cex = 0.8,
     edge.label.color = "#142F48", edge.label.family = "sans",
     edge.label.bg = "white")
legend(6.6, 5.45, legend = gsub("_", " ", names(colours)), bty = "n",
       pch = 21, pt.bg = colours, pt.cex = 1.6, cex = 0.92, y.intersp = 1.45)
legend(6.6, 2.4, legend = paste(selected$event_id, "-", dijk_route$total_weight, "min"),
       col = "#D45505", lwd = 4, bty = "n", cex = 0.95)
dev.off()

# ------------------------------------------------------------------------------
# Section 3.5: Burst-warning scenario (D5)
# ------------------------------------------------------------------------------
# Close the high-risk mains and reroute the selected event. The original network
# is left intact so that the routes before and after can be compared.

# 1. Derive the limit from the data: look for the largest gap in sorted risks
risk_sorted <- sort(E(network)$risk)
gaps        <- diff(risk_sorted)
gap_pos     <- which.max(gaps)
cat("Largest gap in risk values:", risk_sorted[gap_pos], "->",
    risk_sorted[gap_pos + 1], "(width", round(max(gaps), 2), ")\n")

risk_limit <- 0.50   # inside the gap (0.45, 0.70]
stopifnot(risk_limit > risk_sorted[gap_pos], risk_limit <= risk_sorted[gap_pos + 1])
cat("Mains below the gap:", sum(E(network)$risk < risk_limit),
    "| mains at or above the limit:", sum(E(network)$risk >= risk_limit), "\n")

# 2. Close every main with risk >= limit (on a copy; network stays intact)
closed_ids <- which(E(network)$risk >= risk_limit)
closed_table <- data.frame(
  from = ends(network, closed_ids)[, 1],
  to   = ends(network, closed_ids)[, 2],
  risk = E(network)$risk[closed_ids],
  capacity = E(network)$capacity[closed_ids])
print(closed_table[order(-closed_table$risk), ], row.names = FALSE)

closed_network <- delete_edges(network, closed_ids)
stopifnot(ecount(network) == 41,
          ecount(closed_network) == ecount(network) - length(closed_ids))

# 3. Reachability from the origin of the selected event (Inf = unreachable)
reach_before <- distances(network,        v = selected$origin, weights = E(network)$weight)[1, ]
reach_after  <- distances(closed_network, v = selected$origin, weights = E(closed_network)$weight)[1, ]
unreachable  <- names(reach_after)[is.infinite(reach_after)]
cat("Reachable before:", sum(is.finite(reach_before)), "of", vcount(network), "\n")
cat("Reachable after: ", sum(is.finite(reach_after)),  "of", vcount(closed_network), "\n")
cat("Unreachable from", selected$origin, ":", unreachable, "\n")

# 4. Recalculated route (Dijkstra on the reduced network)
after_route <- route_event(closed_network, selected)
stopifnot(length(after_route$nodes) > 0, is.finite(after_route$total_weight))


# 5. Before / after comparison
bottleneck <- function(g, route) min(E(g)$capacity[route$edge_ids])
comparison <- data.frame(
  situation  = c("Before alert", "After alert"),
  path       = c(paste(dijk_route$nodes,  collapse = " -> "),
                 paste(after_route$nodes, collapse = " -> ")),
  links      = c(length(dijk_route$edge_ids), length(after_route$edge_ids)),
  total_min  = c(dijk_route$total_weight, after_route$total_weight),
  min_capacity_Ls = c(bottleneck(network, dijk_route),
                      bottleneck(closed_network, after_route)))
print(comparison, row.names = FALSE)
cat("Extra transit time:", after_route$total_weight - dijk_route$total_weight, "min\n")
cat("Event load:", selected$load, "L/s | bottleneck after alert:",
    comparison$min_capacity_Ls[2], "L/s ->",
    ifelse(comparison$min_capacity_Ls[2] >= selected$load, "capacity OK", "CAPACITY EXCEEDED"), "\n")

# Sanity checks against the values expected for Red Hydra
stopifnot(length(closed_ids) == 4, identical(unreachable, "W23"),
          dijk_route$total_weight == 16, after_route$total_weight == 29)


# Figure 2: network after the burst warning (closed mains dashed red, new route
# orange, unreachable locations outlined in red).
# after_route$edge_ids refer to the reduced network, so the route is matched to
# the original edges by their endpoints.
edge_key  <- function(a, b) paste(pmin(a, b), pmax(a, b))
all_ends  <- ends(network, E(network))
net_keys  <- edge_key(all_ends[, 1], all_ends[, 2])
route_keys <- edge_key(head(after_route$nodes, -1), tail(after_route$nodes, -1))

is_closed <- seq_len(ecount(network)) %in% closed_ids
on_after  <- net_keys %in% route_keys

png("Figure_2_Red_Hydra_after_alert.png", width = 2700, height = 1800, res = 240)
par(mar = rep(0, 4), family = "sans")
plot(network, layout = xy, rescale = FALSE, asp = NA,
     xlim = c(-0.25, 8.7), ylim = c(-0.3, 5.75),
     vertex.size = 37, vertex.color = colours[V(network)$type],
     vertex.frame.color = ifelse(V(network)$name %in% unreachable, "red", "#334155"),
     vertex.frame.width = ifelse(V(network)$name %in% unreachable, 4, 1),
     vertex.label.color = "#102A43", vertex.label.family = "sans",
     vertex.label.cex = 0.79,
     edge.width = ifelse(on_after, 5, ifelse(is_closed, 3, 1.5)),
     edge.color = ifelse(on_after, "#D45505", ifelse(is_closed, "red", "#94A3B8")),
     edge.lty   = ifelse(is_closed, 2, 1),
     edge.label = E(network)$weight, edge.label.cex = 0.8,
     edge.label.color = "#142F48", edge.label.family = "sans",
     edge.label.bg = "white")
legend(6.6, 5.45, legend = gsub("_", " ", names(colours)), bty = "n",
       pch = 21, pt.bg = colours, pt.cex = 1.6, cex = 0.92, y.intersp = 1.45)
legend(6.6, 2.4, legend = c(paste(selected$event_id, "-", after_route$total_weight, "min"),
                            "closed main (risk >= 0.50)"),
       col = c("#D45505", "red"), lwd = c(4, 3), lty = c(1, 2), bty = "n", cex = 0.95)
dev.off()


# ------------------------------------------------------------------------------
# Section 4: Validation tests
# ------------------------------------------------------------------------------
# Cases: reliable-reading lookup, missing identifier, priority tie, removed
# connection and rejection of a negative weight.
cases <- list(
  trap_location      = "W05",
  absent_id          = "W08",
  tie_events         = c("E006", "E007"),
  removed_connection = c("W05", "W12")
)

test_results <- run_project_tests(data, cases)
print(test_results)
stopifnot(all(test_results))



# ------------------------------------------------------------------------------
# Section 5: Empirical timing and linear regression
# ------------------------------------------------------------------------------
# Benchmark Q = 200 repeated queries across four dataset sizes (n = 45 to 9,000)
Q <- 200
factors <- c(1, 20, 50, 200)

timing_d1 <- do.call(rbind, lapply(factors, function(f) {
  grown   <- grow_measurements(data$measurements, f)
  linear  <- system.time(for (q in 1:Q) latest_reliable_linear(grown, "W05"))[["elapsed"]]
  build   <- system.time(idx <- build_latest_reliable_index(grown))[["elapsed"]]
  indexed <- system.time(for (q in 1:Q) lookup_latest_reliable(idx, "W05"))[["elapsed"]]
  data.frame(rows = nrow(grown), linear = linear, build = build, indexed = indexed)
}))
print(timing_d1)

# Fit linear regression models T(n) = a + b * n to illustrate scaling
fit_lin  <- lm(linear ~ rows, data = timing_d1)
fit_hash <- lm(indexed ~ rows, data = timing_d1)
r2_lin   <- round(summary(fit_lin)$r.squared, 4)

# Export a high-resolution plot of the timings and fitted lines
png("Figure_D1_Regression.png", width = 2000, height = 1300, res = 300)
plot(timing_d1$rows, timing_d1$linear, pch = 16, col = "#C0392B", cex = 1.3,
     ylim = c(0, max(timing_d1$linear) * 1.12),
     xlab = "Measurement rows (n)", ylab = "Elapsed time for 200 queries (s)",
     main = "D1 Scaling: Linear Baseline vs. Hash Index (Linear Regression)")
grid(col = "gray85", lty = "dotted")
abline(fit_lin, col = "#C0392B", lwd = 2, lty = 2)
points(timing_d1$rows, timing_d1$indexed, pch = 17, col = "#1F618D", cex = 1.3)
abline(fit_hash, col = "#1F618D", lwd = 2, lty = 2)
legend("topleft", bty = "n", pch = c(16, 17), lty = 2, lwd = 2,
       col = c("#C0392B", "#1F618D"),
       legend = c(paste0("Linear scan: O(n) (R^2 = ", r2_lin, ")"),
                  "Hash environment: O(1) expected"))
dev.off()