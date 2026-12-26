# Red Hydra – Water Distribution Network Analysis

An R project applying data structures, graph algorithms and computational analysis to a simulated water distribution network.

## Overview

Red Hydra models a water distribution system consisting of treatment plants, reservoirs, pumping stations, junctions and demand points.

The project explores how different data structures and algorithms can support operational decisions, including measurement retrieval, event prioritisation and network routing.

The dataset contains:

- 27 network locations.
- 41 connections between locations.
- 19 operational events.
- 45 measurements.

## Implemented Methods

### 1. Data validation
- Validation of unique identifiers and network references.
- Detection of invalid or negative edge weights.
- Consistency checks across the input datasets.

### 2. Measurement retrieval – Hash Tables
- Linear search as a baseline implementation.
- Hash-table indexing using R environments.
- Comparison of retrieval performance and computational complexity.

### 3. Event prioritisation – Priority Queues
- Ordering pending events according to operational priority.
- Handling of ties using event time and event identifiers.
- Comparison between sorting and priority-queue approaches.

### 4. Network Analysis – Graph Algorithms
- Undirected weighted graph representation using `igraph`.
- Breadth-First Search (BFS) for routes with the fewest connections.
- Dijkstra's algorithm for minimum-transit-time routes.
- Analysis of network connectivity, density and memory usage.

### 5. Network Disruption Analysis
- Identification of high-risk connections.
- Simulation of pipe closures following a burst warning.
- Analysis of network reachability before and after the disruption.
- Recalculation and comparison of alternative routes.
- Evaluation of route capacity against event demand.

### 6. Performance Analysis
- Empirical execution-time measurements.
- Comparison of linear search and hash-table retrieval.
- Linear regression to investigate algorithm scaling.
- Memory comparison between adjacency matrices and adjacency lists.

## Repository Structure

```text
red-hydra-network-analysis/
├── README.md
├── R/
│   ├── red-hydra-analysis.R
│   └── project-functions.R
├── data/
│   ├── locations.csv
│   ├── connections.csv
│   ├── events.csv
│   └── measurements.csv
└── results/
    ├── Figure_1_Red_Hydra.png
    ├── Figure_2_Red_Hydra_after_alert.png
    └── Figure_D1_Regression.png
```

## Requirements

- R
- `igraph`
- `collections`

Install the required packages with:

```r
install.packages(c("igraph", "collections"))
```

## Running the Project

From the repository root, execute:

```bash
Rscript R/red-hydra-analysis.R
```

The script validates the input datasets, executes the analyses and generates the figures in the `results/` directory.

## Technologies

- **Language:** R
- **Graph analysis:** igraph
- **Data structures:** Hash tables, priority queues, adjacency lists
- **Algorithms:** BFS, Dijkstra's algorithm, sorting and linear regression
- **Data formats:** CSV

## Project Context

Originally developed as a collaborative university coursework project.

The helper functions in `R/project-functions.R` are starter code provided by the course instructor and are not the project group’s own work.

### My contribution

I was responsible for the burst-warning scenario, the main result and the conclusions of this group project:

- **Risk threshold:** set the closure limit at `risk >= 0.50`, inside the gap in the data between 37 connections at 0.45 or below and 4 critical ones at 0.70 or above.
- **Network disruption:** closed the 4 critical connections on a copy of the network and checked reachability, which showed that `W23` becomes isolated.
- **Rerouting:** compared the route for event `E006` before and after the closures. It changes to `W03 → W05 → W12 → W13 → W11`, and transit time rises from 16 to 29 minutes (+13).
- **Limitations:** the model assumes a static set of events and compares route capacity with event load, without simulating the hydraulics.
The helper functions in `R/project-functions.R` are starter code provided by the course instructor and are not the project group’s own work.

**My contribution:** [describe the parts you worked on]
