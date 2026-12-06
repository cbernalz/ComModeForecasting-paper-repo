# ComModeForecasting Paper Code Repository

This repository contains code and resources for reproducing the results from the
paper [*Forecasting Healthcare Utilization by Integrating Wastewater and Hospitalization Surveillance Data*]().

## Repository Structure
- `data/`: Contains datasets used in the analysis.
- `results/`: Contains output results from the scripts within the results-scripts directory.
- `results-scripts/`: Contains scripts to reproduce the results and figures from the paper.
- `scratch/`: Contains exploratory code and analyses that were not included in the final paper.
Each main folder contains subfolders organized by specific analyses or figures except `results-scripts/helpers/` which contains helper functions used across multiple scripts.  
Each subfolder within the main folders also contains a README file with more details about its contents.

## Getting Started
To reproduce the results from the paper, follow these steps:
1. Ensure [Julia](https://julialang.org/downloads/) and [R](https://www.r-project.org/) are installed on your system.
2. Download required Julia packages. 
```julia
using Pkg
Pkg.add(["DataFrames", "CSV", "Dates", "LogExpFunctions", "FilePathsBase"])
Pkg.add(url="https://github.com/cbernalz/ComModeForecasting.jl") ## Model Package
Pkg.add(url="https://github.com/igoldsteinh/concRt.jl")
```
3. Download required R packages. For wwinference package, refer to the instructions [here](https://cdcgov.github.io/ww-inference-model/).
```R
install.packages(c("tidyverse", "here", "patchwork", "formattable", "paletteer", "sns", "scoringutils", "lubridate", "slider", "glue", "ggrepel", "ckanr", "fs", "ggh4x", "brms", "bayesplot", "jsonlite", "foreach", "doParallel", "scales", "hubEnsembles", "forecast", "viridis"))
```
4. Follow the instructions in each subfolder's README file to run the scripts and reproduce the results.

