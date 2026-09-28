# Reproducibility Instructions for SPE

This repository provides all the necessary materials to **fully reproduce all findings** (figures and tables) reported in the manuscript on the **Spatial Pattern Entropy** submitted to *International Journal of Geographical Information Science (IJGIS)*.

The materials cover: 

- **Schematic Illustrations in Figures 1–2**
- **Synthetic Benchmark Experiments (Figure 3 and Table 1)** 
- **Case Study 1: Shanghai's Luminous Morphology, 2000–2024 (Figure 4)** 
- **Case Study 2: Spatial associations between housing value and explanatory variables in Columbus (Figure 5 and Table 2)** 

All reproduction workflows start from the **shared source data** in this repository and end with the **analysis/modeling outputs** and **visualizations** presented in the manuscript.

## Runtime Environment

The code has been tested and verified in the following environment:

-   **Operating System**: Windows 11
-   **R version**: 4.5.3
-   **spEDM version**: 1.13

To ensure full reproducibility, it is recommended to match the environment above as closely as possible.

## Directory Structure

The folder is organized by case studies and corresponding figures:

```
├── schematics
│   ├── obs.tif
│   ├── symbols.r                  # Related to Figure 1
│   ├── demo.r                     # Related to Figure 2
|   └── *.rds, *.rmd, *.docx, *.png, *.pdf, etc.
|
├── benchmark
|   ├── uni_entropy.r              # Related to Figure 3
│   ├── bi_association.r           # Related to Figure 4
|   └── *.rds, *.rmd, *.docx, *.png, *.pdf, etc.
|
├── cases
│   ├── ntl
│   |   ├── download_ntl.r
│   |   ├── ntl20**.tif (** from 00 to 24)
│   |   ├── ntl_analysis.r         # Related to Figure 5
|   |   └── *.rds, *.png, *.pdf, etc.
|   |
│   └── hoval
│       ├── hoval_analysis.r       # Related to Figure 6, Table 1
│       ├── table_data.csv         # Numerical data for Table 1
|       └── *.rds, *.png, *.pdf, etc.
|
├── utils
│   ├── symbolize.r                # Symbolic Dynamics
│   ├── infotheo.r                 # Information-Theoretic Measures
|   ├── naturedetector.r           # Nature of Spatial Association
│   ├── bootstrap.r                # Spatial Block Bootstrap Permutation
│   └── bisam.r                    # Bivariate Spatial Association Measure (L-statistic)
|
└── README.md
```

## Required Packages

Please install the following packages before running the scripts:

``` r
install.packages(c("readr", "dplyr", "purrr", "tidyr", "tibble", 
                   "ggplot2", "ggview", "plot3D", "viridis", 
                   "sf", "terra", "tmap", "psych", "gstat", 
                   "gdverse", "bespatial", "infoxtr", "spEDM"), dep = TRUE)
```

## Reproducibility Workflows

### General Instructions

1.  Open the project root directory in Positron.

2.  The `utils` folder contains core functions implementing our proposed **spatial pattern entropy** computation; 
    all other folders house R scripts for generating study-specific figures and tables. 
    All scripts use **relative paths** for data to ensure full project portability.

3.  Run the R scripts in the corresponding folder to generate subfigures and assemble the final composite figure.

------------------------------------------------------------------------

### Schematic diagram (Figure 1)

**Workflow**:

1. Draw required symbols and plots.  
2. Assemble logically into a schematic diagram (Figure 1).

**Reproduce with**:

``` r
source("./schematics/symbols.r")
```

------------------------------------------------------------------------

### Illustrative example (Figure 2)

**Workflow**:

1.  Generate synthetic demo data (Figure 2a).
2.  Demonstrate FNN methodology and generate corresponding plot (Figure 2b).
3.  Illustrate symbolic dynamics pattern recording (Figure 2c).
4.  Compute entropy, mutual information (Figure 2d), normalized mutual information, and association types (Figure 2e).

**Reproduce with**:

``` r
source("./schematics/demo.r")
```

------------------------------------------------------------------------

### Synthetic Benchmarks (Figure 3 and Table 1)

**Workflow**:

1.  Generate synthetic data.
2.  Apply comparative models and our spe model.
3.  Save model outputs.
4.  Generate the results reported in Table 1
5.  Plot and combine the visualizations into Figure 3.

**Reproduce with**:

``` r
source("./benchmark/uni_entropy.r")
source("./benchmark/bi_association.r")
```

------------------------------------------------------------------------

### Shanghai's Luminous Morphology, 2000–2024 (Figure 4)

**Workflow**:

1.  Load raster data (`ntl20**.tif (** from 00 to 24)`).
2.  Apply comparative models and our spe model.
3.  Save outputs.
4.  Plot and combine results into Figure 4.

**Reproduce with**:

``` r
source("./cases/ntl/ntl_analysis.r")
```

------------------------------------------------------------------------

### Spatial associations between housing value and explanatory variables in Columbus (Figure 5 and Table 2)

**Workflow**:

1.  Load spatial data (`columbus.gpkg`).
2.  Apply comparative models and our spe model.
3.  Save model outputs (stored in `.rds`).
4.  Generate visualizations for Figure 5 and export statistical summaries for Table 2.

**Reproduce with**:

``` r
source("./cases/hoval/hoval_analysis.r")
```

> Note on Table 2: Table 2 shares the same data source and analysis workflow as Figure 5. Running the script above will generate the figure outputs and save the numerical results required for Table 2 (stored as *table_data.csv* in the `cases/hoval/` directory).
