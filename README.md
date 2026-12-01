
# A stratification system for breast cancer based on basoluminal tumor cells and spatial tumor architecture, Meyer et al., Cancer Cell, 2025 

[![Paper](https://img.shields.io/badge/Paper-CancerCell-blue.svg)](https://doi.org/10.1016/j.ccell.2025.06.019)

This repository contains all code scripts for the breast cancer study from Meyer et al., 2025.

Read the **Cancer Cell paper** here: <https://doi.org/10.1016/j.ccell.2025.06.019>

## News

**11/2026:** The dataset has been added to the [imcdatasets](https://github.com/BodenmillerGroup/imcdatasets) R/Bioconductor package for easy community access.

<p align="center">
  <img src="images/TNBC_GraphicalAbstract.png" width="800">
</p>

## Abstract

Rapid recurrence is common in triple-negative breast cancer. To better understand drivers of recurrence, we use imaging mass cytometry to characterize the tumor phenotype landscapes of 215 triple-negative breast cancer patients. We observe high inter-tumor heterogeneity with eleven tumor cell phenotypes, each of which dominates in an individual patient, and identify a tumor cell phenotype with reduced basoluminal lineage fidelity and stem-like traits that is correlated with rapid disease recurrence. Scoring of tumor-CD8+ T cell interactions identifies patients with inflamed tumors and high HLADR expression. We combine these features in multi-omics analyses of 8 cohorts with 3737 patients across all molecular subtypes to propose five prognostic breast cancer subtypes distinguished by tumor cytokeratin expression profiles and CD8+ T cell spatial patterns. This stratification scheme has direct clinical implications: inflamed tumors show good prognosis and high immunotherapy response rates, whereas patients dominated by basoluminal tumor cells have poor prognosis. 

## Repository structure

This repository contains data analysis scripts for **re-creating all manuscript figures** based on provided data objects from **zenodo** (<https://zenodo.org/records/15304181>). 

Furthermore, the `/pipelines/` directory contains all other data analysis scripts used. It has a `/discovery/` subfolder that contains all relevant scripts for *IMC* data analysis in the discovery cohort, which also contains one sub-folder `/other/` with support scripts. The `/validation/` subfolder contains all scripts for validation of findings (including scripts for *mIF* quantification / *TCGA BRCA* / *MDACC* / *ISPY2* / *PDL1-IHC* / *scRNAseq* patient and organoid analysis).

## Software note

Most scripts are written in the statistical programming language **R**. All **R code** was run with `R version 4.3.2 (2023-10-31)` on Ubuntu 20.04.4. Each `.Rmd` file contains a **Software requirements** section that lists all relevant packages for data analysis and processing. File paths have to be adjusted by the user.

## Data access

Raw data is provided on **Zenodo** and **GEO** as follows:  

| Data type | Repository | Link |
|---|---|---|
| Data analysis objects | Zenodo | [![Zenodo](https://zenodo.org/badge/DOI/10.5281/zenodo.15304181.svg)](https://doi.org/10.5281/zenodo.15304181) |
| IMC data | Zenodo | [![Zenodo](https://zenodo.org/badge/DOI/10.5281/zenodo.10890543.svg)](https://doi.org/10.5281/zenodo.10890543) |
| IF data | Zenodo | [![Zenodo](https://zenodo.org/badge/DOI/10.5281/zenodo.10942403.svg)](https://doi.org/10.5281/zenodo.10942403) |
| scRNAseq organoid data | GEO | GEO Series number: GSE298343 |

The processed dataset is also part of the [imcdatasets](https://github.com/BodenmillerGroup/imcdatasets) R/Bioconductor package (as of 3.24) and can be accessed as follows:

``` r
library(imcdatasets)

# Load single cell data
sce <- Meyer_2025_TripleNegativeBreastCancer(data_type = "sce")

# Load images and masks
images <- Meyer_2025_TripleNegativeBreastCancer(data_type = "images")
masks <- Meyer_2025_TripleNegativeBreastCancer(data_type = "masks")

# Documentation
?imcdatasets::Meyer_2025_TripleNegativeBreastCancer()
```

## License 
[![License: MIT](https://img.shields.io/badge/License-MIT-181717.svg)](LICENSE)

## Issues
[![GitHub](https://img.shields.io/badge/GitHub-issues-181717.svg?logo=github&logoColor=white)](https://github.com/BodenmillerGroup/TNBC_publication/issues)

For problems and questions, please open an issue [here](https://github.com/BodenmillerGroup/TNBC_publication/issues).

## ✉️ Code-related contact

[Lasse Meyer](https://github.com/lassedochreden) lasse.meyer 'at' dqbm.uzh.ch
