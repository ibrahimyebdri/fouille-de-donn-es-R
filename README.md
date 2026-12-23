# Data Mining with R Language

## Overview

This project was completed as part of the **Data Mining with R Language** course in the Master's program in Information Systems and Data (SID) at the University of Science and Technology of Oran – Mohamed Boudiaf (USTO-MB).

The goal is to put the main steps of a data mining workflow into practice: exploration, preparation, handling missing values, building models, visualization, and interpreting results.

## Objectives

- Explore the main features of R for data mining.
- Import and explore datasets in CSV format.
- Examine data structures and descriptive statistics.
- Detect and handle missing values.
- Build regression and classification trees.
- Display graphical and text representations of trees.
- Evaluate and interpret model results.

## Project contents

### 1. Electricity consumption analysis

A simple example examines an organization's daily electricity consumption, such as that of a company.

This section includes:
- importing and exploring the data;
- calculating descriptive statistics;
- creating a histogram of daily consumption;
- interpreting the consumption distribution.

### 2. Housing affordability

A regression tree is built from a dataset covering 26 countries over the 1975–2025 period.

**Target variable:** `affordability_proxy`

**Explanatory variables:** `country` and `year`

The model examines differences in the affordability index across countries and years. The project presents the tree graphically and as text, and interprets its split rules.

### 3. Dengue dataset classification

A binary classification tree predicts the target variable `NoYes`, coded as 0 or 1.

The explanatory variables include environmental measurements and geographic coordinates.

This section covers data cleaning, splitting the data into training and test sets, building the tree, the confusion matrix, and classification metrics.

### 4. Network intrusion detection — IDS

A classification tree analyzes network traffic and distinguishes six categories:

- Benign
- Bot
- DDoS
- DoS Hulk
- PortScan
- Web Attack

The analysis covers data preparation, tree construction, graphical and text representations, and evaluation on a test set.

Particular attention is paid to per-class recall to identify attack categories the model does not detect correctly.

## Technologies and tools

- **Language:** R
- **Modeling:** `rpart`
- **Tree visualization:** `rpart.plot`
- **Data format:** CSV
- **Working environment:** Ubuntu and R

## Running the scripts

1. Install R on your system.
2. Install the required packages:

   ```r
   install.packages("rpart")
   install.packages("rpart.plot")
   ```

3. Download or clone the GitHub repository.
4. Place each R script in the same directory as its corresponding CSV file.
5. Open R in the project directory and run the desired script.

   Example:

   ```r
   source("Partie2-ARBRES/exemple02/arbre022.R")
   ```

   Replace the script name with the example you want to run.

Some scripts may prompt you to select a CSV file if it cannot be found in the current working directory.

## Sources and references

### Housing affordability

Dataset: *Global Housing Affordibility Dashboard 1975–2025*.

Source:
https://github.com/imk24/Global-Housing-Affordibility-Dashboard-1975---2025-

### Dengue

References associated with the dataset include the **DAAG** R package and the following publication:

Hales, S., de Wet, N., Maindonald, J., & Woodward, A. (2002). *Potential effect of population and climate changes on global distribution of dengue fever: an empirical model*. The Lancet, 360(9336), 830–834.

DOI: https://doi.org/10.1016/S0140-6736(02)09964-6

DAAG package:
https://CRAN.R-project.org/package=DAAG

### Cybersecurity — CICIDS2017

**Dataset benchmark source:** Canadian Institute for Cybersecurity, University of New Brunswick. *CICIDS2017 Dataset*.

Official source:
https://www.unb.ca/cic/datasets/ids-2017.html

**Reference paper / benchmark:** Sharafaldin, A., Lashkari, A. H., & Ghorbani, A. A. (2018). *Toward Generating a New Intrusion Detection Dataset and Intrusion Traffic Characterization*. 4th International Conference on Information Systems Security and Privacy (ICISSP).

DOI: https://doi.org/10.5220/0006639801080116

*Note: The local CSV files used in the exercises are the files provided for this project. Their exact correspondence with the original source versions should be verified separately.*



## Authors

- YEBDRI Ibrahim
- BENAMAR Anis Chakib
- Nacer Soufiane

**Group 1**

## Academic context

University of Science and Technology of Oran – Mohamed Boudiaf (USTO-MB)  
Master's program in Information Systems and Data (SID)  
Academic year 2026–2027
