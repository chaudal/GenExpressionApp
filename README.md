<h1 align="center">GenExpression</h1>

GenExpression is an educational R Shiny application designed to introduce users to fundamental concepts in bioinformatics and gene expression analysis through interactive visualizations and guided exploration.

The application enables users to:

* Explore real biological gene expression datasets
* Learn the fundamentals of gene expression analysis workflows
* Perform and interpret clustering analyses
* Understand clustering methods such as K-means clustering and hierarchical clustering
* Explore gene expression patterns across experimental conditions
* Investigate biological significance through Gene Ontology (GO) enrichment analysis
* Develop skills in exploratory data analysis of genomic datasets
* Gain hands-on experience with common bioinformatics concepts through an interactive interface
* Learn without prior bioinformatics experience
* Interactive knowledge checks with immediate feedback


GenExpression was developed to make bioinformatics concepts more accessible to students, researchers, and learners from diverse backgrounds through guided exploration and interactive visualizations.

## Intended Audience

This application is designed for:

* Students learning bioinformatics, machine learning, and genomics data analysis
* Individuals seeking an introduction to gene expression analysis
* Researchers and educators interested in interactive bioinformatics teaching tools

## Installation

### Prerequisites

* R
* RStudio recommended
* Use of an R virtual environment is recommended

### Clone Repository

```bash
git clone https://github.com/chaudal/GenExpressionApp.git
cd GenExpressionApp
```

### Install Dependencies

Open R and run:

```r
source("packages.R")
```

### Run Application

```r
shiny::runApp()
```

## Application Components

### Home Page

* Application overview
* Navigation instructions
* Educational objectives

### About the Data

* Exploration of yeast gene expression datasets used in the analysis
* Source dataset downloads
* Overview of genomic dataset structure and metadata

### Clustering Analysis

* Introduction to clustering methods
* Comparison of hierarchical clustering and K-means clustering
* Interactive visualizations explaining clustering concepts
* Methods for selecting an optimal number of clusters (k)
* Cluster-size exploration tools

### Gene Expression Analysis

* Cluster profile plots
* Heatmaps of gene expression patterns
* Exploration of expression changes across stress conditions
* Guided interpretation of biological trends

### Enrichment Analysis

* Gene Ontology (GO) enrichment analysis
* Enrichment tables for GO results
* GO term network visualizations
* Guided biological interpretation exercises

## Dataset

The application uses data from:

**Gasch et al. (2000)**
*Genomic expression programs in the response of yeast cells to environmental changes.*

## Contributors

GenExpression was developed collaboratively by:

* Salem Bajjali M.S. 
* Logain Elnimeiry M.B.S
* Alisha P. Chaudhry M.S.

The project was developed between 2020 and 2022 at the University of Minnesota and has been used there since 2022 as an educational resource in bioinformatics coursework.

## Citation

If you use GenExpression in teaching, presentations, publications, or other academic work, please cite:

```text
Chaudhry, A. P., Bajjali, S., & Elnimeiry, L. (2025). GenExpression: An educational R Shiny application for gene expression analysis [Computer software]. https://github.com/chaudal/GenExpressionApp
```