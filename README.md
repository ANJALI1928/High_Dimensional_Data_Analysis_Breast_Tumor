# High-dimensional breast tumour proteomics

Exploratory statistical research on candidate protein features using missing-data imputation, sparse dimensionality reduction and robust clustering.

## Research workflow

```mermaid
flowchart TD
 A[Protein expression data] --> B[Variance-normalised KNN imputation]
 B --> C[Sparse PCA]
 C --> D[Robust sparse clustering]
 D --> E[Exploratory evaluation]
```

## Reported findings

The original project notes report 42 patients, 8,071 protein features, approximately 40% missingness, 50 selected features capturing 97% of variance, 24 discriminative proteins and 63% classification accuracy. These are historical reported results, not independently reproduced benchmarks. The variance definition, evaluation split and biological interpretation require verification.

## Repository navigation

See [research file map](docs/repository-map.md) for the existing notebooks and R scripts. Original experiments remain in their original locations to avoid breaking relative paths.

## Reproducibility and limitations

The project uses R and Python notebooks. A locked dependency environment and a verified execution order are not yet available. Review data provenance and permissions before reproducing the experiments. Small sample size and substantial missingness limit generalisation. Candidate protein features should not be interpreted as clinically validated biomarkers.

## Original project notes

This project presents a pipeline for identifying key protein biomarkers from high-dimensional tumor proteomics data using robust preprocessing, dimensionality reduction, and clustering techniques.

📁 Dataset
Samples: 42 tumor patients

Features: 8,071 protein expression levels

Missing Data: ~40% of the dataset

🧹 Data Preprocessing
Applied variance-normalized KNN (var-norm KNN) to impute missing values.

The method considers the variance of each feature during KNN-based restoration, improving imputation quality and downstream analysis reliability.

📉 Dimensionality Reduction
Used Sparse Principal Component Analysis (Sparse PCA) to reduce dimensionality while preserving interpretability.

Identified 50 key features (biomarkers) that captured 97% of the total variance in the dataset.

🔍 Clustering & Feature Selection
Implemented Robust Sparse K-means Clustering (RSKC) to perform simultaneous clustering and feature selection.

Isolated 24 discriminative proteins that contributed most to sample separation.

Achieved a 63% classification accuracy, indicating meaningful biological subgroup differentiation.

💡 Objective
To enable exploratory biomarker discovery in small-sample, high-dimensional omics data by integrating robust imputation, interpretable feature reduction, and sparse clustering.

