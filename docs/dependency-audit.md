# Research dependency audit

A targeted static inspection found machine-specific absolute paths in `HDA-1.ipynb`, `get_linkage_matrix.R`, `hierarchical_clustering.R`, `lasso_pca.R`, `ridge_pca.R`, `spca_tumor_data.R` and `sparse_clustering.R`. Local path values are intentionally omitted.

The inspected code references `TNBC_data.csv`, `tumor_impute.csv` and `spca.R`, which are not present as root files in the current repository inventory. Establish their authorised sources before attempting a clean run. `KMeansSparseCluster.R` did not show direct file I/O in this targeted inspection.

## Proposed migration order

1. Establish the approved input data and external script provenance.
2. Replace machine-specific paths with a documented configurable data directory.
3. Validate the execution order and capture R/Python dependencies.
4. Verify historical outputs and metrics against a clean run.
5. Move source and notebooks only once references have been updated and tested.

The original source files and workspace remain unchanged. This is a static review of eight selected files, not a full dependency graph or executed experiment.
