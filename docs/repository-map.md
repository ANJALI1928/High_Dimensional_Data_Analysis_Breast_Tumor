# Research file map

Provisional grouping based on existing filenames; verify dependencies and notebook execution order before relocating files.

| Area | Existing files |
| --- | --- |
| Exploratory notebooks | `HDA-1.ipynb`, `HDA-1-1.ipynb`, `HDA-2.ipynb`, `HDA-3.ipynb`, `Untitled.ipynb` |
| Sparse PCA | `spca_tumor_data*.R`, `lasso_pca*.R`, `ridge_pca*.R` |
| Clustering | `KMeansSparseCluster.R`, `sparse_clustering*.R`, `hierarchical_clustering.R` |
| Cluster selection | `elbow_kmeans.R`, `optimal_k_means.R`, `silhouette_kmeans.R` |
| Visualisation and linkage | `make_dendrogram*.ipynb`, `get_linkage_matrix.R`, `linkage_matrix.csv` |
| Normalisation | `undo_normalize.ipynb` |

## Migration checklist

- Identify the canonical version of each experiment by comparing contents and outputs.
- Verify input data permissions and inspect workspace artifacts before sharing.
- Record R and Python versions and dependencies.
- Establish the execution order and reproduce reported metrics.
- Move verified scripts to `src/`, notebooks to `notebooks/`, and approved figures to `figures/` while updating relative paths.
- Keep historical experimental variants until their role is understood.

Existing tracked workspace files are not removed by ignore rules. No original files have been deleted or relocated in this proposal.
