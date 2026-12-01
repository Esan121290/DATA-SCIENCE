Introduction to Data Science - Final Term Project
Project: Human-AI Interaction Discovery via Clustering
Group: 01

REQUIRED SUBMISSION FILES INCLUDED
1. ids_final_dataset_sample_group_01.csv
   - Sample dataset of Human-AI interaction scientific article records.

2. ids_final_project_group_01.r
   - Complete R program for preprocessing, TF-IDF, clustering, evaluation, visualization, and interpretation.

3. ids_final_project_group_01.pdf
   - IEEE-style research paper report.

ADDITIONAL SUPPORTING FILES
- ids_final_project_group_01.tex: LaTeX source of the report.
- figures/: Figures used in the report.
- outputs/: Sample outputs generated from the dataset for checking expected results.

HOW TO RUN IN RSTUDIO
1. Extract the ZIP file.
2. Open RStudio.
3. Set the working directory to the extracted project folder.
4. Open ids_final_project_group_01.r.
5. Run the full script, or run:
   source("ids_final_project_group_01.r")

EXPECTED OUTPUTS AFTER RUNNING R SCRIPT
The script creates/updates an outputs folder and saves:
- preprocessed_articles.csv
- tfidf_matrix.csv
- evaluation_metrics.csv
- cluster_top_terms.csv
- cluster_summary.csv
- clustered_articles.csv
- umap_clusters.png
- cluster_sizes.png

NOTES
- UMAP visualization is used if the R package 'uwot' is installed.
- If 'uwot' is not installed, the script automatically uses PCA fallback so the project still runs during viva.
- HDBSCAN runs only if the R package 'dbscan' is installed. Otherwise, it is skipped safely.
- If your group number is not 01, rename the files and change group_no <- "01" inside the R script.
