# VBPBB-Enhanced Imputation Analysis

This repository contains R scripts used for the manuscript:
"Enhancing Data Completeness in Time Series: Imputation Strategies for Missing Data Using Significant Periodically Correlated Components."

The scripts include:
- Data preprocessing
- Missing data simulation
- Variable Banpass Periodic Block Bootstrap (VBPBB) periodic component extraction
- Multiple imputation with and without VBPBB
- Evaluation using RMSE and MAE
- Figure generation

Data source:
The temperature data used in this study are publicly available from the Missouri Historical Agricultural Weather Database link for the data: (http://agebb.missouri.edu/weather/history/). For this analysis, we used daily average temperature records were extracted from the Commercial Agriculture Automated Weather Station Network, maintained by the University of Missouri Extension (University of Missouri Extension, n.d.). Using a web-based interface, we selected Albany (Gentry County) as the location for our analysis, with the study period specified from January 1, 2014, to December 16, 2024.

## Reproducing the Analysis

To reproduce the analysis, download the temperature dataset from the data source described above and run the R scripts in the order provided.

Before running the scripts, update the working directory in the code to match the location where the files are saved on your own computer.
