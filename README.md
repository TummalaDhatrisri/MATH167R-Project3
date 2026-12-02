# MATH167R-Project3

## Introduction

This project uses the dunnhumby Complete Journey dataset to analyze customer purchasing behavior, identify customer segments, and predict household retention.

The project combines exploratory data analysis, feature engineering, Principal Component Analysis (PCA), K-means clustering, and logistic regression to investigate how customer transaction patterns can support data-driven marketing decisions.

## Research Objectives

The project focuses on the following objectives:

1. Analyze household purchasing behavior using transaction history.
2. Identify customer segments based on purchasing characteristics.
3. Apply PCA to reduce the dimensionality of behavioral features.
4. Build and compare logistic regression models for predicting customer retention.
5. Develop a proposed marketing budget allocation based on customer segments.

## Dataset

The project uses three datasets from the dunnhumby Complete Journey data:
The transaction dataset contains household IDs, basket IDs, product IDs, quantities, sales values, discounts, and transaction timestamps.
The demographic dataset contains household characteristics such as age, income, home ownership, marital status, and household size.
The product dataset provides product information, including department, brand, product category, and product type.

## Tools and Technologies

- R: Data cleaning, feature engineering, statistical analysis, and modeling
- tidyverse, tidymodels
- factoextra: PCA and clustering visualizations
- cluster: Silhouette analysis
- car: Variance inflation factor analysis
- ggplot2: Data visualization

## Project Structure

Math167R-Project3/
│
├── data/
│   └── processed/
│
├── figures/
│   ├── screeplot_pca.png
│   ├── variables_pca.png
│   ├── elbow_method.png
│   ├── silouette_plot.png
│   └── customersegmentation.png
|   └── calibration_plot.png
│
├── scripts/
│   └── Project3Code.R
│
├── report/
│   └── Project3Analysis.qmd
|   └── Project3Summary.qmd
|   └── Project3Analysis.html
|   └── Project3Summary.html
│
├── README.md
├── .gitignore
└── Project3.Rproj

## How to Run the Project

1. Clone the repository.
2. Open the project in RStudio.
3. Install the required R Packages.
4. Make sure the Complete Journey datasets are available in the expected data directory.
5. Run the R script or render the Quarto reports.

## Limitations + Future Improvements
- Address the imbalance between retained and non-retained households
- Improve logistic regression stability and investigate separation.
- Remove duplicate PCA score columns
- Validate marketing budget allocations using expected campaign costs and incremental returns.

## Conclusion

This project demonstrates how customer transaction data can be transformed into meaningful behavioral features and used for segmentation and retention analysis.
The PCA-based logistic regression showed promising initial predictive performance, while the clustering analysis identified four groups with different purchasing patterns.
The results provide a foundation for customer-focused marketing strategies and demonstrate the application of data science techniques to a real-world business problem.
