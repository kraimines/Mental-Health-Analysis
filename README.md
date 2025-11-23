# Mental Health Analysis of University Students

**Author:** Ines Kraim  
**Objective:** Analyze factors of stress, anxiety, and depression among university students

## Description

This project conducts a comprehensive statistical analysis of mental health factors affecting university students, including:
- Stress levels and sources
- Anxiety and depression indicators
- Social and relational aspects
- Academic and professional pressures

## Methodology

The analysis uses several statistical techniques:

### 1. Descriptive Statistics
- Distribution by gender
- Distribution by education level
- Distribution by field of study

### 2. Principal Component Analysis (PCA)
- Identifies main dimensions of stress
- Reduces data dimensionality
- Reveals patterns in student responses

### 3. Hierarchical Clustering & K-means
- Groups students into profiles based on their concerns
- Identifies 3 main student profiles:
  1. Students concerned about personal well-being (health, sleep, balance)
  2. Well-balanced students (few concerns)
  3. Students stressed by professional constraints (academic demands, future)

### 4. Multiple Correspondence Analysis (MCA)
- Analyzes categorical variables
- Explores social and relational dimensions

## Key Findings

The analysis reveals three distinct student profiles:
1. **Personal Well-being Focused**: High scores on health, sleep, and life balance
2. **Balanced**: Low scores on both personal and professional concerns
3. **Professionally Stressed**: High scores on academic demands and career worries

Social and relational aspects constitute an important dimension, separating students who feel lonely/excluded from those with established social relationships.

## Files

- `mental_health_analysis.r` - Main R script containing all analyses
- `Untitled form (Responses).xlsx` - Survey data (not included in repository for privacy)

## Requirements

### R Packages
```r
library(dplyr)
library(FactoMineR)
library(factoextra)
library(corrplot)
library(RColorBrewer)
library(readxl)
```

## Installation

1. Install R (version 4.0 or higher)
2. Install required packages:
```r
install.packages(c("dplyr", "FactoMineR", "factoextra", "corrplot", "RColorBrewer", "readxl"))
```

## Usage

1. Place your survey data in the same directory as the script
2. Update the file path in line 18 of the R script:
```r
formulaire <- read_excel("path/to/your/data.xlsx")
```
3. Run the script in R or RStudio:
```r
source("mental_health_analysis.r")
```

## Output

The script generates:
- Descriptive statistics tables
- Pie charts and bar plots for demographic distributions
- Correlation matrix heatmap
- PCA scree plots and biplots
- Cluster dendrograms
- Factor maps for individuals and variables

## License

This project is for educational and research purposes.

## Contact

For questions or collaborations, please contact Ines Kraim.
