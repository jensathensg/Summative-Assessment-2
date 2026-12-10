# Summative Assessment 2

## Real Estate Valuation in New Taipei City Using Multiple and Polynomial Linear Regression

**Overview**
This study analyzes the factors that affect house prices in New Taipei City, Taiwan. Using the UCI Real Estate Valuation Dataset, linear regression models are applied to understand how house age, distance to MRT stations, nearby convenience stores, transaction dates, and geographical location influence property prices.

**Dataset**
The dataset contains 414 real estate transactions with the following variables:

- y_price – House price per unit area
- x1_date – Transaction date
- x2_age – House age
- x3_mrt_dist – Distance to the nearest MRT station
- x4_stores – Number of nearby convenience stores
- x5_lat – Latitude
- x6_lon – Longitude

**Methods and Analysis**
The project uses multiple linear regression, regression, and model selection. It also includes diagnostic tests to check unusual observations, normality, constant variance, and multicollinearity.

Different model evaluation measures, such as RMSE, MAE, and R-squared, are used to compare model performance.

**Packages Used**
The following R packages are used in this analysis:

- readxl
- car
- lmtest
- sandwich
- leaps
- MASS

**How to Run the Project**
- Open the R Markdown in RStudio or in Posit Cloud.
- Make sure that the excel dataset is inside the Dataset folder
- Install the required packages if they are not yet installed.
- Run the code or click **Knit** to generate the report. 



