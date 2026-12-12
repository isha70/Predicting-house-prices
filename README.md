# House Price Prediction using Linear Regression (R)

Predicts house sale prices from property, suburb, and seller features using multiple linear regression in R.

## Dataset
Housing data of [Melbourne] suburbs: [7537] training rows, [1886] test rows. See data_dictionary.txt for column details.

## Approach
1. Combined train and test data; dropped columns with many missing values
2. Filled remaining missing values with training-set means
3. Created dummy variables for Suburb, Type, Method, SellerG, CouncilArea
4. Removed multicollinearity using VIF
5. Selected features with stepwise regression
6. Validated on a 70/30 split, then retrained on the full training data

## Results
Validation RMSE: [398800]
(about 37% of the average house price of ~$1.07M)

## How to run
Open linear_regression.R in RStudio (needs dplyr and car packages), keep the CSV files in the same folder, and run the script.
