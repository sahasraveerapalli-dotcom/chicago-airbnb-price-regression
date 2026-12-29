# Predicting Chicago Airbnb Nightly Prices

Multiple linear regression in R to predict the nightly price of Chicago Airbnb listings and estimate what each listing feature is worth.

**Final model:** complete second-order regression with 53 terms. **Test R² = 0.709** on 2,373 held-out listings, adjusted R² = 0.727, median prediction error of about 25%.

*Final project for DSC 323 (Regression Analysis), DePaul University, Fall 2026. Full write-up: [Technical Report (PDF)](report/Technical_Report.pdf).*

![Predicted vs. actual price on the test set](figures/predicted_vs_actual.png)

## Questions

1. Which listing characteristics most strongly predict nightly price?
2. How much does an extra bedroom or bathroom affect price, holding other features constant?
3. How accurately can the model price a listing it has never seen?

## Key findings

- **Minimum nights is the strongest predictor.** Listings with a 32-night minimum are priced about 41% lower per night than comparable listings with a 2-night minimum. Stays that long aren't short-term rentals under Chicago's rules.
- **For entire homes,** each extra bedroom adds about 10% and each extra bathroom about 14%. Price falls as distance from the Loop grows.
- **Private rooms are priced differently.** Guest capacity matters most, at about 11% per guest, and an extra bedroom adds nothing significant.
- **Superhost status matters little.** It ranks near the bottom of the screened predictors.
- **Ridge, Lasso and elastic net didn't beat least squares.**

![Predictor importance by t value](figures/predictor_importance.png)

## Data

- **Source:** [Inside Airbnb](https://insideairbnb.com/get-the-data/), Chicago detailed listings, scraped September 19–20, 2026
- **Size:** 8,695 listings and 90 columns, cleaned to 7,120 listings and 34 predictors
- **Response:** `log(price)`, because price is strongly right-skewed

The raw data isn't stored here. See [data/README.md](data/README.md) for how to get it.

## Methods

- **Cleaning:** removed listings with no price, prices above $2,000, invalid bathroom counts, missing fields or duplicate rows
- **Feature engineering:** distance to the Loop from latitude and longitude, amenity count and indicators, log transforms of skewed predictors
- **Validation:** 2/3 training and 1/3 test split, plus 10-fold cross-validation
- **Modeling:** 14 candidate models over three rounds, from first-order to complete second-order, then Ridge, Lasso and elastic net
- **Variable screening:** forward selection, backward elimination and all-subsets with Mallows' Cp
- **Diagnostics:** VIF, F-tests, t-tests, residual plots and Cook's distance

## Results

| Model | Terms | CV RMSE (log) | Test R² |
| --- | --- | --- | --- |
| Round 1 first-order | 36 | 0.4159 | 0.685 |
| Round 1 complete second-order | 60 | 0.4007 | 0.709 |
| **Round 2 complete second-order (final)** | **53** | **0.4004** | **0.709** |
| Ridge (`lambda.min`) | 60 | 0.4076 | 0.697 |
| Lasso (`lambda.min`) | 58 | 0.4015 | 0.707 |
| Elastic net (`lambda.min`) | 60 | 0.4014 | 0.708 |

## How to run

1. Download the data ([instructions](data/README.md)) and save it as `code/listings.csv`, next to the script.
2. In R, run `install.packages(c("car", "leaps", "glmnet", "corrplot"))`.
3. Open `code/DSC323_Final_Project.R` in RStudio, choose **Session > Set Working Directory > To Source File Location**, and run it from the top.

Built with R 4.5.3. The random seed is 323.

## Limitations

The data are observational, so the coefficients describe associations, not causes. The data are a single snapshot, so seasonality isn't captured, and the model applies only to Chicago.

## Author

**Sahasra Veerapalli**, B.S. Data Science student, DePaul University
