# Bird Strike Risk Prediction

## Objective

The primary goal of this project is to model and predict the probabilities of bird strikes occurring at various airports. By combining historical bird strike incident reports with comprehensive daily weather data, this project aims to forecast the likelihood of a strike on any given day.

Currently, the predictive modeling focuses on the **Denver International Airport (KDEN)**, with plans to scale and apply these models to other major airports in the future.

## What's Completed So Far

### 1. Data Processing and Feature Engineering

-   **Weather & Strike Integration**: Merged NOAA daily weather data with FAA wildlife strike data for Denver International Airport based on the incident date.
-   **Feature Engineering**: Extracted temporal features (seasonality, day of the week, weekend flags) and lag features (1-day, 7-day, 30-day lags, and rolling averages) to capture strike patterns.
-   **Data Imputation**: Handled missing weather information (e.g., temperature, precipitation flags) using logical inferences and rolling 3-day window approximations.

### 2. Exploratory Data Analysis & Visualization

-   Developed an interactive **Shiny application** using Leaflet and Plotly.
-   Visualizes the total historical bird strikes across different states in the US via an interactive choropleth map.

### 3. Predictive Modeling

Formulated the problem as a **binary classification task** (Predicting if a strike will occur or not on a given day). - **Logistic Regression Baseline**: - Trained using generalized linear models on a 70/30 train-test split. - Achieved an AUC of **0.748** with 62% sensitivity and 75% specificity (correctly classifying 62% of actual strike days and 75% of non-strike days). - **XGBoost Classifier**: - Trained using a time-based split (Train: 2008-2019, Test: 2020 onwards) evaluating all engineered features. - Outperformed the baseline with an AUC of **0.770**, correctly classifying 74% of actual strike days (Sensitivity: 0.74).

## Project Structure

-   `/data/`: Contains raw datasets (`Strike_data.csv`, `DEN_weather.csv`) and the engineered `DEN_daily_data.csv`.
-   `/scripts/`:
    -   `data_preprocessing.R`: Cleaning, merging, and missing-value imputation.
    -   `state_visualization.R`: The interactive Shiny App for EDA.
    -   `Logistic_Regression.R`: Baseline classification model.
    -   `Xgboost.R`: Advanced ensemble modeling.
