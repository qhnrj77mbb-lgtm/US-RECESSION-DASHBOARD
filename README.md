# US Recession Indicator Dashboard

Interactive R Shiny dashboard for forecasting US recessions using machine learning and econometric models. Features real-time economic data visualization, yield curve analysis, and multi-horizon probability forecasts.

(https://8ze8mf-jorge-henao.shinyapps.io/Recession_Indicator_Dashboard/)

<img width="1510" height="859" alt="Screenshot 2026-05-11 at 3 48 50 PM" src="https://github.com/user-attachments/assets/d9a30686-fc2c-4e9e-8a52-82e8edea0691" />

---

## Features

### **Three Interactive Tabs:**

1. **Yield Curve Analysis**
   - 10Y-2Y Treasury spread (Harvey 1988 indicator)
   - 10Y-3M Treasury spread (Estrella & Mishkin 1998)
   - Real-time inversion signals with NBER recession shading
   - Historical spread tracking since 1976

2. **Economic Indicator Explorer**
   - Multi-series comparison with customizable date ranges
   - Key indicators: Unemployment Rate, Sahm Rule, Initial Claims, Fed Funds Rate, Financial Stress Index, Inflation metrics
   - Z-score normalization for cross-series comparison
   - Interactive Plotly visualizations

3. **Recession Probability Models**
   - **4 ML Models:** Logit, Probit, Random Forest, XGBoost
   - **3 Forecast Horizons:** 3-month, 6-month, 12-month ahead
   - Out-of-sample validation (1990–present)
   - Performance metrics: AUC, Brier Score, prediction intervals
   - Real-time probability estimates with risk indicators

---

## Models & Methodology

### **Econometric Models**
- **Logit & Probit:** Classic binary classification models following Estrella & Mishkin (1998)
- Predictors: 10Y-2Y spread, 10Y-3M spread, unemployment rate, Fed funds rate, inflation YoY, industrial production growth

### **Machine Learning Models**
- **Random Forest:** Ensemble method capturing non-linear relationships (500 trees, mtry=3)
- **XGBoost:** Gradient boosting with class imbalance handling (scale_pos_weight optimization)

### **Validation Strategy**
- **Expanding-window cross-validation** from 1990 onwards
- Prevents look-ahead bias by training only on data available at prediction time
- Monthly out-of-sample forecasts for rigorous performance assessment

### **Performance (6-month horizon)**
| Model          | AUC   | Brier Score |
|----------------|-------|-------------|
| XGBoost        | 0.86  | 0.079       |
| Random Forest  | 0.85  | 0.053       |
| Probit         | 0.84  | 0.054       |
| Logit          | 0.84  | 0.054       |

---

## Quick Start

### **Prerequisites**
```r
# Required R packages
install.packages(c(
  "shiny", "shinydashboard", "fredr", "dplyr", "tidyr",
  "plotly", "lubridate", "DT", "pROC", "ranger", "xgboost"
))
```

### **Setup**

1. **Clone the repository:**
```bash
git clone https://github.com/qhnrj77mbb-lgtm/US-RECESSION-DASHBOARD.git
cd US-RECESSION-DASHBOARD
```

2. **Get a FREE FRED API Key:**
   - Sign up at [https://fred.stlouisfed.org/docs/api/api_key.html](https://fred.stlouisfed.org/docs/api/api_key.html)
   - Replace `"FRED-KEY-HERE"` in both scripts with your API key

3. **Pre-compute the models (run once locally):**
```r
source("precompute_recession_models_2_GIT.R")
# This takes ~5-10 minutes and generates 3 .rds files
```

4. **Run the dashboard:**
```r
# Make sure the 3 .rds files are in the same directory
source("app_git_dashboard.R")
# Or in RStudio: Click "Run App" button
```

---

## Project Structure
US-RECESSION-DASHBOARD/
├── app_git_dashboard.R                    # Main Shiny application
├── precompute_recession_models_2_GIT.R    # Model training script
├── recession_models_3m.rds                # Pre-computed 3-month models
├── recession_models_6m.rds                # Pre-computed 6-month models
├── recession_models_12m.rds               # Pre-computed 12-month models
└── README.md

---

## Updating the Models

The pre-computed models contain data up to **March 2026**. To update with the latest data:

```r
# Run the pre-computation script (requires FRED API key)
source("precompute_recession_models_2_GIT.R")

# This will:
# 1. Fetch latest data from FRED
# 2. Re-train all 4 models for 3 horizons (12 total model configurations)
# 3. Generate new .rds files with updated forecasts

# Recommended update frequency: Every 3-6 months
```

---

## Architecture & Optimization

### **Why Pre-Computed Models?**

This dashboard uses a **pre-computation architecture** for optimal performance:

- **Challenge:** Training 1,200+ models (4 models × 3 horizons × 100+ time windows) in real-time caused 30+ second load times and frequent timeouts
- **Solution:** Train models once locally, serialize results as `.rds` files, load instantly in production
- **Result:** Load time reduced from 30s → 0.5s while maintaining full model complexity

This demonstrates production-ready ML deployment patterns: balancing model sophistication with user experience.

---

## Data Sources

- **Economic Data:** [FRED (Federal Reserve Economic Data)](https://fred.stlouisfed.org/)
- **Recession Dates:** [NBER Business Cycle Dating](https://www.nber.org/research/data/us-business-cycle-expansions-and-contractions)

---

## Key References

1. **Harvey, C. R. (1988).** "The Real Term Structure and Consumption Growth." *Journal of Financial Economics*
2. **Estrella, A., & Mishkin, F. S. (1998).** "Predicting U.S. Recessions: Financial Variables as Leading Indicators." *Review of Economics and Statistics*
3. **Kauppi, H., & Saikkonen, P. (2008).** "Predicting U.S. Recessions with Dynamic Binary Response Models." *Review of Economics and Statistics*
4. **Breiman, L. (2001).** "Random Forests." *Machine Learning*
5. **Chen, T., & Guestrin, C. (2016).** "XGBoost: A Scalable Tree Boosting System." *KDD*

---

## Tech Stack

- **Backend:** R 4.0+
- **Framework:** Shiny, shinydashboard
- **Visualization:** Plotly, ggplot2
- **Data Manipulation:** dplyr, tidyr, lubridate
- **ML Libraries:** ranger (Random Forest), xgboost, pROC
- **Data Source:** FRED API (fredr package)

---

## Author

**Jorge Henao**
