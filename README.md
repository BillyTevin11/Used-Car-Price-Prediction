# Used Car Price Prediction (R)

## Overview
A portfolio project demonstrating end-to-end **Multiple Linear Regression (MLR)** modeling in **R** to predict used car prices using a dataset of **99,187 vehicles**. The project emphasizes statistical rigor, interpretability, and business relevance.

The final model explains **~80.5% of price variation (Adjusted R² ≈ 0.805)** and satisfies all core regression assumptions, making it suitable for real-world pricing and valuation use cases.

---

## Problem Statement
Used car pricing is often subjective, leading to lost margins or slow inventory turnover. This project delivers a **data-driven pricing model** that converts vehicle characteristics into reliable market value estimates.

---

## Data
- **Source:** Kaggle – [Used Cars Dataset](http://kaggle.com/datasets/harishkumardatalab/used-car-prediction-dataset)
- **Size:** 99,187 records
- **Target:** `price`

**Key Features:**
- Year, Mileage, Engine Size, MPG, Tax
- Transmission (categorical)
- Fuel Type (categorical)

---

## Approach
- Exploratory Data Analysis (EDA)
- Log transformations to address skewness and heteroscedasticity
- Interaction term to model non-uniform depreciation
- Iterative model comparison using Adjusted R²
- Full diagnostic validation and VIF checks

**Final Model:**
```
log(price) ~ year * transmission + log(mileage) + tax + mpg + engineSize + fuelType
```

---

## Results
- **Adjusted R²:** ~0.805
- **Statistically significant model (F-test)**
- **No multicollinearity (VIF < 10)**
- **All MLR assumptions satisfied**
- **No influential outliers (Cook’s Distance)**

---

## Tech Stack
- R
- tidyverse
- corrplot
- car (VIF analysis)

---

## Repository Contents
- `Report.pdf` – Full analytical report
- `*.R` – Data prep, modeling, diagnostics
- `*.png` – EDA and diagnostic plots
- `*.RData` – Saved model objects

---

## Author
**Tevin Billy Ochieng**  
MSc Business Analytics | Data Analytics & Modeling Portfolio

---

## Notes
This project focuses on **interpretability and statistical validation**, making it well-suited for business analytics, pricing strategy, and applied regression roles.

