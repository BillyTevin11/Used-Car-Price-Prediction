# TASK P1: PREPARATION AND DATA LOADING

## A. Install and load necessary packages
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("corrplot", quietly = TRUE)) install.packages("corrplot")
library(tidyverse)
library(corrplot)

## B. Loading the Dataset
car_data <- read_csv("used_cars.csv")

## C. Clean column names and assign correct types
car_data <- car_data %>%
  # Drop the initial unnamed index column (if present)
  select(-starts_with("..."), -starts_with("X")) %>%
  # Rename columns for consistency (lowercase and remove special chars)
  rename_all(~tolower(gsub(" ", "", .))) %>%
  rename_all(~gsub("[^a-zA-Z0-9_]", "", .)) %>%
  
  # Ensure proper type assignment for the variables
  mutate(
    # Categorical variables
    transmission = as.factor(transmission),
    fueltype = as.factor(fueltype),
    model = as.factor(model),
    make = as.factor(make),
    
    # Continuous variables
    price = as.numeric(price),
    year = as.numeric(year),
    mileage = as.numeric(mileage),
    tax = as.numeric(tax),
    mpg = as.numeric(mpg),
    enginesize = as.numeric(enginesize)
  )

# Define the set of variables
continuous_vars <- c("price", "year", "mileage", "tax", "mpg", "enginesize")
categorical_vars <- c("transmission", "fueltype", "model", "make")




# TASK D1: DESCRIPTIVE STATISTICS 

## A. Continuous Variables: Mean and Standard Deviation
continuous_stats <- car_data %>%
  select(all_of(continuous_vars)) %>%
  summarise(across(everything(), 
                   list(mean = ~mean(., na.rm = TRUE), 
                        sd = ~sd(., na.rm = TRUE)))) %>%
  pivot_longer(cols = everything(), 
               names_to = c("Variable", ".value"), 
               names_sep = "_")

print(continuous_stats)



## B. Categorical Variables: Counts (Frequency Tables)
# Note: Full output for 'model' and 'make' is very long. Only top 5 printed for brevity.
for (var in categorical_vars) {
  cat(paste("\nTop 5 Counts for:", toupper(var), "\n"))
  print(head(sort(table(car_data[[var]]), decreasing = TRUE), 5))
}



## C. Pearson Correlation Matrix (Numeric)

# Include continuous predictors exclusively in the correlation plot
cor_vars <- c("price", "year", "mileage", "tax", "enginesize", "mpg")
cor_data <- car_data %>% select(all_of(cor_vars))

final_cor_data <- model.matrix(~ ., data = cor_data)[, -1]


cor_matrix_numeric <- cor(final_cor_data, use = "pairwise.complete.obs")

print(cor_matrix_numeric)

# Save the graphic version of the correlation matrix
png("Correlation Matrix.png", width = 1000, height = 1000, res = 125)
corrplot(
  cor_matrix_numeric, method = "number", type = "upper", order = "original", 
  tl.cex = 0.8, tl.col = "black",tl.srt = 0,  mar = c(0, 0, 1, 0),
  title = "Correlation Matrix"
)
dev.off()




# TASK D2 : EXPLORATORY DATA ANALYSIS - Individual Relationships

# 1. CONTINUOUS PREDICTORS (Scatter Plots)
# -----------------------------------------------------------

# (i) Plot: Price vs. Year

library(ggplot2)
options(scipen = 999)


p_year <- ggplot(car_data, aes(x = year, y = price)) +
  geom_point()+
  labs(title = "Relationship: Price vs. Year", x = "Year", y = "Price ($)") +
  theme_minimal()

p_year

ggsave("Relationship_Price_vs_year.png", plot = p_year, width = 6, height = 4)





# (ii) Plot: Price vs. Mileage
p_mileage <- ggplot(car_data, aes(x = mileage, y = price)) +
  geom_point() +
  labs(title = "Relationship: Price vs. Mileage", x = "Mileage", y = "Price ($)") +
  theme_minimal()

p_mileage

ggsave("Relationship_Price_vs_mileage.png", plot = p_mileage, width = 6, height = 4)





# (iii) Plot: Price vs. Tax
p_tax <- ggplot(car_data, aes(x = tax, y = price)) +
  geom_point() +
  labs(title = "Relationship: Price vs. Tax", x = "Tax", y = "Price ($)") +
  theme_minimal()

p_tax

ggsave("Relationship_Price_vs_tax.png", plot = p_tax, width = 6, height = 4)





# (iv)Plot: Price vs. MPG
p_mpg <- ggplot(car_data, aes(x = mpg, y = price)) +
  geom_point() +
  labs(title = "Relationship: Price vs. Mpg", x = "Mpg", y = "Price ($)") +
  theme_minimal()

p_mpg

ggsave("Relationship_Price_vs_mpg.png", plot = p_mpg, width = 6, height = 4)





# (v) Plot: Price vs. EngineSize
p_enginesize <- ggplot(car_data, aes(x = enginesize, y = price)) +
  geom_point() +
  labs(title = "Relationship: Price vs. Engine Size", x = "Engine Size", y = "Price ($)") +
  theme_minimal()

p_enginesize

ggsave("Relationship_Price_vs_enginesize.png", plot = p_enginesize, width = 6, height = 4)


# 2. CATEGORICAL PREDICTORS (Box Plots)
# -----------------------------------------------------------

# (i) Plot: Price vs. Transmission
p_transmission <- ggplot(car_data, aes(x = transmission, y = price, fill = transmission)) +
  geom_boxplot() +
  labs(title = "Relationship: Price vs. Transmission", x = "Transmission", y = "Price ($)") +
  theme_minimal() +
  theme(legend.position = "none")

p_transmission

ggsave("Relationship_Price_vs_transmission.png", plot = p_transmission, width = 6, height = 4)


# (ii) Plot: Price vs. Fueltype
p_fueltype <- ggplot(car_data, aes(x = fueltype, y = price, fill = fueltype)) +
  geom_boxplot() +
  labs(title = "Relationship: Price vs. Fuel Type", x = "Fuel Type", y = "Price ($)") +
  theme_minimal() +
  theme(legend.position = "none")

p_fueltype

ggsave("Relationship_Price_vs_fueltype.png", plot = p_fueltype, width = 6, height = 4)



# TASK M1: INITIAL MODEL FORMULATION

if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
library(tidyverse)


# DEFINE MODEL FORMULA
# The formula includes all continuous predictors and the categorical predictors.
# R automatically handles the creation of dummy variables for 'transmission' and 'fueltype'.
# Note: 'model' and 'make' are excluded as per earlier analysis decisions.
model_formula <- price ~ year + mileage + tax + mpg + enginesize + transmission + fueltype

# 3. FIT THE INITIAL MULTIPLE LINEAR REGRESSION MODEL
initial_mlr_model <- lm(model_formula, data = car_data)

# 4. REVIEW INITIAL SUMMARY OUTPUT
print(summary(initial_mlr_model))

# Save the model object for use in subsequent tasks (M2, M3, R1)
# You should run this line to save the model to your R environment
save(initial_mlr_model, file = "Initial MLR Model.RData")


# TASK M2: MODEL REFINEMENT - Non-Linear Transformations

## Output: Comparison of R-squared for transformed models

## A. SETUP AND DATA LOADING (P1: Re-included)
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
library(tidyverse)

# Load the dataset
car_data <- read_csv("used_cars.csv")

# Data Preparation/Cleaning
car_data <- car_data %>%
  select(-starts_with("..."), -starts_with("X")) %>%
  rename_all(~tolower(gsub(" ", "", .))) %>%
  rename_all(~gsub("[^a-zA-Z0-9_]", "", .)) %>%
  
  # Ensure all variables are correctly typed
  mutate(
    transmission = as.factor(transmission),
    fueltype = as.factor(fueltype),
    price = as.numeric(price),
    year = as.numeric(year),
    mileage = as.numeric(mileage),
    tax = as.numeric(tax),
    mpg = as.numeric(mpg),
    enginesize = as.numeric(enginesize),
    
    # M2: CREATE TRANSFORMED VARIABLES 
    # Log transformation for highly skewed/decay variables
    log_price = log(price),
    log_mileage = log(mileage)
  ) %>%
  # Remove rows with NAs/Infs created by log(0) or log(NA)
  filter(is.finite(log_price) & is.finite(log_mileage))




## B. DEFINE MODEL FORMULAS
# Base Predictors (for M0, M1, M2):
base_predictors <- "year + mileage + tax + mpg + enginesize + transmission + fueltype"

# M0: Initial Model (for comparison, using original predictors)
m0_formula <- as.formula(paste("price ~", base_predictors))
m0_model <- lm(m0_formula, data = car_data)

# M1: Predictor Transformation Only (Log Mileage)
m1_formula <- price ~ year + log_mileage + tax + mpg + enginesize + transmission + fueltype
m1_model <- lm(m1_formula, data = car_data)

# M2: Response AND Predictor Transformation (Log Price and Log Mileage)
# This is often the best-performing model for price prediction (log-log model)
m2_formula <- log_price ~ year + log_mileage + tax + mpg + enginesize + transmission + fueltype
m2_model <- lm(m2_formula, data = car_data)




## C. COMPARE MODEL PERFORMANCE (Adjusted R-squared)
comparison_df <- data.frame(
  Model = c("M0: Initial (Price vs Mileage)", 
            "M1: Log(Mileage) Transformation", 
            "M2: Log(Price) and Log(Mileage)"),
  Adj_R_Squared = c(
    summary(m0_model)$adj.r.squared,
    summary(m1_model)$adj.r.squared,
    summary(m2_model)$adj.r.squared
  )
)

print(comparison_df)

print(summary(m2_model))




## D. SELECT BEST MODEL
# The model with the highest Adj. R-squared is selected for the next phase (Task M3)
# Based on typical results for price prediction, M2 is expected to be the best.
best_model_m2 <- m2_model
save(best_model_m2, file = "Best Model M2.RData")



# TASK M3: MODEL REFINEMENT : INTERACTION TERMS
# -----------------------------------------------------------
# Output: Comparison of R-squared and Summary of Final Model
# -----------------------------------------------------------

# 1. SETUP AND DATA LOADING (Re-included for execution integrity)
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
library(tidyverse)

# Load the dataset
car_data <- read_csv("used_cars.csv")

# Data Preparation/Cleaning (Must include M2 transformations)
car_data <- car_data %>%
  select(-starts_with("..."), -starts_with("X")) %>%
  rename_all(~tolower(gsub(" ", "", .))) %>%
  rename_all(~gsub("[^a-zA-Z0-9_]", "", .)) %>%
  mutate(
    transmission = as.factor(transmission),
    fueltype = as.factor(fueltype),
    price = as.numeric(price),
    year = as.numeric(year),
    mileage = as.numeric(mileage),
    tax = as.numeric(tax),
    mpg = as.numeric(mpg),
    enginesize = as.numeric(enginesize),
    
    # M2 Transformations: Log transformation of response and key predictor
    log_price = log(price),
    log_mileage = log(mileage)
  ) %>%
  # Filter out NAs/Infs resulting from log transformation
  filter(is.finite(log_price) & is.finite(log_mileage))


# 2. DEFINE BASELINE MODEL (M2)
# M2: Log(Price) ~ Linear Predictors + Log(Mileage)
m2_formula <- log_price ~ year + log_mileage + tax + mpg + enginesize + transmission + fueltype
m2_model <- lm(m2_formula, data = car_data)


# 3. FIT MODEL WITH INTERACTION TERM (M3)
# Interaction Hypothesis: The effect of Year (depreciation rate) depends on Transmission type.
# R shorthand 'year * transmission' expands to: year + transmission + year:transmission
m3_formula <- log_price ~ year * transmission + log_mileage + tax + mpg + enginesize + fueltype
m3_model <- lm(m3_formula, data = car_data)


# 4. COMPARE MODEL PERFORMANCE (Adjusted R-squared)
comparison_df <- data.frame(
  Model = c("M2: Baseline (Log-Log)", 
            "M3: M2 + Year * Transmission"),
  Adj_R_Squared = c(
    summary(m2_model)$adj.r.squared,
    summary(m3_model)$adj.r.squared
  )
)

print(comparison_df)

# Check if the interaction term is statistically significant (optional, but good practice)
# Use the anova() function to compare nested models
print(anova(m2_model, m3_model))


# 5. SELECT FINAL MODEL AND PRINT SUMMARY
# The model with the higher Adj. R-squared and/or statistically significant interaction
# (p-value < 0.05 in ANOVA) is selected as the best_model_m3.
best_model_m3 <- m3_model 

print(summary(best_model_m3))

# Save the final model object for subsequent tasks (R1, R2)
save(best_model_m3, file = "final_mlr_model_m3.RData")

coefficients(best_model_m3)




# TASK M4: FINAL MODEL & VIF CHECK
# -----------------------------------------------------------
# Output: VIF values for all non-interaction predictors
# -----------------------------------------------------------

# 1. SETUP AND DATA LOADING
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("car", quietly = TRUE)) install.packages("car") # Required for VIF
library(tidyverse)
library(car)

# Load the dataset
car_data <- read_csv("used_cars.csv")

# Data Preparation/Cleaning (Including necessary M2 transformations)
car_data <- car_data %>%
  select(-starts_with("..."), -starts_with("X")) %>%
  rename_all(~tolower(gsub(" ", "", .))) %>%
  rename_all(~gsub("[^a-zA-Z0-9_]", "", .)) %>%
  
  mutate(
    transmission = as.factor(transmission),
    fueltype = as.factor(fueltype),
    price = as.numeric(price),
    year = as.numeric(year),
    mileage = as.numeric(mileage),
    tax = as.numeric(tax),
    mpg = as.numeric(mpg),
    enginesize = as.numeric(enginesize),
    
    # M2 Transformations
    log_price = log(price),
    log_mileage = log(mileage)
  ) %>%
  filter(is.finite(log_price) & is.finite(log_mileage))


# 2. DEFINE VIF CHECK MODEL (M4_VIF)
# NOTE: The VIF model MUST exclude the interaction term (year:transmission)
# but MUST include the response transformation (log_price) and all other predictors.
vif_formula <- log_price ~ year + log_mileage + tax + mpg + enginesize + transmission + fueltype
m4_vif_model <- lm(vif_formula, data = car_data)


# 3. CALCULATE VARIABLE INFLATION FACTOR (VIF) VALUES
cat("\n--- Task M4: Variable Inflation Factor (VIF) Check ---\n")
vif_values <- vif(m4_vif_model)
print(vif_values)

# 4. REVIEW FINAL MODEL (M3)
# Reload the best model from Task M3 to verify its final structure
load("final_mlr_model_m3.RData") 

print(summary(best_model_m3))


# 5. CONFIRMATION MESSAGE
# VIF check for dummy variables often returns high values for the entire factor,
# so we rely on the individual VIFs and the overall low initial correlation from D1.

if (max(vif_values) < 10) {
  print("SUCCESS: All VIF values are below the threshold of 10. Multicollinearity is not a concern for the individual predictors.")
} else {
  print("WARNING: One or more VIF values exceed 10. Review predictor selection before proceeding.")
}





# -----------------------------------------------------------
# TASK R1: DIAGNOSTIC PLOTS & ANALYSIS (Modified for 4 Separate Files)
# Output: 4 individual PNG files
# -----------------------------------------------------------

# 1. SETUP AND LOAD FINAL MODEL OBJECT
# Load required libraries
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
library(tidyverse)

# --- Ensure Final Model (M3) is available (Refit if necessary) ---
if (!exists("best_model_m3")) {
  cat("\nWarning: Model object 'best_model_m3' not found. Refitting the model from M3...\n")
  
  # Reload data and run M2/M3 preparation steps
  car_data <- read_csv("used_cars.csv")
  car_data <- car_data %>%
    select(-starts_with("..."), -starts_with("X")) %>%
    rename_all(~tolower(gsub(" ", "", .))) %>%
    rename_all(~gsub("[^a-zA-Z0-9_]", "", .)) %>%
    mutate(
      transmission = as.factor(transmission),
      fueltype = as.factor(fueltype),
      log_price = log(as.numeric(price)),
      log_mileage = log(as.numeric(mileage)),
      year = as.numeric(year),
      tax = as.numeric(tax),
      mpg = as.numeric(mpg),
      enginesize = as.numeric(enginesize)
    ) %>%
    filter(is.finite(log_price) & is.finite(log_mileage))
  
  # Define the final M3 model formula (Log-Log + Interaction)
  m3_formula <- log_price ~ year * transmission + log_mileage + tax + mpg + enginesize + fueltype
  best_model_m3 <- lm(m3_formula, data = car_data)
}

# 2. GENERATE AND SAVE DIAGNOSTIC PLOTS (4 Separate Files)

# Plot 1: Residuals vs. Fitted (Linearity & Homoscedasticity)
# Use a standard plot size (800x600 pixels)
png("Residuals_vs_Fitted.png", width = 800, height = 600, res = 100)
plot(best_model_m3, which = 1, main = "1. Residuals vs. Fitted (Linearity & Homoscedasticity)")
dev.off()

# Plot 2: Normal Q-Q (Normality of Errors)
png("Normal_QQ.png", width = 800, height = 600, res = 100)
plot(best_model_m3, which = 2, main = "2. Normal Q-Q (Normality of Errors)", caption = "")
dev.off()

# Plot 3: Scale-Location (Homoscedasticity)
png("Scale_Location.png", width = 800, height = 600, res = 100)
plot(best_model_m3, which = 3, main = "3. Scale-Location (Homoscedasticity)", caption = "")
dev.off()

# Plot 4: Residuals vs. Leverage (Influential Observations)
png("Residuals_vs_Leverage.png", width = 800, height = 600, res = 100)
plot(best_model_m3, which = 5, main = "4. Residuals vs. Leverage (Influential Observations)", caption = "")
dev.off()






## COMPARE MODEL PERFORMANCE (Multiple R-Squared and Adjusted R-squared)
finalcomparison <- data.frame(
  Model = c("M0: Initial (Price vs Mileage)", 
            "M1: Log(Mileage) Transformation", 
            "M2: Log(Price) and Log(Mileage)",
            "M3: M2 + Year * Transmission"),
  R_Squared = c(
    summary(m0_model)$r.squared,
    summary(m1_model)$r.squared,
    summary(m2_model)$r.squared,
    summary(m3_model)$r.squared
  ),
  Adj_R_Squared = c(
    summary(m0_model)$adj.r.squared,
    summary(m1_model)$adj.r.squared,
    summary(m2_model)$adj.r.squared,
    summary(m3_model)$adj.r.squared
  )
)

print(finalcomparison)

