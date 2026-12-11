# ====================================================================================
# AIRBNB MADRID - PREPROCESSING, PCA, LINEAR REGRESSION, CART, RANDOM FOREST & K-MEANS
# ====================================================================================

# 1. Import libraries
library(tidyverse)
library(jsonlite)
library(caret)
library(rpart)
library(rpart.plot)
library(ranger)
library(FactoMineR)

# 2. Import dataset
df_raw <- read.csv("data/AirBnbMadrid.csv", na.strings = c("NA", ""))

# 3. Remove columns with > 90% NAs
percentage_na <- colMeans(is.na(df_raw))
empty_cols <- names(percentage_na[percentage_na > 0.90])
df_clean <- df_raw %>% select(-all_of(empty_cols))

# 4. Feature Engineering: Count amenities from JSON
count_amenities <- function(x) {
  if (is.na(x) || x == "[]") return(0)
  return(length(fromJSON(x)))
}
df_clean <- df_clean %>% mutate(n_amenities = sapply(amenities, count_amenities, USE.NAMES = FALSE))

# 5. Remove IDs, URLs, free text, redundant columns, and price-leakage variables

# 5.1 IDs, URLs, free text and scraping metadata (no predictive meaning)
cols_text_id <- c("id", "host_id", "listing_url", "scrape_id", "last_scraped", "source",
                  "name", "description", "picture_url", "host_url",
                  "host_profile_id", "host_profile_url", "host_name",
                  "host_about", "host_picture_url", "host_location",
                  "calendar_last_scraped", "license")

# Correlations that justify removing redundant variables
review_cols <- c("review_scores_rating", "review_scores_accuracy", "review_scores_cleanliness",
                 "review_scores_checkin", "review_scores_communication",
                 "review_scores_location", "review_scores_value")
round(cor(df_clean[, review_cols], use = "complete.obs")[, "review_scores_rating"], 2)  # 0.60-0.87
round(cor(df_clean$host_listings_count, df_clean$calculated_host_listings_count,
          use = "complete.obs"), 2)     #0.87

# 5.2 Redundant variables: we keep one representative of each group
cols_redundant <- c(
  "review_scores_accuracy", "review_scores_cleanliness", "review_scores_checkin",
  "review_scores_communication", "review_scores_location", "review_scores_value",   # keep review_scores_rating (corr 0.60-0.87)
  "number_of_reviews_ltm", "number_of_reviews_l30d", "number_of_reviews_ly",        # keep number_of_reviews
  "calculated_host_listings_count", "calculated_host_listings_count_entire_homes",
  "calculated_host_listings_count_private_rooms", "calculated_host_listings_count_shared_rooms",  # keep host_listings_count (corr 0.87)
  "minimum_minimum_nights", "maximum_minimum_nights", "minimum_maximum_nights",
  "maximum_maximum_nights", "minimum_nights_avg_ntm", "maximum_nights_avg_ntm",    # keep minimum_nights / maximum_nights
  "hosts_time_as_user_years", "hosts_time_as_user_months", "hosts_time_as_host_months",  # keep hosts_time_as_host_years
  "neighbourhood_cleansed",   # 128 neighbourhoods -> keep the 21 districts
  "property_type",            # 60 categories -> keep room_type (4)
  "amenities",                # replaced by n_amenities
  "host_has_profile_pic",     # almost constant: 97.5% of hosts have a picture
  "host_verifications"        # constant: always "None"
)

# 5.3 Availability/occupancy: they depend on bookings, which depend on price (reverse causality)
cols_availability <- c("availability_30", "availability_60", "availability_90",
                       "availability_365", "availability_eoy", "estimated_occupancy_l365d")

# 5.4 Variables that contain the price itself (data leakage)
cols_with_price <- c("price_quote_checkin_date", "price_quote_checkout_date",
                     "price_quote_total_price", "price_quote_price_per_night",
                     "price_quote_raw", "estimated_revenue_l365d")

df_clean <- df_clean %>% select(-any_of(c(cols_text_id, cols_redundant, cols_availability, cols_with_price)))
names(df_clean) 

# 6. Clean target variable (price)

# Price is stored as text ("$1,250.00"); values are in EUR despite the "$" symbol
df_clean <- df_clean %>%
  mutate(price = parse_number(as.character(price)))

sum(is.na(df_clean$price))   # 4324 listings without price (18.7%)
# Missing prices are not random: 76% of them have no availability in the next year
# (inactive listings). The target cannot be imputed, so these rows are removed.
# Extreme outliers: prices up to 36,883 EUR/night. We keep prices <= 1000 EUR
# (99.1% of listings with price, approx. the 99th percentile); 164 listings removed.

# Price distribution BEFORE removing outliers (justifies the 1000 EUR cut)
quantile(df_clean$price, probs = c(0.01, 0.05, 0.50, 0.95, 0.99, 0.999), na.rm = TRUE)
max(df_clean$price, na.rm = TRUE)              # 36,883 EUR
mean(df_clean$price <= 1000, na.rm = TRUE)     # share of listings with price kept, approx. 0.991
sum(df_clean$price > 1000, na.rm = TRUE)       # 164 listings removed

df_clean <- df_clean %>%
  filter(!is.na(price), price <= 1000)

# Listings without price: share with no availability in the next year (inactive listings)
sum(is.na(df_raw$price))
mean(df_raw$availability_365[is.na(df_raw$price)] == 0)   # approx. 0.76

summary(df_clean$price)


# 7. Booleans "t"/"f" -> 0/1
cols_boolean <- c("host_is_superhost", "host_identity_verified", "has_availability")
df_clean <- df_clean %>%
  mutate(across(any_of(cols_boolean), ~ as.integer(. == "t")))

# 8. Parse bathrooms_text into numeric bathrooms & binary bath_shared
df_clean <- df_clean %>%
  mutate(
    bath_text = str_to_lower(bathrooms_text),
    bath_shared = as.integer(str_detect(bath_text, "shared")),
    bath_num = parse_number(bath_text),
    bath_num = case_when(
      is.na(bath_num) & str_detect(bath_text, "half") ~ 0.5,  # "Half-bath", "Shared half-bath"
      is.na(bath_num) & str_detect(bath_text, "no bathroom") ~ 0,    # "No bathroom"
      TRUE ~ bath_num
    )
  ) %>%
  select(-any_of(c("bathrooms_text", "bath_text", "bathrooms"))) %>%  # drop auxiliary and empty original column
  rename(bathrooms = bath_num)

# 9. Reviews: dates -> years since first review, plus binary flag
# The 2540 listings with 0 reviews have NA in first_review, review_scores_rating and
# reviews_per_month (structural NAs, treated in section 13). has_reviews lets the
# model distinguish them from listings with real values.

ref_date <- as.Date("2026-09-21")   # scraping date (last_scraped: 19-22 Sept 2026)

df_clean <- df_clean %>%
  mutate(
    has_reviews = as.integer(number_of_reviews > 0),   # 1 = at least one review
    first_review = as.Date(first_review),
    years_since_first_review = as.numeric(ref_date - first_review) / 365   # listing tenure in years
  ) %>%
  select(-first_review, -last_review)


# 10. Convert categorical variables to factors
df_clean$neighbourhood_group_cleansed <- as.factor(df_clean$neighbourhood_group_cleansed)
df_clean$room_type <- as.factor(df_clean$room_type)

# 11. Spatial Feature Engineering: Distance to Puerta del Sol (km)
sol_lat <- 40.4168
sol_lon <- -3.7038
df_clean <- df_clean %>%
  mutate(
    dlat = (latitude - sol_lat) * pi / 180,
    dlon = (longitude - sol_lon) * pi / 180,
    a = sin(dlat / 2)^2 + cos(sol_lat * pi / 180) * cos(latitude * pi / 180) * sin(dlon / 2)^2,
    dist_center_km = 2 * 6371 * asin(pmin(1, sqrt(a)))
  ) %>%
  select(-dlat, -dlon, -a)

# 11.1 Outliers in bedrooms and beds (justifies the caps applied in section 13)
sum(df_clean$bedrooms > 10, na.rm = TRUE)   # 8 listings (up to 50 bedrooms)
sum(df_clean$beds > 16, na.rm = TRUE)       # 20 listings (up to 167 beds)

# 12. Train/Test Split (80/20)
set.seed(123)
index <- createDataPartition(df_clean$price, p = 0.80, times = 1, list = FALSE)
train_data <- df_clean[index, ]
test_data  <- df_clean[-index, ]

# 13. Impute NAs using ONLY training medians (prevents data leakage)
# Two kinds of NA:
#  - Structural: the value does not exist (e.g. rating of a listing with 0 reviews)
#  - Missing data: the value exists but was not recorded (e.g. number of beds)
med_rating <- median(train_data$review_scores_rating, na.rm = TRUE)
med_min_nights <- median(train_data$minimum_nights, na.rm = TRUE)
med_max_nights <- median(train_data$maximum_nights, na.rm = TRUE)
med_bedrooms <- median(train_data$bedrooms, na.rm = TRUE)
med_beds <- median(train_data$beds, na.rm = TRUE)
med_bathrooms <- median(train_data$bathrooms, na.rm = TRUE)

clean_and_impute <- function(data) {
  data %>%
    mutate(
      bedrooms = pmin(bedrooms, 10),
      beds = pmin(beds, 16),
      review_scores_rating = if_else(is.na(review_scores_rating), med_rating, review_scores_rating),
      minimum_nights = if_else(is.na(minimum_nights), med_min_nights, minimum_nights),
      maximum_nights = if_else(is.na(maximum_nights), med_max_nights, maximum_nights),
      bedrooms = if_else(is.na(bedrooms), med_bedrooms, bedrooms),
      beds = if_else(is.na(beds), med_beds, beds),
      bathrooms = if_else(is.na(bathrooms), med_bathrooms, bathrooms),
      reviews_per_month = replace_na(reviews_per_month, 0),
      years_since_first_review = replace_na(years_since_first_review, 0),
      bath_shared = replace_na(bath_shared, 0L),
      has_availability = replace_na(has_availability, 1L),
      long_stay = as.integer(minimum_nights >= 30)
    )
}

train_data <- clean_and_impute(train_data)
test_data <- clean_and_impute(test_data)
# Check that no NA is left (both must be 0)
cat("NAs in train:", sum(is.na(train_data)), "| NAs in test:", sum(is.na(test_data)), "\n")

# 14. PCA (unsupervised) ----------------------------------------------------------

num_vars <- c("accommodates", "bedrooms", "beds", "bathrooms", "n_amenities",
              "minimum_nights", "maximum_nights", "number_of_reviews",
              "reviews_per_month", "review_scores_rating", "host_listings_count",
              "hosts_time_as_host_years", "years_since_first_review",
              "latitude", "longitude", "dist_center_km")
skewed_vars <- c("minimum_nights", "maximum_nights", "number_of_reviews",
                 "host_listings_count", "reviews_per_month")

pca_data <- train_data %>%
  select(all_of(num_vars)) %>%
  mutate(across(all_of(skewed_vars), log1p),
         log_price = log(train_data$price),
         room_type = train_data$room_type)

# Correlations between the variables
round(cor(pca_data[, num_vars]), 2)

idx_logprice <- which(names(pca_data) == "log_price")
idx_roomtype <- which(names(pca_data) == "room_type")

# Standardise the variables (different units)
pca1 <- PCA(pca_data, scale.unit = TRUE, ncp = 5,
            quanti.sup = idx_logprice, quali.sup = idx_roomtype, graph = FALSE)

# Inertia (variance) explained by each dimension
pca1$eig
barplot(pca1$eig[, 2], names.arg = 1:nrow(pca1$eig),
        xlab = "Dimension", ylab = "% of inertia", main = "PCA: inertia per dimension")

# Variables plot (correlation circle with arrows)
plot(pca1, choix = "var")

# Correlation of each variable with the dimensions
round(pca1$var$coord, 2)

# Description of each dimension (variables most related to it)
dimdesc(pca1, axes = 1:3)

# Individuals plot coloured by room type
plot(pca1, choix = "ind", habillage = idx_roomtype, label = "none")

# 15. Model 1: Multiple Linear Regression (OLS) ------------------------------------------------------

# price as a function of all other variables; factors are converted to dummies
# (base levels: Arganzuela for district, Entire home/apt for room type)
mod <- lm(price ~ ., data = train_data)
summary(mod)

# Adjusted R-squared: the model explains 41.4% of the variability of the nightly price (training data)
# Residual standard error: the typical prediction error is about 104 EUR per night
# F-statistic: 234.8, p-value < 2e-16 -> the model is much better than predicting with the mean

# Interpretation in report (keeping all the variables constant)

# 15.1 Residual diagnostics: check linear regression assumptions
par(mfrow = c(1, 2))
plot(mod, which = 1)   # Residuals vs Fitted: funnel shape -> heteroscedasticity
plot(mod, which = 2)   # Normal Q-Q: right tail above the line -> right-skewed residuals
par(mfrow = c(1, 1))

# Residuals vs Fitted:
#  - funnel shape: errors grow with the predicted price (heteroscedasticity)
#  - curved red line: the relationship is not fully linear
#  - some predictions are negative (down to -200 EUR), which is impossible for a price
# Normal Q-Q: S-shape with a heavy right tail (standardized residuals up to +8):
#  residuals are right-skewed and not normal, so p-values must be taken with caution
#  (with ~15,000 observations the tests remain approximately valid).
# These problems motivate the log(price) models (positive predictions, more symmetric
# errors) and the non-linear models (CART, Random Forest).


# 15.2 Linear regression by hand (matrix form) and hypothesis tests

# Matrices X, Y and estimation of coefficients

X_full <- model.matrix(mod)
validated_cols <- names(which(!is.na(coef(mod)))) # Eliminates columns that are redundant
X <- X_full[, validated_cols]
Y <- model.response(model.frame(mod)) # Same num of rows as X

N <- nrow(X) # Num of observations
p <- ncol(X) # Num of parameters (K variables + 1 intercept)
df <- N - p

# Estimations (betas)
b <- (solve(t(X) %*% X) %*% t(X)) %*% Y
b

# Predictions and residuals
Y_hat <- X %*% b
residuals <- Y - Y_hat

# RSS and TSS
RSS <- as.numeric(t(residuals) %*% residuals)
TSS <- var(Y) * (N - 1)

# R squared
R2 <- 1-RSS/TSS

# Error of the model
sigma_sq <- RSS/df
sigma <- sqrt(sigma_sq)
sigma # Residual standard error

# Error of the coefficients
cov <- as.numeric(sigma_sq)*(solve(t(X) %*% X))
sb <- sqrt(diag(cov))
sb # Standard error of each

# The matrix computation reproduces lm() (differences only due to numerical rounding)
all.equal(as.numeric(b), as.numeric(coef(mod)[validated_cols]), tolerance = 1e-6)   # TRUE
R2      # 0.4157 = Multiple R-squared in summary(mod)
sigma   # 104.3  = Residual standard error in summary(mod)

# 15.3 Individual t-tests
# Hypothesis test

t_values <- b / sb
alpha <- 0.05
t_crit <- qt(1 - alpha / 2, df = df)
significatives <- abs(t_values) > t_crit # if true -> reject H0 and so Bj !=0
t_table <- data.frame(beta = round(as.numeric(b), 3), se = round(sb, 3),
                      t = round(as.numeric(t_values), 2),
                      significatives = as.vector(significatives))

t_table

# Significant: accommodates, bedrooms, bathrooms, bath_shared (-), n_amenities, private and
#   shared room (-), dist_center_km (-), long_stay (-), minimum_nights (-), review_scores_rating,
#   number_of_reviews (-), reviews_per_month (-), has_reviews (-), has_availability (-),
#   host_listings_count, latitude.
# Not significant: beds (once accommodates and bedrooms are known), hotel room (few listings,
#   large standard error), host_is_superhost, host_identity_verified, hosts_time_as_host_years,
#   longitude, maximum_nights, years_since_first_review.
# Districts (compared with Arganzuela at the same distance from the centre): Salamanca, Barajas,
#   Centro, Retiro, Hortaleza and Villaverde are significantly more expensive; Usera, Puente de
#   Vallecas, Carabanchel and Latina cheaper. The other districts do not differ significantly.

# 15.4 Global F-test (complete model vs null model)
# H0: all betas (except the intercept) = 0 

# Contrast with F-statistic (complete vs null models)
mod_null <- lm(price ~ 1, data = train_data)
RSS_0 <- sum(resid(mod_null)^2)

F_global <- ((RSS_0 - RSS) / (p - 1)) / (RSS / df)
F_global
F_crit_global <- qf(0.95, df1 = p - 1, df2 = df)
F_global > F_crit_global  

# TRUE: Reject H0 -> so the complete model is better than the null one

# 15.5 Linear constraints: C %*% beta = gamma

# The num of bedrooms and num of beds influence on the price?
# H_0: beta bedrooms = 0 and beta beds = 0
# H_1: at least one of them is influential

idx_bedrooms <- which(colnames(X) == "bedrooms")
idx_beds <- which(colnames(X) == "beds")

C <- matrix(0, nrow = 2, ncol = p)
C[1, idx_bedrooms] <- 1
C[2, idx_beds] <- 1
gamma <- matrix(c(0, 0), nrow = 2, ncol = 1)

increase_RSS <- t(gamma - C %*% b) %*% solve(C %*% solve(t(X) %*% X) %*% t(C)) %*% (gamma - C %*% b)
F_restriction <- (as.numeric(increase_RSS) / nrow(C)) / (RSS / df)
F_restriction 
F_restriction > qf(0.95, df1 = nrow(C), df2 = df) 

# TRUE: reject H0. bedrooms and beds are jointly significant, but this is driven by bedrooms
# (individually significant). beds adds no information once accommodates and bedrooms are known.

# 15.6 Complete vs reduced model (F-test for nested models)
# Test, we remove the 5 variables with |t| < 1 in the complete model:
# longitude, host_is_superhost, host_identity_verified, hosts_time_as_host_years, beds
reduced_model <- lm(price ~ . - longitude - host_is_superhost - host_identity_verified
                    - hosts_time_as_host_years - beds, data = train_data)

RSS_complete <- RSS
RSS_reduced <- sum(resid(reduced_model)^2)
q <- 5   # number of removed variables

F_model <- ((RSS_reduced - RSS_complete) / q) / (RSS_complete / df)
F_model    # 0.399
F_critic <- qf(0.95, df1 = q, df2 = df)
F_critic   # 2.215
anova(reduced_model, mod)   # same F, plus p-value
# F_model < F_critic (p-value approx. 0.85 in anova) -> we accept H0: the 5 removed variables
# do not add significant information. The reduced model is as good as the complete one and
# simpler, so it is preferred for interpretation.


# 16. Model 2: CART (Regression Tree) -------------------------------------------------------------

# Grow a large tree (cp = 0: no complexity penalty). minbucket = 10 avoids leaves
# with 1-2 listings, which would make no sense with ~15,000 observations.
# rpart runs 10-fold cross-validation internally (xerror), so a seed is set.

set.seed(123)
max_tree <- rpart(
  price ~ ., 
  data = train_data, 
  method = "anova",
  control = rpart.control(minsplit = 20, minbucket = 10, cp = 0)
)

# 16.1 Choose the tree size with cross-validation
cp_table <- as.data.frame(max_tree$cptable)

nrow(cp_table)          # number of candidate subtrees
plotcp(max_tree)        # CV error vs tree size: decreases, then flattens/increases (overfitting)
# The CV error drops quickly to a minimum (~0.56, i.e. CV R-squared ~0.43) and then slowly
# increases for larger trees (overfitting).

# Tree with minimum cross-validation
min_idx <- which.min(cp_table$xerror)
best_cp_min <- cp_table$CP[min_idx]

# 1-SE rule: smallest tree whose xerror is within 1 standard error of the minimum
threshold_1se <- cp_table$xerror[min_idx] + cp_table$xstd[min_idx]
best_idx_1se <- which(cp_table$xerror <= threshold_1se)[1]
best_cp_1se <- cp_table$CP[best_idx_1se]

cp_table[c(best_idx_1se, min_idx), ]   # size (nsplit) and errors of the two selected trees
# 1-SE tree:       30 splits (31 leaves), xerror 0.583 (CV R-squared ~0.42)
# Min-xerror tree: 59 splits (60 leaves), xerror 0.566 (CV R-squared ~0.43)
# The 1-SE tree is half the size with almost the same CV error, so it is simpler and
# more interpretable. The gap between training error (rel error) and CV error grows
# with tree size, a sign of overfitting.

# 16.2 Prune the large tree
tree_1se <- prune(max_tree, cp = best_cp_1se)
tree_min <- prune(max_tree, cp = best_cp_min)

# 16.3 Interpretation

# Plot only the top of the tree (the full 1-SE tree may be too large to read)
rpart.plot(prune(max_tree, cp = cp_table$CP[cp_table$nsplit == min(cp_table$nsplit[cp_table$nsplit >= 6])]),
           type = 2, extra = 101, roundint = FALSE,
           main = "Top splits of the regression tree")
# Variable importance (total reduction of error attributed to each variable)
head(round(tree_1se$variable.importance / sum(tree_1se$variable.importance) * 100, 1), 10)

# Size variables dominate (accommodates 29.6%, beds 12.7%, bedrooms 11.5%, bathrooms 7.3%),
# followed by location (district 5.4%, distance 3.9%) and rental type (minimum_nights, long_stay).
# Note: rpart importance also counts surrogate splits, so variables correlated with
# accommodates (e.g. beds) get credit even if they are rarely used as the main split.
# This is why beds looks important here but is not significant in the linear regression.




# 17. Model 3: Random Forest ------------------------------------------------------------------

# Average of many CART trees.
# Each tree leaves out ~37% of the listings (out-of-bag, OOB), so
# the OOB error works as a built-in cross-validation: we use it to tune mtry
# without using the test set.

# 17.1 Tune mtry with OOB error (default for regression: number of variables/3)

mtry_grid <- c(2, 4, 6, 8, 12, 16)
oob_results <- data.frame(mtry = mtry_grid, oob_rmse = NA)

for (i in seq_along(mtry_grid)) {
  rf_tmp <- ranger(price ~ ., data = train_data, num.trees = 300,
                   mtry = mtry_grid[i], seed = 123)
  oob_results$oob_rmse[i] <- sqrt(rf_tmp$prediction.error)   # prediction.error = OOB MSE
}
oob_results
plot(oob_results$mtry, oob_results$oob_rmse, type = "b",
     xlab = "mtry", ylab = "OOB RMSE (EUR)", main = "Random Forest: tuning mtry")
best_mtry <- oob_results$mtry[which.min(oob_results$oob_rmse)]
best_mtry

# OOB RMSE: 89.6 (mtry=2), 87.5 (4), 87.5 (6), 87.7 (8, default), 87.9 (12), 88.2 (16).
# mtry = 4 gives the lowest OOB error. mtry = 2 is clearly worse (too few candidate
# variables per split); from 4 to 16 the error increases slowly (trees become more similar).
# Differences are small (< 1 EUR between 4 and 16): the forest is robust to mtry except
# for very low values.

# 17.2 Check OOB error convergence across number of trees (justifies num.trees = 300)
ntree_size <- c(25, 50, 100, 200, 300, 500)
ntree_results <- data.frame(num_trees = ntree_size, oob_rmse = NA)

for (i in seq_along(ntree_size)) {
  rf_nt <- ranger(price ~ ., data = train_data, num.trees = ntree_size[i],
                  mtry = best_mtry, seed = 123)
  ntree_results$oob_rmse[i] <- sqrt(rf_nt$prediction.error)
}
ntree_results
plot(ntree_results$num_trees, ntree_results$oob_rmse, type = "b",
     xlab = "Number of trees (num.trees)", ylab = "OOB RMSE (EUR)",
     main = "Random Forest: OOB error convergence by number of trees")

# OOB RMSE across num.trees: 92.57 (25), 89.52 (50), 88.37 (100), 87.75 (200), 87.46 (300), 87.34 (500).
# The error drops sharply up to 100 trees and stabilizes from 200-300 trees forward (improving by only 
# 0.12 EUR between 300 and 500), so we will use num.trees = 300.



# 17.3 Final forest with the selected mtry
rf_model <- ranger(price ~ ., data = train_data, num.trees = 300, mtry = best_mtry,
                   importance = "permutation", seed = 123)
rf_model   # OOB prediction error (MSE) and OOB R-squared

# OOB MSE = 7650 (OOB RMSE = 87.5 EUR); OOB R-squared = 0.588
# (linear regression: R2 0.414 on train; CART: CV R2 ~0.43)

# 17.4 Variable importance (permutation: increase of the OOB error when the
# variable's values are randomly shuffled; the larger, the more important)
imp <- sort(importance(rf_model), decreasing = TRUE)[1:10]
par(mar = c(4, 14, 2, 1))   # wider left margin for variable names
barplot(rev(imp), horiz = TRUE, las = 1, xlab = "Increase in OOB MSE",
        main = "Top 10 variables - Random Forest (permutation importance)")
# Most important: dist_center_km, accommodates, minimum_nights, reviews_per_month,
# bedrooms, room_type, latitude, longitude. Size, location and rental type matter most,
# as in the other models. Latitude and longitude are important here but not in the linear
# model: the forest combines them to capture local price zones that a linear function
# cannot represent.
par(mar = c(5, 4, 4, 2))    # restore default margins




# 18. Out-of-sample evaluation on the test set ----------------------------------------------

# The test set is only used to evaluate the models (sections 18, 19 and 21); it is never used to train or tune any model
# RMSE: typical error in EUR, penalises large errors (comparable with the residual standard error)
# MAE: average absolute error in EUR, more robust to expensive listings
# R2: share of the price variability in the test set explained by the model
# MedAPE: median absolute percentage error (relative error: failing by 100 EUR is not the
#         same for a 50 EUR room as for a 600 EUR flat)

eval_metrics <- function(actual, predicted) {
  rmse <- sqrt(mean((actual - predicted)^2))
  mae <- mean(abs(actual - predicted))
  r2 <- 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
  medape <- median(abs(actual - predicted) / actual) * 100
  return(c(RMSE = round(rmse, 2), MAE = round(mae, 2), R2 = round(r2, 4), MedAPE = round(medape, 1)))
}

# Predictions on the test set
pred_lm <- predict(mod, newdata = test_data)
pred_lm_red <- predict(reduced_model, newdata = test_data)
pred_cart_1se <- predict(tree_1se, newdata = test_data)
pred_cart_min <- predict(tree_min, newdata = test_data)
pred_rf <- predict(rf_model, data = test_data)$predictions  

comparison_table <- rbind(
  Linear_Regression = eval_metrics(test_data$price, pred_lm),
  Linear_Regression_reduced = eval_metrics(test_data$price, pred_lm_red),
  CART_1SE = eval_metrics(test_data$price, pred_cart_1se),
  CART_Min_Xerror = eval_metrics(test_data$price, pred_cart_min),
  Random_Forest = eval_metrics(test_data$price, pred_rf)
)

print("Out-of-sample performance comparison (test set):")
print(comparison_table)


# 19. LOG-TRANSFORMED MODELS: log(price) ~ . ------------------------------------------------

# The price is very skewed. In the linear model the errors were bigger for expensive listings, and some predictions were negative.

# 19.1 Log-Linear Regression
mod_log <- lm(log(price) ~ ., data = train_data)
summary(mod_log)

# Effect of each variable on the price in %: (exp(beta) - 1) * 100
coef_log <- summary(mod_log)$coefficients
effects_log <- data.frame(
  effect_pct  = round((exp(coef_log[, "Estimate"]) - 1) * 100, 1),
  significant = coef_log[, "Pr(>|t|)"] < 0.05)
effects_log[order(-abs(effects_log$effect_pct)), ]

par(mfrow = c(1, 2))
plot(mod_log, which = 1)   # Residuals vs Fitted
plot(mod_log, which = 2)   # Normal Q-Q
par(mfrow = c(1, 1))
# Compared with the model in EUR no funnel shape (similar error for cheap and
# expensive listings), the red line is flat, and there are no negative predictions.
# The Q-Q plot is much closer to the line; it is true that there are tails in both sides
# but less than before.
# The log model fits the assumptions much better.
# Note: its R2 (0.586) is for log(price), so it can not be compared with the R2 in EUR (0.414).

# 19.2 Log-CART (grow max tree on log(price) and prune via 10-fold CV)
set.seed(123)
max_tree_log <- rpart(
  log(price) ~ .,
  data = train_data,
  method = "anova",
  control = rpart.control(minsplit = 20, minbucket = 10, cp = 0)
)

cp_table_log <- as.data.frame(max_tree_log$cptable)

min_idx_log <- which.min(cp_table_log$xerror)
best_cp_min_l <- cp_table_log$CP[min_idx_log]

thresh_1se_l <- cp_table_log$xerror[min_idx_log] + cp_table_log$xstd[min_idx_log]
best_idx_1se_l <- which(cp_table_log$xerror <= thresh_1se_l)[1]
best_cp_1se_l <- cp_table_log$CP[best_idx_1se_l]

cp_table_log[c(best_idx_1se_l, min_idx_log), ]   # size of the two selected trees

tree_1se_log <- prune(max_tree_log, cp = best_cp_1se_l)
tree_min_log <- prune(max_tree_log, cp = best_cp_min_l)

# 19.3 Log-Random Forest
train_log <- train_data %>% mutate(log_price = log(price)) %>% select(-price)
rf_log <- ranger(log_price ~ ., data = train_log, num.trees = 300,
                 mtry = best_mtry, seed = 123)
rf_log   # OOB error and R-squared (in log scale)


# 19.4 From log to EUR. If we only use exp(), the predictions are too low.
# So we multiply them by a correction number. We calculate this
# number with the train data. For the RF we use the OOB predictions.

# Correction
smear_lm <- mean(exp(residuals(mod_log)))
smear_cart_1se <- mean(exp(log(train_data$price) - predict(tree_1se_log, newdata = train_data)))
smear_cart_min <- mean(exp(log(train_data$price) - predict(tree_min_log, newdata = train_data)))
smear_rf <- mean(exp(train_log$log_price - rf_log$predictions))

round(c(LM = smear_lm, CART_1SE = smear_cart_1se, CART_min = smear_cart_min, RF = smear_rf), 3)

pred_lm_log_raw <- exp(predict(mod_log, newdata = test_data))   # without correction
pred_lm_log <- pred_lm_log_raw * smear_lm
pred_cart_1se_log <- exp(predict(tree_1se_log, newdata = test_data)) * smear_cart_1se
pred_cart_min_log <- exp(predict(tree_min_log, newdata = test_data)) * smear_cart_min
pred_rf_log <- exp(predict(rf_log, data = test_data)$predictions) * smear_rf

# 19.5 Out-of-sample comparison (log models evaluated in EUR)
comparison_table_log <- rbind(
  Log_Linear_no_smearing = eval_metrics(test_data$price, pred_lm_log_raw),
  Log_Linear_Regression  = eval_metrics(test_data$price, pred_lm_log),
  Log_CART_1SE           = eval_metrics(test_data$price, pred_cart_1se_log),
  Log_CART_Min_Xerror    = eval_metrics(test_data$price, pred_cart_min_log),
  Log_Random_Forest      = eval_metrics(test_data$price, pred_rf_log)
)

# Final table: all models on the test set
final_table <- rbind(comparison_table, comparison_table_log)
print(final_table)



# 20. KMEANS --------------------------------------------------------------------------

km_cols <- c("accommodates", "bedrooms", "beds", "bathrooms",
             "n_amenities", "dist_center_km", "minimum_nights",
             "number_of_reviews", "reviews_per_month", "host_listings_count")

km_train_x <- scale(train_data[, km_cols])
km_test_x  <- scale(test_data[, km_cols],
                    center = attr(km_train_x, "scaled:center"),
                    scale  = attr(km_train_x, "scaled:scale"))

# nstart = 25 repeats k-means 25 times with different random starts and keeps
# the best solution (lowest within-cluster sum of squares)
set.seed(123)

# Elbow plot
wss <- sapply(1:10, function(k) kmeans(km_train_x, centers = k, nstart = 25)$tot.withinss)
plot(1:10, wss, type = "b", xlab = "Number of clusters (k)", ylab = "Total WSS",
     main = "Elbow method")

km_airbnb <- kmeans(km_train_x, centers = 5, nstart = 25)
#km_airbnb
km_airbnb$size      # number of listings in each cluster
km_airbnb$centers   # cluster centres (scaled variables)

# TSS = WSS + BSS
# - within-cluster variation (we want this small -> homogeneous groups)
# - between-cluster variation (we want this large -> distinct groups)
km_airbnb$withinss
km_airbnb$tot.withinss
km_airbnb$betweenss
km_airbnb$totss

# Profile of each cluster
train_data %>%
  mutate(cluster = km_airbnb$cluster) %>%
  group_by(cluster) %>%
  summarise(n = n(),
            pct = round(n() / nrow(train_data) * 100, 1),
            median_price = median(price),
            mean_guests = round(mean(accommodates), 1),
            mean_dist_km = round(mean(dist_center_km), 1),
            pct_private = round(mean(room_type == "Private room") * 100, 1))

# Assign test observations to nearest cluster center
nearest_center <- function(newdata_mat, centers_mat) {
  apply(newdata_mat, 1, function(x) {
    which.min(colSums((t(centers_mat) - x)^2))
  })
}
test_clusters <- nearest_center(km_test_x, km_airbnb$centers)
table(test_clusters)


# 21. RANDOM FOREST ERROR BY K-MEANS SEGMENT (TEST SET)  -------------------------------------------------------

# Is the best model equally accurate for all types of listings?
# Each test listing has its k-means group (assigned to the closest centre) and its
# Random Forest prediction, so we compute the error separately for each group.

segment_names <- c("1" = "Long stays, professional hosts",   # same order as in the report
                   "2" = "Large homes",
                   "3" = "Far from the centre",
                   "4" = "Small central listings",
                   "5" = "Very active listings")

error_by_segment <- test_data %>%
  mutate(cluster  = test_clusters,          # k-means group of each test listing
         pred_rf  = pred_rf,               # Random Forest in euros (section 18)
         pred_rfl = pred_rf_log) %>%       # Log Random Forest (section 19)
  group_by(cluster) %>%
  summarise(n             = n(),
            median_price  = median(price),
            RMSE_RF       = round(sqrt(mean((price - pred_rf)^2)), 1),
            MedAPE_RF     = round(median(abs(price - pred_rf) / price) * 100, 1),
            MedAPE_LogRF  = round(median(abs(price - pred_rfl) / price) * 100, 1)) %>%
  mutate(segment = segment_names[as.character(cluster)]) %>%
  arrange(MedAPE_LogRF)

error_by_segment

