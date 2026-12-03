
#-------------AIRBNB MADRID--------------

#Import libraries
#install.packages("tidyverse")
#install.packages("jsonlite")
#install.packages("caret)
library(tidyverse)
library(jsonlite)
library(caret)

#Import dataset
df_raw <- read.csv("data/AirBnbMadrid.csv")

#Cleaning

#1. Removing columns with NAs
percentage_na <- colMeans(is.na(df_raw))
empty_cols <- names(percentage_na[percentage_na > 0.90]) 
#columns in which the percentage of empty values is > 90%, we eliminate them

df_clean <- df_raw %>% select(-all_of(empty_cols))

ncol(df_raw)
ncol(df_clean)

# 2. Remove not necessary columns.

#Columns of ids, urls and text that are not useful for predicting
cols_text_id <- c("id", "host_id", "listing_url", "scrape_id", "last_scraped", "source",
                  "name", "description", "picture_url", "host_url",
                  "host_profile_id", "host_profile_url", "host_name",
                  "host_about", "host_picture_url", "host_location",
                  "calendar_last_scraped", "license",
                  "host_thumbnail_url", "neighborhood_overview", "host_since",
                  "neighbourhood", "host_neighbourhood")

#Property type. There are lots of categories, so it's useless. We can have similar information with room_type.

#Reviews. There are lots of variables related to this, some of which are not necessary, we will only keep the most important ones. Number of reviews,
#review_scores_rating (this is the one that groups other ones) and reviews_per_month.

#Host listing count. We will keep only the general one, and remove the ones that are specific for each listing type.

#Minimum maximum nights. We will only keep the ones that are useful. The minimum and maximum nigths needed to make a booking.

#Amenities. The values for this columns are lists with all the amenities, which are too long. We will only keep the number of amenities.

#Availability. There are some columns showing the available days for the next 30, 60, 90, 365 days and untill the end of the year. We only will keep one.
#The estimated occupancy is an estimation, not extracted data.

#Neighbourhood. We will only keep grouped one, as there are less categories, that can be more useful. 

#Hosts time as host/user. There are 2 redundant variables related to this ones, as it's in years and months. We will use the one related to host.

#Profile pic. We will remove this variable, as it doesn't give us interesting information. Having a profile pic doesn't give necessarily confidence
#as it can be a landscape, a fake picture... There are other variables that give more information that can give us confidence.

#Host verifications has all the values as "None".

table(df_clean$host_verifications)

func <- function(x) {
  if (is.na(x) || x == "" || x == "[]") {
    return(0)
  } else {
    return(length(fromJSON(x)))
  }
}

df_clean <- df_clean %>% mutate(n_amenities = sapply(df_clean$amenities, func, USE.NAMES = F))
useless_cols <- c("property_type", "number_of_reviews_ltm", "number_of_reviews_l30d", "number_of_reviews_ly", "review_scores_accuracy",
                  "review_scores_cleanliness", "review_scores_checkin", "review_scores_communication", "review_scores_location", "review_scores_value",
                  "calculated_host_listings_count", "calculated_host_listings_count_entire_homes", "calculated_host_listings_count_private_rooms",
                  "calculated_host_listings_count_shared_rooms", "minimum_minimum_nights", "maximum_minimum_nights", "minimum_maximum_nights",
                  "maximum_maximum_nights", "minimum_nights_avg_ntm", "maximum_nights_avg_ntm", "amenities", "availability_30", "availability_60",
                  "availability_90", "availability_365", "availability_eoy", "neighbourhood_cleansed", "hosts_time_as_user_months", "hosts_time_as_host_months",
                  "hosts_time_as_user_years", "estimated_occupancy_l365d", "host_has_profile_pic", "host_verifications")

#Columns with price, we will only keep the price per night. If we want to predict this, we cannot use these cols that already contain price (it would be cheating)

cols_with_price <- c("price_quote_checkin_date", "price_quote_checkout_date",
                  "price_quote_total_price", "price_quote_price_per_night",
                  "price_quote_raw", "estimated_revenue_l365d")

cols_to_remove <- c(cols_text_id, useless_cols, cols_with_price)


df_clean <- df_clean %>% select(-any_of(cols_to_remove))

ncol(df_clean)

# Convert price into numeric
df_clean <- df_clean %>%
  mutate(price = parse_number(as.character(price)))

summary(df_clean$price)

#Eliminate prices with NAs
df_clean <- df_clean %>% filter(!is.na(price))

summary(df_clean$price)

#Outliers
#We have set an upper limit to avoid distortions. We only keep prices below 1000 per night, so we remove 164 observations.
sum(df_clean$price > 1000)
df_clean <- df_clean %>% filter(price <= 1000)
summary(df_clean$price)


#3. Booleans "t"/"f" -> 0/1
cols_boolean <- c("host_is_superhost","host_identity_verified", "has_availability")

df_clean <- df_clean %>%
  mutate(across(any_of(cols_boolean), ~ as.integer(. == "t")))


#4. Bathrooms ("1 bath", "1.5 baths"...)
df_clean <- df_clean %>%
  mutate(
    bath_text = str_to_lower(bathrooms_text),
    bath_shared = as.integer(str_detect(bath_text, "shared")),
    bath_num = parse_number(bath_text),
    bath_num = if_else(is.na(bath_num) & str_detect(bath_text, "half"),
                       0.5, bath_num)
  ) %>%
  select(-any_of(c("bathrooms_text", "bath_text", "bathrooms"))) %>%
  rename(bathrooms = bath_num)

summary(df_clean$bathrooms)

#5. Bedrooms
table(df_clean$bedrooms) 
table(df_clean$beds) 

# 9.96% of the airbnbs have 0-10 bedrooms, and only 8 listings exceed 10 (up to 50).
bedrooms0_10 <- mean(df_clean$bedrooms <= 10, na.rm = TRUE)
bedrooms0_10

#99.89% of the airbnbs have 1-16 beds, and 20 listings exceed 16
beds1_16 <- mean(df_clean$beds <= 16, na.rm = TRUE)
beds1_16

#6. Reviews (convert NA to 'without review')
df_clean <- df_clean %>%
  mutate(
    has_reviews = as.integer(number_of_reviews > 0), #more than 1 review -> 1; no reviews -> 0
    first_review = as.Date(first_review), #convert to Date
    last_review  = as.Date(last_review),
    years_since_first_review = as.numeric(as.Date("2026-09-21") - first_review) / 365 #calculates how many years have passed since the first review
  ) %>%
  select(-first_review, -last_review)

#7. Convert strings into factor
df_clean$neighbourhood_group_cleansed <- as.factor(df_clean$neighbourhood_group_cleansed)
df_clean$room_type <- as.factor(df_clean$room_type)

# 8. Spatial Feature Engineering: Distance to Madrid city center (Puerta del Sol)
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

#TRAIN/TEST SPLITTING
set.seed(123)
index <- createDataPartition(df_clean$price, p = 0.80, times = 1, list = FALSE)

train_data <- df_clean[index, ]
test_data <- df_clean[-index, ]

# Calculate medians only in train data to evit data leakage
med_rating     <- median(train_data$review_scores_rating, na.rm = TRUE)
med_min_nights <- median(train_data$minimum_nights, na.rm = TRUE)
med_max_nights <- median(train_data$maximum_nights, na.rm = TRUE)
med_bedrooms   <- median(train_data$bedrooms, na.rm = TRUE)
med_beds       <- median(train_data$beds, na.rm = TRUE)
med_bathrooms  <- median(train_data$bathrooms, na.rm = TRUE)

# Basic function to remove outilieres and imputation of NAs
clean_and_impute <- function(data) {
  data %>%
    mutate(
      # Cap extreme outliers
      bedrooms                 = pmin(bedrooms, 10),
      beds                     = pmin(beds, 16),
      # Impute with training medians
      review_scores_rating     = if_else(is.na(review_scores_rating), med_rating, review_scores_rating),
      minimum_nights           = if_else(is.na(minimum_nights), med_min_nights, minimum_nights),
      maximum_nights           = if_else(is.na(maximum_nights), med_max_nights, maximum_nights),
      bedrooms                 = if_else(is.na(bedrooms), med_bedrooms, bedrooms),
      beds                     = if_else(is.na(beds), med_beds, beds),
      bathrooms                = if_else(is.na(bathrooms), med_bathrooms, bathrooms),
      # Structural NAs (listings with 0 reviews or missing flags)
      reviews_per_month        = replace_na(reviews_per_month, 0),
      years_since_first_review = replace_na(years_since_first_review, 0),
      bath_shared              = replace_na(bath_shared, 0L),
      has_availability         = replace_na(has_availability, 1L)
    )
}

train_data <- clean_and_impute(train_data)
test_data  <- clean_and_impute(test_data)

# Verificación final de que no queda ni un solo NA (ambos deben dar 0)
sum(is.na(train_data))
sum(is.na(test_data))

#LINEAR REGRESSION

mod <- lm(price ~ ., data = train_data)
summary(mod)

# Adjusted R-squared: the model explains 39.7% of variability for price
# Residual standard error: the predictions deviate 106 euros from the real price
# F-statistic and p-value: the model is very significant (much better than predicting only with the mean)


# We can see the beta estimates for each variable and their corresponding p-values. Variables with very low p-values are statistically significant,
# so we can reject the null hypothesis that beta = 0. Adding one extra guest(accommodates), keeping other variables constant, increases the price 
# by €22.81, while being located in "Centro" increases the price by €38.59 compared to "Arganzuela", the base modality.


# Matrices X, Y and estimation of coefficients
X <- model.matrix(price ~ ., data = train_data)
Y <- train_data$price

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

# Hypothesis test
t_values <- b / sb
alpha <- 0.05
t_crit <- qt(1 - alpha / 2, df = df)
significatives <- abs(t_values) > t_crit # if true -> reject H0 and so Bj !=0
# For example, having more accommodates, bedrooms, private bathrooms and number of amenities if significant. The higher is the price per night, but for example having a bathroom shared, the price reduces
# The number of beds is not significant once it is established the num of accommodates and bedrooms
# Getting a private room or shared room is significant in the price, but a hotel room not (maybe because there are less observations in the dataset and  so the standard error is high)

# The mayority of neighbourhoods comparing with the base (Arganzuela) are significant. Centro, Salamanca, Chamberí y Retiro are more expensive and Carabanchel, Usera, Puente de Vallecas, Villaverde, Vicálvaro, Latina cheaper.
# Chamartín, Tetuán, Hortaleza o Barajas are not as significant, because their price not differ a lot from Arganzuela

# Latitude and longitude (coordinates of the airbnbs) not significant because it is already in the info of the neighbourhood
# host_is_superhost and host_identity_verified are not significant, because with the review_scores_rating it is sufficient for the price


# Contrast with F-statistic (complete vs null models)
mod_nulo <- lm(price ~ 1, data = train_data)
RSS_0 <- sum(resid(mod_nulo)^2)

F_global <- ((RSS_0 - RSS) / (p - 1)) / (RSS / df)
F_global
# Reject H0 -> so the complete model is better than the null one


# Constraints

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
# Reject H0, so clearly the num of bedrooms and beds are really significant for the price of an airbnb. If they were eliminated, the RSS would much higher
# In the t-test, bed alone was not significant, however considering beds with bedrooms, both of them, they are very significant


# Test
reduced_model <- lm(price~. - latitude - longitude - host_is_superhost - host_identity_verified, data= train_data) # we eliminate this variables because 
# Longitude and latitude give the location, but we already have the neighbourhood_group which gives the district which gives the longitude and latitude info.
# And we eliminate the  host_is_superhost and host_identity_verified variables as we have the review_scores_rating which gives the information about if the host and the apartment are good.

RSS_complete <- sum((mod$res)^2)
RSS_reduced <- sum((reduced_model$res)^2)
q <- 4 # 4 is the number of eliminated variables

F_model <- ((RSS_reduced - RSS_complete)/q)/(RSS_complete/df)
F_model # 1.098063
F_critic <- qf(0.95, df1=q, df2=df)
F_critic # 2.37253
# As F_critic is  higher than the F_model we acept H0, this means that we can keep the reduced model, as those 4 variables don't give any significative information.













# ==============================================================================
# AIRBNB MADRID - COMPLETE PREPROCESSING, LINEAR REGRESSION & CART
# ==============================================================================

# 1. Import libraries
library(tidyverse)
library(jsonlite)
library(caret)
library(rpart)
library(rpart.plot)

# 2. Import dataset
df_raw <- read.csv("data/AirBnbMadrid.csv")

# 3. Remove columns with > 90% NAs
percentage_na <- colMeans(is.na(df_raw))
empty_cols <- names(percentage_na[percentage_na > 0.90])
df_clean <- df_raw %>% select(-all_of(empty_cols))

# 4. Feature Engineering: Count amenities from JSON
func <- function(x) {
  if (is.na(x) || x == "" || x == "[]") return(0)
  return(length(fromJSON(x)))
}
df_clean <- df_clean %>% mutate(n_amenities = sapply(df_clean$amenities, func, USE.NAMES = FALSE))

# 5. Remove IDs, URLs, free text, redundant columns, and price-leakage variables
cols_text_id <- c("id", "host_id", "listing_url", "scrape_id", "last_scraped", "source",
                  "name", "description", "picture_url", "host_url",
                  "host_profile_id", "host_profile_url", "host_name",
                  "host_about", "host_picture_url", "host_location",
                  "calendar_last_scraped", "license",
                  "host_thumbnail_url", "neighborhood_overview", "host_since",
                  "neighbourhood", "host_neighbourhood")

useless_cols <- c("property_type", "number_of_reviews_ltm", "number_of_reviews_l30d", "number_of_reviews_ly",
                  "review_scores_accuracy", "review_scores_cleanliness", "review_scores_checkin",
                  "review_scores_communication", "review_scores_location", "review_scores_value",
                  "calculated_host_listings_count", "calculated_host_listings_count_entire_homes",
                  "calculated_host_listings_count_private_rooms", "calculated_host_listings_count_shared_rooms",
                  "minimum_minimum_nights", "maximum_minimum_nights", "minimum_maximum_nights",
                  "maximum_maximum_nights", "minimum_nights_avg_ntm", "maximum_nights_avg_ntm",
                  "amenities", "availability_30", "availability_60", "availability_90",
                  "availability_365", "availability_eoy", "neighbourhood_cleansed",
                  "hosts_time_as_user_months", "hosts_time_as_host_months", "hosts_time_as_user_years",
                  "estimated_occupancy_l365d", "host_has_profile_pic", "host_verifications")

cols_with_price <- c("price_quote_checkin_date", "price_quote_checkout_date",
                     "price_quote_total_price", "price_quote_price_per_night",
                     "price_quote_raw", "estimated_revenue_l365d")

df_clean <- df_clean %>% select(-any_of(c(cols_text_id, useless_cols, cols_with_price)))

# 6. Clean target variable (price) & filter extreme outliers (> 1000 EUR)
df_clean <- df_clean %>%
  mutate(price = parse_number(as.character(price))) %>%
  filter(!is.na(price), price <= 1000)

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
    bath_num = if_else(is.na(bath_num) & str_detect(bath_text, "half"), 0.5, bath_num)
  ) %>%
  select(-any_of(c("bathrooms_text", "bath_text", "bathrooms"))) %>%
  rename(bathrooms = bath_num)

# 9. Reviews dates -> tenure since first review & binary flag
df_clean <- df_clean %>%
  mutate(
    has_reviews = as.integer(number_of_reviews > 0),
    first_review = as.Date(first_review),
    last_review  = as.Date(last_review),
    years_since_first_review = as.numeric(as.Date("2026-09-21") - first_review) / 365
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

# 12. Train/Test Split (80/20)
set.seed(123)
index <- createDataPartition(df_clean$price, p = 0.80, times = 1, list = FALSE)
train_data <- df_clean[index, ]
test_data  <- df_clean[-index, ]

# 13. Impute NAs using ONLY training medians (prevents data leakage)
med_rating     <- median(train_data$review_scores_rating, na.rm = TRUE)
med_min_nights <- median(train_data$minimum_nights, na.rm = TRUE)
med_max_nights <- median(train_data$maximum_nights, na.rm = TRUE)
med_bedrooms   <- median(train_data$bedrooms, na.rm = TRUE)
med_beds       <- median(train_data$beds, na.rm = TRUE)
med_bathrooms  <- median(train_data$bathrooms, na.rm = TRUE)

clean_and_impute <- function(data) {
  data %>%
    mutate(
      bedrooms                 = pmin(bedrooms, 10),
      beds                     = pmin(beds, 16),
      review_scores_rating     = if_else(is.na(review_scores_rating), med_rating, review_scores_rating),
      minimum_nights           = if_else(is.na(minimum_nights), med_min_nights, minimum_nights),
      maximum_nights           = if_else(is.na(maximum_nights), med_max_nights, maximum_nights),
      bedrooms                 = if_else(is.na(bedrooms), med_bedrooms, bedrooms),
      beds                     = if_else(is.na(beds), med_beds, beds),
      bathrooms                = if_else(is.na(bathrooms), med_bathrooms, bathrooms),
      reviews_per_month        = replace_na(reviews_per_month, 0),
      years_since_first_review = replace_na(years_since_first_review, 0),
      bath_shared              = replace_na(bath_shared, 0L),
      has_availability         = replace_na(has_availability, 1L)
    )
}

train_data <- clean_and_impute(train_data)
test_data  <- clean_and_impute(test_data)

# 14. Model 1: Multiple Linear Regression
mod <- lm(price ~ ., data = train_data)
#summary(mod)
# 15. Model 2: CART (Regression Tree)
set.seed(123)
max_tree <- rpart(
  price ~ ., 
  data = train_data, 
  method = "anova",
  control = rpart.control(minsplit = 20, minbucket = 10, cp = 0)
)

cp_table <- as.data.frame(max_tree$cptable)
min_idx  <- which.min(cp_table$xerror)

best_cp_min   <- cp_table$CP[min_idx]
threshold_1se <- cp_table$xerror[min_idx] + cp_table$xstd[min_idx]
best_idx_1se  <- which(cp_table$xerror <= threshold_1se)[1]
best_cp_1se   <- cp_table$CP[best_idx_1se]

tree_1se <- prune(max_tree, cp = best_cp_1se)
tree_min <- prune(max_tree, cp = best_cp_min)

# 16. Out-of-Sample Evaluation on Test Set
eval_metrics <- function(actual, predicted) {
  rmse <- sqrt(mean((actual - predicted)^2))
  mae  <- mean(abs(actual - predicted))
  r2   <- 1 - sum((actual - predicted)^2) / sum((actual - mean(actual))^2)
  return(c(RMSE = round(rmse, 2), MAE = round(mae, 2), R2 = round(r2, 4)))
}

pred_lm       <- predict(mod, newdata = test_data)
pred_cart_1se <- predict(tree_1se, newdata = test_data)
pred_cart_min <- predict(tree_min, newdata = test_data)

comparison_table <- rbind(
  Linear_Regression = eval_metrics(test_data$price, pred_lm),
  CART_1SE          = eval_metrics(test_data$price, pred_cart_1se),
  CART_Min_Xerror   = eval_metrics(test_data$price, pred_cart_min)
)

print(comparison_table)


# Verifica primero que no haya NAs (debe imprimir 0 y 0)
cat("NAs en train:", sum(is.na(train_data)), "| NAs en test:", sum(is.na(test_data)), "\n")

# ==============================================================================
# 17. Model 3: Random Forest (Ensemble of Regression Trees)
# ==============================================================================
library(randomForest)

set.seed(123)
rf_model <- randomForest(
  price ~ .,
  data = train_data,
  ntree = 300,
  mtry = 7,
  importance = TRUE,
  na.action = na.omit
)
pred_rf <- predict(rf_model, newdata = test_data)

comparison_table <- rbind(
  Linear_Regression = eval_metrics(test_data$price, pred_lm),
  CART_1SE          = eval_metrics(test_data$price, pred_cart_1se),
  CART_Min_Xerror   = eval_metrics(test_data$price, pred_cart_min),
  Random_Forest     = eval_metrics(test_data$price, pred_rf)
)

print("Updated Out-of-Sample Performance Comparison (Test Set):")
print(comparison_table)

varImpPlot(rf_model, n.var = 10, main = "Top 10 Variable Importance - Random Forest")
saveRDS(rf_model, "rf_model.rds")     # As it is slow when running, we save it
rf_model <- readRDS("rf_model.rds")

####FASTER WAY

# library(ranger)
# 
# rf_model <- ranger(
#   price ~ ., data = train_data,
#   num.trees = 300, mtry = 7,
#   importance = "permutation",
#   seed = 123
# )
# 
# pred_rf <- predict(rf_model, data = test_data)$predictions
# 
# comparison_table <- rbind(
#   Linear_Regression = eval_metrics(test_data$price, pred_lm),
#   CART_1SE          = eval_metrics(test_data$price, pred_cart_1se),
#   CART_Min_Xerror   = eval_metrics(test_data$price, pred_cart_min),
#   Random_Forest     = eval_metrics(test_data$price, pred_rf)
# )
# print(comparison_table)
# 
# imp <- sort(importance(rf_model), decreasing = TRUE)[1:10]
# par(mar = c(4, 14, 2, 1))
# barplot(rev(imp), horiz = TRUE, las = 1, main = "Top 10 variables")

# ==============================================================================
# 18. LOG-TRANSFORMED MODELS: log(price) ~ .
# ==============================================================================

# 1. Log-Linear Regression
mod_log <- lm(log(price) ~ ., data = train_data)
summary(mod_log)
# 2. Log-CART (grow max tree on log(price) and prune via 10-fold CV)
set.seed(123)
max_tree_log <- rpart(
  log(price) ~ .,
  data = train_data,
  method = "anova",
  control = rpart.control(minsplit = 20, minbucket = 10, cp = 0)
)

cp_table_log  <- as.data.frame(max_tree_log$cptable)
min_idx_log   <- which.min(cp_table_log$xerror)
best_cp_min_l <- cp_table_log$CP[min_idx_log]

thresh_1se_l  <- cp_table_log$xerror[min_idx_log] + cp_table_log$xstd[min_idx_log]
best_idx_1se_l <- which(cp_table_log$xerror <= thresh_1se_l)[1]
best_cp_1se_l  <- cp_table_log$CP[best_idx_1se_l]

tree_1se_log <- prune(max_tree_log, cp = best_cp_1se_l)
tree_min_log <- prune(max_tree_log, cp = best_cp_min_l)

# 3. Log-Random Forest
set.seed(123)
rf_log <- randomForest(
  log(price) ~ .,
  data = train_data,
  ntree = 300,
  mtry = 7,
  importance = TRUE,
  na.action = na.omit
)

# 4. Predict on Test Set and back-transform to Euros using exp()
pred_lm_log       <- exp(predict(mod_log, newdata = test_data))
pred_cart_1se_log <- exp(predict(tree_1se_log, newdata = test_data))
pred_cart_min_log <- exp(predict(tree_min_log, newdata = test_data))
 pred_rf_log       <- exp(predict(rf_log, newdata = test_data))

# 5. Out-of-Sample Performance Comparison (Log Models evaluated in EUR)
comparison_table_log <- rbind(
  Log_Linear_Regression = eval_metrics(test_data$price, pred_lm_log),
  Log_CART_1SE          = eval_metrics(test_data$price, pred_cart_1se_log),
  Log_CART_Min_Xerror   = eval_metrics(test_data$price, pred_cart_min_log),
  Log_Random_Forest     = eval_metrics(test_data$price, pred_rf_log)
)

print("Out-of-Sample Performance Comparison - Log-Transformed Models (in EUR):")
print(comparison_table_log)




