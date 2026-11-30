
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
                  "calendar_last_scraped", "license")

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
    bath_text = str_to_lower(bathrooms_text), #Shared = shared
    bath_shared = as.integer(str_detect(bath_text, "shared")), #if contains 'shared' -> 1 if not -> 0
    bath_num = parse_number(bath_text), #get the number
    bath_num = if_else(is.na(bath_num) & str_detect(bath_text, "half"),
                           0.5, bath_num) #'half-bath' does not have a number -> 0.5
  ) %>%
  select(-bathrooms_text, -bath_text) %>%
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
    has_reviews = as.integer(number_of_reviews > 0), #more than 1 review -> 0; no reviews -> 0
    first_review = as.Date(first_review), #convert to Date
    last_review  = as.Date(last_review),
    years_since_first_review = as.numeric(as.Date("2026-09-21") - first_review) / 365 #calculates how many years have passed since the first review
  ) %>%
  select(-first_review, -last_review)

#7. Convert strings into factor
df_clean$neighbourhood_group_cleansed <- as.factor(df_clean$neighbourhood_group_cleansed)
df_clean$room_type <- as.factor(df_clean$room_type)

#TRAIN/TEST SPLITTING
set.seed(123)
index <- createDataPartition(df_clean$price, p = 0.80, times = 1, list = FALSE)

train_data <- df_clean[index, ]
test_data <- df_clean[-index, ]

med_rating <- median(train_data$review_scores_rating, na.rm = TRUE)
med_min_nights <- median(train_data$minimum_nights, na.rm = TRUE)
med_max_nights <- median(train_data$maximum_nights, na.rm = TRUE)
med_bedrooms   <- median(train_data$bedrooms, na.rm = TRUE)
med_beds       <- median(train_data$beds, na.rm = TRUE)
med_bathrooms  <- median(train_data$bathrooms, na.rm = TRUE)

#We limit bedrooms at 10 and beds at 16 to avoid extreme outliers distorting.
#NA values we have applied imputation of the median

# Imputate in train_data
train_data <- train_data %>%
  mutate(
    review_scores_rating = if_else(is.na(review_scores_rating), med_rating, review_scores_rating),
    minimum_nights       = if_else(is.na(minimum_nights), med_min_nights, minimum_nights),
    maximum_nights       = if_else(is.na(maximum_nights), med_max_nights, maximum_nights),
    bedrooms             = if_else(is.na(bedrooms), med_bedrooms, bedrooms),
    beds                 = if_else(is.na(beds), med_beds, beds),
    bathrooms            = if_else(is.na(bathrooms), med_bathrooms, bathrooms)
  )

# Imputate in test_data
test_data <- test_data %>%
  mutate(
    bedrooms             = pmin(bedrooms, 10),
    beds                 = pmin(beds, 16),
    review_scores_rating = if_else(is.na(review_scores_rating), med_rating, review_scores_rating),
    minimum_nights       = if_else(is.na(minimum_nights), med_min_nights, minimum_nights),
    maximum_nights       = if_else(is.na(maximum_nights), med_max_nights, maximum_nights),
    bedrooms             = if_else(is.na(bedrooms), med_bedrooms, bedrooms),
    beds                 = if_else(is.na(beds), med_beds, beds),
    bathrooms            = if_else(is.na(bathrooms), med_bathrooms, bathrooms)
  )


summary(train_data$bedrooms)
summary(train_data$beds)
summary(train_data$bathrooms)


#NA's IMPUTATION
impute_na <- function(data) {
  data %>% mutate(
      reviews_per_month = if_else(is.na(reviews_per_month), 0, reviews_per_month),
      years_since_first_review = if_else(is.na(years_since_first_review), 0, years_since_first_review),
      review_scores_rating = if_else(is.na(review_scores_rating), med_rating, review_scores_rating),
      minimum_nights = if_else(is.na(minimum_nights), med_min_nights, minimum_nights),
      maximum_nights = if_else(is.na(maximum_nights), med_max_nights, maximum_nights))
}

train_data <- impute_na(train_data)
test_data <- impute_na(test_data)

sum(is.na(train_data))
sum(is.na(test_data))

# Replace NAs of 'bath_shared' and 'has_availability'
train_data <- train_data %>%
  mutate(
    bath_shared = replace_na(bath_shared, 0L),
    has_availability = replace_na(has_availability, 1L)
  )

test_data <- test_data %>%
  mutate(
    bath_shared = replace_na(bath_shared, 0L),
    has_availability = replace_na(has_availability, 1L)
  )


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
Y <- model.response(model.frame(mod)) #Same num of rows as X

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
# The number of beds is not significant once it is established the num of accommodates ans bedrooms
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
# Reject H0, so clearly the num of bedrooms and beds are really signifcant for the price of an airbnb. If they are eliminated, the RSS is much higher
# In the t-test, bed alone was not significant, however considering beds with bedrooms, both of them, they are very significant


# Test
reduced_model <- lm(price~. - latitude - longitude - host_is_superhost - host_identity_verified, data= train_data) # we eliminate this variables because 
#longitude and latitude give the location, but we already have the neighbourhood_group which gives the district which gives the longitude and latitude info.
# And we eliminate the  host_is_superhost and host_identity_verified variables as we have the review_scores_rating which gives the information about if the host and the apartment are good.
RSS_complete <- sum((mod$res)^2)
RSS_reduced <- sum((reduced_model$res)^2)
q <- 4 # 4 is the number of eliminated variables
F_model <- ((RSS_reduced - RSS_complete)/q)/(RSS_complete/df)
F_model # 1.098063
F_critic <- qf(0.95, df1=q, df2=df)
F_critic # 2.37253
# As F_critic is  higher than the F_model we acept H0, this means that we can keep the reduced model, as those 4 variables don't give any significative information.

