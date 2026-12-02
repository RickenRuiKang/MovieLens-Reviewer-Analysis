################ 6. EXTRA DATA ################
library(data.table) # install once if needed
library(fixest)

# Run after Section 5, with scripts/ as the working directory.
# Use the same 1,500 users from the original analysis.
stopifnot(exists("sample_users"), length(unique(sample_users)) == 1500)
ratings_sample <- fread("../data/cleaned/ratings_valid.csv")[userId %in% sample_users]
beliefs_unseen <- fread("../data/cleaned/beliefs_clean.csv")[
  userId %in% sample_users & isSeen == 0 & userPredictRating %in% seq(0.5, 5, 0.5)]
recommendations_sample <- fread("../data/cleaned/recommendations_clean.csv")[userId %in% sample_users]

ratings_sample[, tstamp := as.POSIXct(tstamp, tz = "UTC")]
beliefs_unseen[, tstamp := as.POSIXct(tstamp, tz = "UTC")]
recommendations_sample[, tstamp := as.POSIXct(tstamp, tz = "UTC")]
stopifnot(!anyNA(ratings_sample$tstamp), !anyNA(beliefs_unseen$tstamp),
          !anyNA(recommendations_sample$tstamp))

# Read the rating history again because we need the first rating date,
# not the last update. Count each movie once and only use past ratings.
first_ratings <- ratings_sample[, .(first_time = min(tstamp)), by = .(userId, movieId)]
setorder(first_ratings, userId, first_time)
history <- split(as.numeric(first_ratings$first_time), first_ratings$userId)

add_experience <- function(dt) {
  dt[, prior_n := findInterval(as.numeric(tstamp),
    history[[as.character(.BY$userId)]], left.open = TRUE), by = userId]
  dt[, `:=`(log_experience = log1p(prior_n), month = format(tstamp, "%Y-%m", tz = "UTC"))]
  dt
}
beliefs_unseen <- add_experience(beliefs_unseen)
recommendations_sample <- add_experience(recommendations_sample)

################ 7. B1: USER EXPECTATIONS ################
# Do experienced users expect lower ratings before watching a movie?
b1_base <- feols(userPredictRating ~ log_experience, data = beliefs_unseen, cluster = ~userId)
b1_fe <- feols(userPredictRating ~ log_experience | movieId + month,
               data = beliefs_unseen, cluster = ~userId)
print(etable(b1_base, b1_fe))
print(coef(b1_fe) * log(2))

# Earlier results: the baseline was not significant (p = 0.222).
# With movie and month FE, the relationship was negative and significant.
# Doubling (1 + prior experience) was linked to about 0.10 stars lower expectations.
# This suggests that rating differences may already exist before watching.
# The FE model used 1,455 out of 2,448 observations.

################ 8. R1: RECOMMENDATION BIAS ################
# Match recommendations to later ratings of the same movie by the same user.
# Keep the first rating after each recommendation, then the latest recommendation
# before that rating so we don't count the same actual rating many times.
actual_ratings <- ratings_sample[, .(userId, movieId, actual_time = tstamp, actual_rating = rating)]
recommendations_sample[, event_id := .I]
r1_data <- merge(recommendations_sample, actual_ratings,
                 by = c("userId", "movieId"), allow.cartesian = TRUE)
r1_data <- r1_data[actual_time > tstamp]
setorder(r1_data, event_id, actual_time)
r1_data <- unique(r1_data, by = "event_id")
setorder(r1_data, userId, movieId, actual_time, -tstamp)
r1_data <- unique(r1_data, by = c("userId", "movieId", "actual_time"))

# A positive error means the system predicted too high.
r1_data[, prediction_error := predictedRating - actual_rating]
r1_data[, absolute_error := abs(prediction_error)]
print(r1_data[, .(Ratings = .N, Users = uniqueN(userId),
                  Mean_Predicted = mean(predictedRating), Mean_Actual = mean(actual_rating),
                  Mean_Error = mean(prediction_error), MAE = mean(absolute_error),
                  RMSE = sqrt(mean(prediction_error^2)))])

# Does this error increase with reviewer experience?
r1_base <- feols(prediction_error ~ log_experience, data = r1_data, cluster = ~userId)
r1_fe <- feols(prediction_error ~ log_experience | movieId + month,
               data = r1_data, cluster = ~userId)
print(etable(r1_base, r1_fe))

# Earlier results: 563 matched ratings from 146 users.
# The system predicted 4.421 stars on average, but users gave 3.766 stars.
# This is an average overestimate of 0.655 stars in the matched sample.
# Experience was positively related to error, but not significant at 5%
# (baseline p = 0.059, FE p = 0.131).
# We only observe errors for recommendations that received a later rating.

################ 9. R2: PREDICTION ACCURACY ################
# R1 tells us the direction of the error. Here we look at its size,
# regardless of whether the system predicted too high or too low.
r2_base <- feols(absolute_error ~ log_experience, data = r1_data, cluster = ~userId)
r2_fe <- feols(absolute_error ~ log_experience | movieId + month,
               data = r1_data, cluster = ~userId)
print(etable(r2_base, r2_fe))

# Earlier results: the average absolute error was 0.878 stars.
# Neither model was significant at 5% (FE coefficient = 0.0184, p = 0.567).
# We don't have clear evidence that accuracy differs by experience.
# Both R1 and R2 use the same matched sample (370 observations with FE).

################ 10. SUMMARY ################
print(etable(b1_base, b1_fe, r1_base, r1_fe, r2_base, r2_fe))
# These models extend the original analysis to expectations and recommendations.
# The results are associations, not causal effects.
