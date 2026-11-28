
install.packages("tidyverse")
library(tidyverse)

movies <- read_csv("data/raw/movies.csv")

ratings <- read_csv("data/raw/user_rating_history.csv")

additional_ratings <- read_csv("data/raw/ratings_for_additional_users.csv")

beliefs <- read_csv("data/raw/belief_data.csv")

elicitation <- read_csv("data/raw/movie_elicitation_set.csv")

recommendations <- read_csv("data/raw/user_recommendation_history.csv")



# how to commit your work : tpye     git pull origin main      into your Terminal 



# check the dataset dimensions 
dim(movies)
dim(ratings)
dim(additional_ratings)
dim(beliefs)
dim(elicitation)
dim(recommendations)




# Check dataset structure

glimpse(movies)
glimpse(ratings)
glimpse(additional_ratings)
glimpse(beliefs)
glimpse(elicitation)
glimpse(recommendations)


# Number of unique reviewers
n_distinct(ratings$userId)
n_distinct(additional_ratings$userId)
n_distinct(beliefs$userId)

# Overlapping reviewers
length(intersect(
  ratings$userId,
  additional_ratings$userId
))



# Check missing values

colSums(is.na(movies))
colSums(is.na(ratings))
colSums(is.na(additional_ratings))
colSums(is.na(beliefs))

# 
beliefs %>%
count(isSeen) %>%
  mutate(percentage = n / sum(n) * 100)





# Check the historical time coverage
#This is particularly important because our professor suggested constructing a panel dataset

range(ratings$tstamp, na.rm = TRUE)

range(additional_ratings$tstamp, na.rm = TRUE)

range(beliefs$tstamp, na.rm = TRUE)



# Combine the two rating datasets
all_ratings <- bind_rows(ratings, additional_ratings)

# Check dimensions and unique reviewers
dim(all_ratings)
n_distinct(all_ratings$userId)

# Check missing values
colSums(is.na(all_ratings))
colSums(is.na(movies))

# We have successfully combined the two rating datasets. 
# Now we can start making actual data-cleaning decisions.


#2. Handle missing values
#Step 1: Investigate missing ratings
#Calculate the percentage of missing ratings:
mean(is.na(all_ratings$rating)) * 100
  

#Also investigate which original dataset contains the missing ratings:
sum(is.na(ratings$rating))
sum(is.na(additional_ratings$rating))

#Step 2: Remove missing ratings
ratings_clean <- all_ratings %>%
  filter(!is.na(rating))

dim(ratings_clean)
# We create a new variable called ratings_clean instead of overwriting all_ratings,
#so we preserve the original combined dataset for further investigation.

# Step 3: Handle missing genres
movies_clean <- movies %>%
  mutate(genres = replace_na(genres, "Unknown"))

# --------------------------------------------------
# Missing Value Analysis: Findings and Decisions
# --------------------------------------------------

# The combined ratings dataset contains 6,231,812
# observations from 16,908 unique reviewers.

# There are 36,521 missing ratings, representing
# approximately 0.586% of all rating observations.

# All missing ratings come from the original ratings
# dataset rather than the additional ratings dataset.

# Since rating is our dependent variable (Y),
# observations without a rating cannot be used
# directly in our regression analysis.

# After removing missing ratings, we have
# 6,195,291 remaining observations.

# We also identified 442 movies with missing genres.
# Instead of removing these movies, we label their
# genres as "Unknown" to preserve useful observations.

# Note: The reason for missing ratings is still unknown.
# We preserve the original combined dataset in case
# these records are relevant to reviewer activity.

# --------------------------------------------------
# Duplicate Observation Analysis
# --------------------------------------------------

# Purpose:
# Check whether the dataset contains duplicated records
# that could distort our regression results or inflate
# our measurement of reviewer activity.

# Check completely identical rating records.
sum(duplicated(ratings_clean))

# Check whether the same reviewer rated the same
# movie more than once.
sum(duplicated(
  ratings_clean[c("userId", "movieId")]
))

# A repeated user-movie combination does not necessarily
# indicate a data error. A reviewer may have updated
# their rating at a different time.

# Check whether the movie dataset contains duplicate
# movie IDs before merging it with the ratings dataset.
sum(duplicated(movies_clean$movieId))



# --------------------------------------------------
# Rating Value Validation
# --------------------------------------------------

# Purpose:
# Ensure that all rating values follow the official
# MovieLens rating scale.

# According to the dataset documentation, valid ratings
# range from 0.5 to 5.0, with increments of 0.5.

# Examine the distribution of ratings.
summary(ratings_clean$rating)

# Count observations for each rating value.
table(ratings_clean$rating)

# Identify the number of invalid rating observations.
sum(!ratings_clean$rating %in% seq(0.5, 5, 0.5))




# --------------------------------------------------
# Historical Distribution of Ratings
# --------------------------------------------------

# Purpose:
# Examine how rating activity changes over time.

# Although the dataset covers 1997 to 2024,
# some years may have very few observations.

# This analysis will help us select an appropriate
# time period for constructing our panel dataset.

library(lubridate)

yearly_summary <- ratings_clean %>%
  mutate(year = year(tstamp)) %>%
  group_by(year) %>%
  summarise(
    total_ratings = n(),
    unique_reviewers = n_distinct(userId),
    average_rating = mean(rating)
  )

print(yearly_summary, n = Inf)
