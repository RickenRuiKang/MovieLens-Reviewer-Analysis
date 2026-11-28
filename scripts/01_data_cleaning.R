
install.packages("tidyverse")
library(tidyverse)

movies <- read_csv("data/raw/movies.csv")

ratings <- read_csv("data/raw/user_rating_history.csv")

additional_ratings <- read_csv("data/raw/ratings_for_additional_users.csv")

beliefs <- read_csv("data/raw/belief_data.csv")

elicitation <- read_csv("data/raw/movie_elicitation_set.csv")

recommendations <- read_csv("data/raw/user_recommendation_history.csv")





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
