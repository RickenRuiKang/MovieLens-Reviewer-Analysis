library(data.table)
library(ggplot2)
library(scales)



# Part 1: Distribution of Movie Ratings
# Import the cleaned movie ratings dataset (ratings_valid.csv)
ratings <- fread("../data/cleaned/ratings_valid.csv")



# Calculate descriptive statistics for movie ratings

summary(ratings$rating)

ratings[, .(
  Total_Ratings = .N,
  Mean = mean(rating),
  Median = median(rating),
  SD = sd(rating),
  Min = min(rating),
  Max = max(rating)
)]



# Calculate the frequency and percentage of each rating level

rating_dist <- ratings[, .(
  Frequency = .N
), by = rating][order(rating)]

rating_dist[, Percentage := Frequency / sum(Frequency) * 100]

rating_dist



# Visualize the percentage distribution of movie ratings

ggplot(rating_dist, aes(x = factor(rating), y = Percentage)) +
  geom_col(fill = "#4472C4", width = 0.7) +
  geom_text(
    aes(label = paste0(round(Percentage, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Distribution of Movie Ratings",
    subtitle = "Percentage of ratings by star level",
    x = "Movie Rating (Stars)",
    y = "Percentage of Ratings"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Part 2 — Distribution of Reviewer Activity
# Calculate the total number of ratings and average rating for each user

user_activity <- ratings[, .(
  Total_Ratings = .N,
  Average_Rating = mean(rating)
), by = userId]

head(user_activity)



# Calculate descriptive statistics for reviewer activity

summary(user_activity$Total_Ratings)

user_activity[, .(
  Total_Users = .N,
  Mean = mean(Total_Ratings),
  Median = median(Total_Ratings),
  SD = sd(Total_Ratings),
  Min = min(Total_Ratings),
  Q1 = quantile(Total_Ratings, 0.25),
  Q3 = quantile(Total_Ratings, 0.75),
  P90 = quantile(Total_Ratings, 0.90),
  P95 = quantile(Total_Ratings, 0.95),
  P99 = quantile(Total_Ratings, 0.99),
  Max = max(Total_Ratings)
)]



# Visualize reviewer activity with a focused x-axis range

ggplot(user_activity, aes(x = Total_Ratings)) +
  geom_histogram(
    binwidth = 50,
    boundary = 0,
    fill = "#4472C4",
    color = "white"
  ) +
  coord_cartesian(xlim = c(0, 1500)) +
  scale_x_continuous(
    breaks = seq(0, 1500, 250),
    labels = label_comma()
  ) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Reviewer Activity",
    subtitle = "Focused view of users with up to 1,500 ratings",
    x = "Number of Ratings per User",
    y = "Number of Users",
    caption = "Display range restricted; all observations retained."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    panel.grid.minor = element_blank()
  )



# Visualize reviewer activity using a logarithmic scale

ggplot(user_activity, aes(x = "", y = Total_Ratings)) +
  geom_boxplot(
    fill = "#4472C4",
    alpha = 0.7,
    width = 0.35,
    outlier.color = "#D9534F",
    outlier.alpha = 0.4
  ) +
  scale_y_log10(
    breaks = c(1, 10, 100, 1000, 10000),
    labels = label_comma()
  ) +
  labs(
    title = "Boxplot of Reviewer Activity",
    subtitle = "Reviewer activity on a logarithmic scale",
    x = NULL,
    y = "Number of Ratings per User (Log Scale)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    axis.text.x = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Create a log-transformed reviewer activity variable

user_activity[, Log_Activity := log(Total_Ratings)]



# Visualize the distribution of log-transformed reviewer activity

ggplot(user_activity, aes(x = Log_Activity)) +
  geom_histogram(
    bins = 50,
    fill = "#4472C4",
    color = "white"
  ) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Log-Transformed Reviewer Activity",
    subtitle = "Natural logarithm of total ratings per user",
    x = "Log(Number of Ratings per User)",
    y = "Number of Users"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    panel.grid.minor = element_blank()
  )



# Part 3 Rating by Activity Group
# Classify reviewers into three activity groups based on quartiles

q1 <- quantile(user_activity$Total_Ratings, 0.25)
q3 <- quantile(user_activity$Total_Ratings, 0.75)

user_activity[, Activity_Group := fifelse(
  Total_Ratings <= q1, "Low Activity",
  fifelse(Total_Ratings <= q3, "Medium Activity", "High Activity")
)]

user_activity[, Activity_Group := factor(
  Activity_Group,
  levels = c("Low Activity", "Medium Activity", "High Activity")
)]

head(user_activity)



# Calculate descriptive statistics for each reviewer activity group

group_summary <- user_activity[, .(
  Number_of_Users = .N,
  Total_Ratings = sum(Total_Ratings),
  Mean_Activity = mean(Total_Ratings),
  Mean_Rating = mean(Average_Rating),
  Median_Rating = median(Average_Rating),
  SD_Rating = sd(Average_Rating)
), by = Activity_Group][order(Activity_Group)]

group_summary[, User_Percentage :=
                Number_of_Users / sum(Number_of_Users) * 100]

group_summary[, Rating_Percentage :=
                Total_Ratings / sum(Total_Ratings) * 100]

group_summary



# Compare the share of users and ratings across activity groups

group_share <- melt(
  group_summary,
  id.vars = "Activity_Group",
  measure.vars = c("User_Percentage", "Rating_Percentage"),
  variable.name = "Category",
  value.name = "Percentage"
)

ggplot(group_share, aes(
  x = Activity_Group,
  y = Percentage,
  fill = Category
)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(
    aes(label = paste0(round(Percentage, 1), "%")),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c("#94B5DE", "#24477D"),
    labels = c("Share of Users", "Share of Ratings")
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "User Share vs. Rating Share",
    subtitle = "Contribution of different reviewer activity groups",
    x = "Reviewer Activity Group",
    y = "Percentage",
    fill = NULL
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Compare mean user-level ratings across activity groups

ggplot(group_summary, aes(
  x = Activity_Group,
  y = Mean_Rating,
  fill = Activity_Group
)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = round(Mean_Rating, 3)),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c("#94B5DE", "#4472C4", "#24477D")
  ) +
  scale_y_continuous(
    limits = c(0, 5),
    breaks = seq(0, 5, 1)
  ) +
  labs(
    title = "Average Rating by Reviewer Activity Group",
    subtitle = "Each reviewer receives equal weight",
    x = "Reviewer Activity Group",
    y = "Average Movie Rating"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Compare the distribution of user-level average ratings across groups

ggplot(user_activity, aes(
  x = Activity_Group,
  y = Average_Rating,
  fill = Activity_Group
)) +
  geom_boxplot(
    width = 0.5,
    alpha = 0.8,
    outlier.alpha = 0.2,
    outlier.size = 1
  ) +
  scale_fill_manual(
    values = c("#94B5DE", "#4472C4", "#24477D")
  ) +
  scale_y_continuous(
    breaks = seq(0.5, 5, 0.5)
  ) +
  labs(
    title = "Distribution of Average Ratings by Activity Group",
    subtitle = "Comparison of individual reviewers' average ratings",
    x = "Reviewer Activity Group",
    y = "Average Movie Rating"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Compare equally weighted user means and rating-weighted means

weighted_summary <- user_activity[, .(
  User_Level_Mean = mean(Average_Rating),
  Rating_Level_Mean = weighted.mean(
    Average_Rating, Total_Ratings
  )
), by = Activity_Group][order(Activity_Group)]

weighted_summary



# Part 4 — Reviewer Activity vs. Rating
# Calculate Pearson and Spearman correlations between reviewer activity and average ratings

correlation_summary <- data.table(
  Variable = c("Total_Ratings", "Log_Activity"),
  
  Pearson = c(
    cor(user_activity$Total_Ratings,
        user_activity$Average_Rating,
        method = "pearson"),
    
    cor(user_activity$Log_Activity,
        user_activity$Average_Rating,
        method = "pearson")
  ),
  
  Spearman = c(
    cor(user_activity$Total_Ratings,
        user_activity$Average_Rating,
        method = "spearman"),
    
    cor(user_activity$Log_Activity,
        user_activity$Average_Rating,
        method = "spearman")
  )
)

correlation_summary



# Visualize the relationship between total rating count and average rating

ggplot(user_activity, aes(
  x = Total_Ratings,
  y = Average_Rating
)) +
  geom_point(
    color = "#4472C4",
    alpha = 0.15,
    size = 1
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = "#D9534F",
    linewidth = 1.2,
    se = TRUE
  ) +
  scale_x_continuous(labels = label_comma()) +
  scale_y_continuous(breaks = seq(0.5, 5, 0.5)) +
  labs(
    title = "Reviewer Activity vs. Average Rating",
    subtitle = "Original reviewer activity measure",
    x = "Number of Ratings per User",
    y = "Average Movie Rating"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    panel.grid.minor = element_blank()
  )



# Visualize the relationship between log-transformed activity and average rating

ggplot(user_activity, aes(
  x = Log_Activity,
  y = Average_Rating
)) +
  geom_point(
    color = "#4472C4",
    alpha = 0.15,
    size = 1
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = "#D9534F",
    linewidth = 1.2,
    se = TRUE
  ) +
  scale_y_continuous(breaks = seq(0.5, 5, 0.5)) +
  labs(
    title = "Log-Transformed Reviewer Activity vs. Average Rating",
    subtitle = "Natural logarithm of total ratings per user",
    x = "Log(Number of Ratings per User)",
    y = "Average Movie Rating"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    panel.grid.minor = element_blank()
  )



# Compare linear and nonlinear trends in reviewer activity

ggplot(user_activity, aes(
  x = Log_Activity,
  y = Average_Rating
)) +
  geom_point(
    color = "grey60",
    alpha = 0.1,
    size = 1
  ) +
  geom_smooth(
    aes(color = "Linear Trend"),
    method = "lm",
    formula = y ~ x,
    linewidth = 1.2,
    se = FALSE
  ) +
  geom_smooth(
    aes(color = "Nonlinear Trend"),
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    linewidth = 1.2,
    se = FALSE
  ) +
  scale_color_manual(
    values = c(
      "Linear Trend" = "#D9534F",
      "Nonlinear Trend" = "#4472C4"
    )
  ) +
  scale_y_continuous(breaks = seq(0.5, 5, 0.5)) +
  labs(
    title = "Linear vs. Nonlinear Relationship",
    subtitle = "Reviewer activity and average movie rating",
    x = "Log(Number of Ratings per User)",
    y = "Average Movie Rating",
    color = NULL
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )



# Compare preliminary linear models using original and log-transformed activity

model_raw <- lm(
  Average_Rating ~ Total_Ratings,
  data = user_activity
)

model_log <- lm(
  Average_Rating ~ Log_Activity,
  data = user_activity
)

summary(model_raw)
summary(model_log)



# Compare the goodness of fit of the two models

model_comparison <- data.table(
  Model = c("Original Activity", "Log-Transformed Activity"),
  
  R_Squared = c(
    summary(model_raw)$r.squared,
    summary(model_log)$r.squared
  ),
  
  Adjusted_R_Squared = c(
    summary(model_raw)$adj.r.squared,
    summary(model_log)$adj.r.squared
  ),
  
  RMSE = c(
    sqrt(mean(residuals(model_raw)^2)),
    sqrt(mean(residuals(model_log)^2))
  ),
  
  AIC = c(
    AIC(model_raw),
    AIC(model_log)
  )
)

model_comparison



# Part 5 — Within-Movie Comparison
# Merge reviewer activity information with individual movie ratings

ratings_activity <- merge(
  ratings,
  user_activity[, .(
    userId,
    Total_Ratings,
    Log_Activity,
    Activity_Group
  )],
  by = "userId",
  all.x = TRUE
)

head(ratings_activity)

# Check the merged dataset

nrow(ratings_activity)
nrow(ratings)

sum(is.na(ratings_activity$Activity_Group))



# Calculate average ratings for each movie within each activity group

movie_group_summary <- ratings_activity[, .(
  Number_of_Ratings = .N,
  Mean_Rating = mean(rating),
  SD_Rating = sd(rating)
), by = .(movieId, Activity_Group)]

head(movie_group_summary)



# Identify movies with at least five ratings from each activity group

eligible_movies <- movie_group_summary[
  Number_of_Ratings >= 5,
  .(Number_of_Groups = uniqueN(Activity_Group)),
  by = movieId
][Number_of_Groups == 3, movieId]

comparable_movies <- movie_group_summary[
  movieId %in% eligible_movies
]

# Check the coverage of comparable movies

movie_coverage <- data.table(
  Total_Movies = uniqueN(ratings_activity$movieId),
  Comparable_Movies = length(eligible_movies),
  Coverage_Percentage = length(eligible_movies) /
    uniqueN(ratings_activity$movieId) * 100
)

movie_coverage



# Reshape the dataset to compare activity groups within the same movie

movie_comparison <- dcast(
  comparable_movies,
  movieId ~ Activity_Group,
  value.var = "Mean_Rating"
)

setnames(
  movie_comparison,
  old = c("Low Activity", "Medium Activity", "High Activity"),
  new = c("Low_Activity", "Medium_Activity", "High_Activity")
)

# Calculate rating differences within each movie

movie_comparison[, `:=`(
  Medium_vs_Low = Medium_Activity - Low_Activity,
  High_vs_Low = High_Activity - Low_Activity,
  High_vs_Medium = High_Activity - Medium_Activity
)]

head(movie_comparison)



# Summarize within-movie rating differences

within_movie_summary <- movie_comparison[, .(
  Number_of_Movies = .N,
  Mean_Low = mean(Low_Activity),
  Mean_Medium = mean(Medium_Activity),
  Mean_High = mean(High_Activity),
  Mean_Difference = mean(High_vs_Low),
  Median_Difference = median(High_vs_Low),
  SD_Difference = sd(High_vs_Low),
  Percentage_Negative = mean(High_vs_Low < 0) * 100,
  Percentage_Equal = mean(High_vs_Low == 0) * 100,
  Percentage_Positive = mean(High_vs_Low > 0) * 100
)]

within_movie_summary



# Visualize the distribution of rating differences within movies

ggplot(movie_comparison, aes(x = High_vs_Low)) +
  geom_histogram(
    binwidth = 0.1,
    fill = "#4472C4",
    color = "white"
  ) +
  geom_vline(
    xintercept = 0,
    color = "#D9534F",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = mean(movie_comparison$High_vs_Low),
    color = "#24477D",
    linewidth = 1.2
  ) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Within-Movie Rating Differences",
    subtitle = "High-activity ratings minus low-activity ratings",
    x = "Difference in Average Rating (Stars)",
    y = "Number of Movies",
    caption = "Red dashed line: zero difference; blue line: mean difference."
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    panel.grid.minor = element_blank()
  )



# Compare low-activity and high-activity ratings for the same movies

ggplot(movie_comparison, aes(
  x = Low_Activity,
  y = High_Activity
)) +
  geom_point(
    color = "#4472C4",
    alpha = 0.3,
    size = 1.5
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "#D9534F",
    linetype = "dashed",
    linewidth = 1
  ) +
  scale_x_continuous(breaks = seq(0.5, 5, 0.5)) +
  scale_y_continuous(breaks = seq(0.5, 5, 0.5)) +
  coord_fixed(
    ratio = 1,
    xlim = c(0.5, 5),
    ylim = c(0.5, 5)
  ) +
  labs(
    title = "Within-Movie Comparison of Average Ratings",
    subtitle = "Each point represents the same movie",
    x = "Average Rating from Low-Activity Reviewers",
    y = "Average Rating from High-Activity Reviewers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    panel.grid.minor = element_blank()
  )



# Part 6 — Genre Analysis
# Import the cleaned movie dataset

movies <- fread("../data/cleaned/movies_clean.csv")

# Separate multiple genres for each movie

movie_genres <- movies[, .(
  Genre = unlist(strsplit(genres, "\\|"))
), by = movieId]

movie_genres <- unique(movie_genres)

movie_genres <- movie_genres[
  !is.na(Genre) & Genre != "(no genres listed)" & Genre != ""
]

head(movie_genres)



# Aggregate ratings by movie and reviewer activity group

movie_activity <- ratings_activity[, .(
  Number_of_Ratings = .N,
  Total_Score = sum(rating)
), by = .(movieId, Activity_Group)]

# Merge aggregated ratings with movie genres

genre_activity <- merge(
  movie_activity,
  movie_genres,
  by = "movieId",
  allow.cartesian = TRUE
)

# Summarize average ratings by genre

genre_summary <- genre_activity[, .(
  Number_of_Ratings = sum(Number_of_Ratings),
  Average_Rating = sum(Total_Score) / sum(Number_of_Ratings)
), by = Genre]

setorder(genre_summary, -Number_of_Ratings)

genre_summary

# Summarize genre preferences and ratings by activity group

genre_group_summary <- genre_activity[, .(
  Number_of_Ratings = sum(Number_of_Ratings),
  Average_Rating = sum(Total_Score) / sum(Number_of_Ratings)
), by = .(Genre, Activity_Group)]

genre_group_summary[, Genre_Share :=
                      Number_of_Ratings / sum(Number_of_Ratings) * 100,
                    by = Activity_Group
]

genre_group_summary



# Compare average movie ratings across genres

ggplot(genre_summary, aes(
  x = reorder(Genre, Average_Rating),
  y = Average_Rating
)) +
  geom_col(fill = "#4472C4", width = 0.7) +
  geom_text(
    aes(label = round(Average_Rating, 2)),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 5)) +
  labs(
    title = "Average Rating by Movie Genre",
    x = "Movie Genre",
    y = "Average Rating"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    panel.grid.minor = element_blank()
  )



# Compare genre composition across reviewer activity groups

ggplot(genre_group_summary, aes(
  x = Activity_Group,
  y = Genre,
  fill = Genre_Share
)) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = paste0(round(Genre_Share, 1), "%")),
    size = 3
  ) +
  scale_fill_gradient(
    low = "#EBF2FA",
    high = "#4472C4"
  ) +
  labs(
    title = "Genre Preferences by Reviewer Activity Group",
    x = "Reviewer Activity Group",
    y = "Movie Genre",
    fill = "Genre Share (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    panel.grid = element_blank()
  )



# Part 7 — Reviewer Beliefs and Expectations
# Import the cleaned reviewer beliefs dataset

beliefs <- fread("../data/cleaned/beliefs_clean.csv")

head(beliefs)
dim(beliefs)



# Merge reviewer beliefs with reviewer activity information

beliefs_activity <- merge(
  beliefs,
  user_activity[, .(userId, Total_Ratings, Log_Activity, Activity_Group)],
  by = "userId",
  all.x = TRUE
)

# Check matching coverage

beliefs_activity[, .(
  Total_Records = .N,
  Matched_Records = sum(!is.na(Activity_Group)),
  Unmatched_Records = sum(is.na(Activity_Group)),
  Match_Percentage = mean(!is.na(Activity_Group)) * 100
)]



# Select valid expectations for unseen movies

beliefs_unseen <- beliefs_activity[
  isSeen == 0 &
    !is.na(Activity_Group) &
    between(userPredictRating, 0.5, 5)
]

# Calculate average expectations and certainty for each reviewer

beliefs_user <- beliefs_unseen[, .(
  Number_of_Predictions = .N,
  Expected_Rating = mean(userPredictRating, na.rm = TRUE),
  Average_Certainty = mean(userCertainty, na.rm = TRUE)
), by = .(userId, Activity_Group)]

# Compare reviewer beliefs across activity groups

beliefs_summary <- beliefs_user[, .(
  Number_of_Users = .N,
  Total_Predictions = sum(Number_of_Predictions),
  Mean_Expected_Rating = mean(Expected_Rating),
  Mean_Certainty = mean(Average_Certainty)
), by = Activity_Group]

setorder(beliefs_summary, Activity_Group)

beliefs_summary



# Compare expected movie ratings across reviewer activity groups

ggplot(beliefs_summary,
       aes(x = Activity_Group,
           y = Mean_Expected_Rating,
           fill = Activity_Group)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.3f", Mean_Expected_Rating)),
    vjust = -0.5,
    size = 5
  ) +
  scale_fill_manual(
    values = c("#95B5DB", "#416DB8", "#234475")
  ) +
  scale_y_continuous(
    limits = c(0, 5.3),
    breaks = 0:5
  ) +
  labs(
    title = "Expected Rating by Reviewer Activity Group",
    subtitle = "Predicted ratings for unseen movies",
    x = "Reviewer Activity Group",
    y = "Average Expected Rating"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Compare prediction certainty across reviewer activity groups

ggplot(beliefs_summary,
       aes(x = Activity_Group,
           y = Mean_Certainty,
           fill = Activity_Group)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.3f", Mean_Certainty)),
    vjust = -0.5,
    size = 5
  ) +
  scale_fill_manual(
    values = c("#95B5DB", "#416DB8", "#234475")
  ) +
  scale_y_continuous(
    limits = c(0, 5.3),
    breaks = 0:5
  ) +
  labs(
    title = "Prediction Certainty by Reviewer Activity Group",
    subtitle = "Reviewer confidence in predicted movie ratings",
    x = "Reviewer Activity Group",
    y = "Average User Certainty"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Part 8 — Recommendation System Performance
# Import the cleaned recommendation dataset

recommendations <- fread(
  "../data/cleaned/recommendations_clean.csv",
  select = c("userId", "movieId", "predictedRating")
)

# Merge recommendations with reviewer activity information

recommendations_activity <- merge(
  recommendations,
  user_activity[, .(userId, Activity_Group)],
  by = "userId"
)

# Check matching coverage

recommendations_activity[, .(
  Matched_Records = .N,
  Number_of_Users = uniqueN(userId),
  Match_Percentage = .N / nrow(recommendations) * 100
)]



# Calculate average system predictions for each reviewer

recommendation_user <- recommendations_activity[
  !is.na(predictedRating), .(
    Number_of_Predictions = .N,
    Average_Prediction = mean(predictedRating)
  ), by = .(userId, Activity_Group)
]

# Compare system predictions across activity groups

recommendation_summary <- recommendation_user[, .(
  Number_of_Users = .N,
  Total_Predictions = sum(Number_of_Predictions),
  Mean_Predicted_Rating = mean(Average_Prediction)
), by = Activity_Group]

setorder(recommendation_summary, Activity_Group)

recommendation_summary

# Visualize predicted ratings by reviewer activity group

ggplot(recommendation_summary, aes(
  x = Activity_Group,
  y = Mean_Predicted_Rating,
  fill = Activity_Group
)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.3f", Mean_Predicted_Rating)),
    vjust = -0.5,
    size = 5
  ) +
  scale_fill_manual(
    values = c("#95B5DB", "#416DB8", "#234475")
  ) +
  scale_y_continuous(
    limits = c(0, 5.3),
    breaks = 0:5
  ) +
  labs(
    title = "System Predicted Rating by Reviewer Activity Group",
    subtitle = "Each reviewer receives equal weight",
    x = "Reviewer Activity Group",
    y = "Average Predicted Rating"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )



# Select valid actual ratings and corresponding system predictions

prediction_data <- beliefs_activity[
  isSeen == 1 &
    !is.na(Activity_Group) &
    between(userElicitRating, 0.5, 5) &
    !is.na(systemPredictRating)
]

# Calculate prediction errors

prediction_data[, Prediction_Error :=
                  systemPredictRating - userElicitRating
]

# Calculate prediction performance for each reviewer

prediction_user <- prediction_data[, .(
  Number_of_Records = .N,
  Mean_Error = mean(Prediction_Error),
  MAE = mean(abs(Prediction_Error)),
  MSE = mean(Prediction_Error^2)
), by = .(userId, Activity_Group)]

# Compare prediction performance across activity groups

prediction_summary <- prediction_user[, .(
  Number_of_Users = .N,
  Total_Records = sum(Number_of_Records),
  Mean_Error = mean(Mean_Error),
  MAE = mean(MAE),
  RMSE = sqrt(mean(MSE))
), by = Activity_Group]

setorder(prediction_summary, Activity_Group)

prediction_summary



# Visualize systematic prediction errors across activity groups

ggplot(prediction_summary, aes(
  x = Activity_Group,
  y = Mean_Error,
  fill = Activity_Group
)) +
  geom_col(width = 0.65) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  geom_text(
    aes(
      label = sprintf("%.3f", Mean_Error),
      vjust = ifelse(Mean_Error >= 0, -0.5, 1.5)
    ),
    size = 5
  ) +
  scale_fill_manual(
    values = c("#95B5DB", "#416DB8", "#234475")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0.15, 0.15))
  ) +
  labs(
    title = "Prediction Bias by Reviewer Activity Group",
    subtitle = "System predicted rating minus user reported rating",
    x = "Reviewer Activity Group",
    y = "Mean Prediction Error"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )