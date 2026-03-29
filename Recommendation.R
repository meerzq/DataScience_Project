library(lsa)
library(dplyr)
library(tidyr)
library(ggplot2)

# Load the cleaned data
spotify_final <- read.csv("Cleaned_Spotify_Features.csv", stringsAsFactors = FALSE)

# 1. Select Features
features <- spotify_final[, c("popularity", "acousticness", "danceability",
                              "duration_ms", "energy", "instrumentalness",
                              "liveness", "loudness", "speechiness",
                              "tempo", "valence")]

feature_matrix <- as.matrix(features)

# 2. Recommendation function
recommend_cosine <- function(song_name, artist, data, feature_matrix, top_n = 5,
                             same_genre = FALSE, same_artist = FALSE) {
  song_index <- which(data$track_name == song_name & data$artist_name == artist)
  if (length(song_index) == 0) {
    stop("Song not found")
  }
  
  song_index <- song_index[1]
  target_song <- feature_matrix[song_index, ]
  
  # cosine similarity 
  sim_scores <- apply(feature_matrix, 1, function(x) {
    sum(target_song * x) / (sqrt(sum(target_song^2)) * sqrt(sum(x^2)))
  })
  
  # ==========================
  # filters
  # ==========================
  
  if (same_genre) {
    target_genre <- data$genre[song_index]
    sim_scores[data$genre != target_genre] <- -1
  }
  
  if (same_artist) {
    target_artist <- data$artist_name[song_index]
    sim_scores[data$artist_name != target_artist] <- -1
  }
  
  # remove itself
  sim_scores[song_index] <- -1
  
  # get top recommendations
  top_indices <- order(sim_scores, decreasing = TRUE)[1:top_n]
  
  result <- data[top_indices, c("track_name", "artist_name", "genre")]
  result$similarity <- round(sim_scores[top_indices], 4)
  
  result <- result %>%
    arrange(desc(similarity))
  
  return(result)
}

# 3. Test
song_name <- "We Find Love"
artist_name <- "Daniel Caesar"

# run recommendation
result <- recommend_cosine(song_name, artist_name, spotify_final, feature_matrix,
                           top_n = 10, same_genre = FALSE, same_artist = FALSE)

print(result)

# 4. Visualization

# selected song
selected_song <- spotify_final %>%
  filter(track_name == song_name, artist_name == artist_name) %>% slice(1)

# recommended songs from output
recommended_songs <- spotify_final %>%
  semi_join(result, by = c("track_name", "artist_name"))

# combine selected + recommended
comparison_data <- bind_rows(
  selected_song %>% mutate(song_type = "Selected Song"),
  recommended_songs %>% mutate(song_type = "Recommended Song")
)

comparison_features <- comparison_data %>% select(track_name, artist_name, song_type,
                                                  popularity, acousticness, danceability, duration_ms,
                                                  energy, instrumentalness, liveness, loudness,
                                                  speechiness, tempo, valence)

comparison_long <- comparison_features %>%
  pivot_longer( cols = c(popularity, acousticness, danceability, duration_ms,
                         energy, instrumentalness, liveness, loudness,
                         speechiness, tempo, valence),
                names_to = "feature",
                values_to = "value"
  )

comparison_long <- comparison_long %>%
  mutate(song_label = paste(track_name, "-", artist_name))

ggplot(comparison_long,
       aes(x = feature, y = value, color = song_label, group = song_label)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(title = "Feature Comparison: Selected Song vs Recommended Songs",
       x = "Audio Feature",
       y = "Normalized Value",
       color = "Song") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
