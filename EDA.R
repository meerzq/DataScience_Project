library(tidyverse)
library(janitor)
library(ggplot2)

# Load dataset
spotify <- read.csv("SpotifyFeatures.csv", stringsAsFactors = FALSE)

# Clean column names just in case
spotify <- clean_names(spotify)
# View basic structure
head(spotify)
str(spotify)
dim(spotify)
names(spotify)

# Missing values
colSums(is.na(spotify))

# Duplicate rows
sum(duplicated(spotify))

# Check unique genres
length(unique(spotify$genre))
unique(spotify$genre)

summary(spotify)

# Summary for selected key numeric features
spotify %>%
  select(popularity, acousticness, danceability, duration_ms, energy,
         instrumentalness, liveness, loudness, speechiness, tempo, valence) %>%
  summary()

# ============ HISTOGRAMS ============

# Popularity Distribution
ggplot(spotify, aes(x = popularity)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(title = "Distribution of Popularity",
       x = "Popularity",
       y = "Count") +
  theme_minimal()

# Danceability Distribution
ggplot(spotify, aes(x = danceability)) +
  geom_histogram(bins = 30, fill = "darkgreen", color = "black") +
  labs(title = "Distribution of Danceability",
       x = "Danceability",
       y = "Count") +
  theme_minimal()

# Energy Distribution
ggplot(spotify, aes(x = energy)) +
  geom_histogram(bins = 30, fill = "orange", color = "black") +
  labs(title = "Distribution of Energy",
       x = "Energy",
       y = "Count") +
  theme_minimal()

# ============ BOXPLOTS FOR OUTLIER CHECKING ============
spotify_long <- spotify %>%
  select(acousticness, danceability, energy,
         instrumentalness, liveness, speechiness, valence) %>%
  pivot_longer(cols = everything(), names_to = "feature", values_to = "value")

ggplot(spotify_long, aes(x = feature, y = value)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Boxplot of Audio Features",
       x = "Feature",
       y = "Value") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ============ GENRE DISTRIBUTION ============
genre_count <- spotify %>%
  count(genre, sort = TRUE)

head(genre_count, 10)

ggplot(genre_count, aes(x = reorder(genre, n), y = n)) +
  geom_bar(stat = "identity", fill = "darkcyan") +
  coord_flip() +
  labs(title = "Number of Songs by Genre",
       x = "Genre",
       y = "Count") +
  theme_minimal()

# ============ TOP 10 GENRES ============
top10_genre <- spotify %>%
  count(genre, sort = TRUE) %>%
  slice_head(n = 10)

ggplot(top10_genre, aes(x = reorder(genre, n), y = n)) +
  geom_bar(stat = "identity", fill = "darkcyan") +
  coord_flip() +
  labs(title = "Top 10 Genres by Number of Songs",
       x = "Genre",
       y = "Count") +
  theme_minimal()

# ============ CORRELATION HEATMAP ============
numeric_data <- spotify %>%
  select(popularity, acousticness, danceability, duration_ms, energy,
         instrumentalness, liveness, loudness, speechiness, tempo, valence)

cor_matrix <- round(cor(numeric_data, use = "complete.obs"), 2)

cor_melt <- as.data.frame(cor_matrix) %>%
  tibble::rownames_to_column(var = "Var1") %>%
  pivot_longer(-Var1, names_to = "Var2", values_to = "value")

ggplot(cor_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = value), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
  labs(title = "Correlation Heatmap of Spotify Audio Features",
       x = "",
       y = "") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

# ============ AVERAGE FEATURES BY GENRE ============
genre_summary <- spotify %>%
  group_by(genre) %>%
  summarise(
    avg_popularity = mean(popularity, na.rm = TRUE),
    avg_danceability = mean(danceability, na.rm = TRUE),
    avg_energy = mean(energy, na.rm = TRUE),
    avg_valence = mean(valence, na.rm = TRUE)
  ) %>%
  arrange(desc(avg_popularity))

head(genre_summary, 10)

# Average Popularity by Genre
ggplot(genre_summary, aes(x = reorder(genre, avg_popularity), y = avg_popularity)) +
  geom_bar(stat = "identity", fill = "coral") +
  coord_flip() +
  labs(title = "Average Popularity by Genre",
       x = "Genre",
       y = "Average Popularity") +
  theme_minimal()

# ============ SCATTER PLOTS ============
# Danceability vs Popularity
ggplot(spotify, aes(x = danceability, y = popularity)) +
  geom_point(alpha = 0.1, color = "steelblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Danceability vs Popularity",
       x = "Danceability",
       y = "Popularity") +
  theme_minimal()

# Energy vs Popularity
ggplot(spotify, aes(x = energy, y = popularity)) +
  geom_point(alpha = 0.1, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Energy vs Popularity",
       x = "Energy",
       y = "Popularity") +
  theme_minimal()
# Convert numeric columns
numeric_cols <- c("popularity", "acousticness", "danceability", "duration_ms",
                  "energy", "instrumentalness", "liveness", "loudness",
                  "speechiness", "tempo", "valence")

spotify <- spotify %>%
  mutate(across(all_of(numeric_cols), ~ as.numeric(.)))

# Remove rows with NA in key columns
spotify <- spotify %>%
  drop_na(popularity, danceability, energy, genre)

# View basic structure
head(spotify)
str(spotify)
dim(spotify)
names(spotify)

# Missing values
colSums(is.na(spotify))

# Duplicate rows
sum(duplicated(spotify))

# Check unique genres
length(unique(spotify$genre))
unique(spotify$genre)

summary(spotify)

# Summary for selected key numeric features
spotify %>%
  select(popularity, acousticness, danceability, duration_ms, energy,
         instrumentalness, liveness, loudness, speechiness, tempo, valence) %>%
  summary()

# ------------POPULARITY DISTRIBUTION------------
ggplot(spotify, aes(x = popularity)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(title = "Distribution of Popularity",
       x = "Popularity",
       y = "Count") +
  theme_minimal()

# ----------------DANCEABILITY----------------
ggplot(spotify, aes(x = danceability)) +
  geom_histogram(bins = 30, fill = "darkgreen", color = "black") +
  labs(title = "Distribution of Danceability",
       x = "Danceability",
       y = "Count") +
  theme_minimal()

# --------------------ENERGY--------------------
ggplot(spotify, aes(x = energy)) +
  geom_histogram(bins = 30, fill = "orange", color = "black") +
  labs(title = "Distribution of Energy",
       x = "Energy",
       y = "Count") +
  theme_minimal()

# ------------BOXPLOTS FOR OUTLIER CHECKING-------------
spotify_long <- spotify %>%
  select(acousticness, danceability, energy,
         instrumentalness, liveness, speechiness, valence) %>%
  pivot_longer(cols = everything(), names_to = "feature", values_to = "value")

ggplot(spotify_long, aes(x = feature, y = value)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Boxplot of Audio Features (Normalized)",
       x = "Feature",
       y = "Value") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ----------------GENRE DISTRIBUTION-----------------
genre_count <- spotify %>%
  count(genre, sort = TRUE)

head(genre_count, 10)

ggplot(genre_count, aes(x = reorder(genre, n), y = n)) +
  geom_bar(stat = "identity", fill = "darkcyan") +
  coord_flip() +
  labs(title = "Number of Songs by Genre",
       x = "Genre",
       y = "Count") +
  theme_minimal()

# -----------------TOP 10 GENRE---------------
top10_genre <- spotify %>%
  count(genre, sort = TRUE) %>%
  slice_head(n = 10)

ggplot(top10_genre, aes(x = reorder(genre, n), y = n)) +
  geom_bar(stat = "identity", fill = "darkcyan") +
  coord_flip() +
  labs(title = "Top 10 Genres by Number of Songs",
       x = "Genre",
       y = "Count") +
  theme_minimal()

# -------------CORRELATION HEATMAP-----------------
# Select only numeric columns
numeric_data <- spotify %>%
  select(popularity, acousticness, danceability, duration_ms, energy,
         instrumentalness, liveness, loudness, speechiness, tempo, valence)

# Correlation matrix
cor_matrix <- round(cor(numeric_data, use = "complete.obs"), 2)

# Convert matrix to long format
cor_melt <- as.data.frame(cor_matrix) %>%
  tibble::rownames_to_column(var = "Var1") %>%
  pivot_longer(-Var1, names_to = "Var2", values_to = "value")

# Plot heatmap with values inside boxes
ggplot(cor_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = value), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
  labs(title = "Correlation Heatmap of Spotify Audio Features",
       x = "",
       y = "") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

# ----------------COMPARE FEATURES BY GENRE-------------------
# AVERAGE FEATURE VALUES BY GENRE
genre_summary <- spotify %>%
  group_by(genre) %>%
  summarise(
    avg_popularity = mean(popularity, na.rm = TRUE),
    avg_danceability = mean(danceability, na.rm = TRUE),
    avg_energy = mean(energy, na.rm = TRUE),
    avg_valence = mean(valence, na.rm = TRUE)
  ) %>%
  arrange(desc(avg_popularity))

head(genre_summary, 10)

# -------------- PLOT AVERAGE POPULARITY BY GENRE--------------
ggplot(genre_summary, aes(x = reorder(genre, avg_popularity), y = avg_popularity)) +
  geom_bar(stat = "identity", fill = "coral") +
  coord_flip() +
  labs(title = "Average Popularity by Genre",
       x = "Genre",
       y = "Average Popularity") +
  theme_minimal()

# SCATTER PLOT DANCEABILITY VS POPULARITY
ggplot(spotify, aes(x = danceability, y = popularity)) +
  geom_point(alpha = 0.1, color = "steelblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Danceability vs Popularity",
       x = "Danceability",
       y = "Popularity") +
  theme_minimal()

# SCATTER PLOT ENERGY VS POPULARITY
ggplot(spotify, aes(x = energy, y = popularity)) +
  geom_point(alpha = 0.1, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Energy vs Popularity",
       x = "Energy",
       y = "Popularity") +
  theme_minimal()