rm(list=ls()) # removes all variables stored previously

# Load required libraries
library(ggplot2) # for plotting
library(dplyr) # for data manipulation
library(scales) # for formatting

# Set working directory
setwd("~/Desktop/Projects/R")

# load the Spotify dataset
data <- read.csv("spotify.csv", stringsAsFactors = FALSE)
head(data)

# basic data exploration
cat("Dataset shape:", nrow(data), "rows,", ncol(data), "columns\n")
cat("Column names:\n")
print(names(data))

# check for missing values
cat("\nMissing values per column:\n")
missing_summary <- sapply(data, function(x) sum(is.na(x)))
print(missing_summary)

# basic statistics for numeric columns
cat("\nBasic statistics for key numeric variables:\n")
numeric_cols <- c("streams", "bpm", "danceability_.", "valence_.", "energy_.", 
                  "acousticness_.", "instrumentalness_.", "liveness_.", "speechiness_.")
summary(data[numeric_cols])

# Data cleaning and transformation

# Clean the data for analysis
data_clean <- data %>%
  # Remove rows with missing key variables
  filter(!is.na(streams), !is.na(bpm), !is.na(danceability_.)) %>%
  # Create new useful variables
  mutate(
    # Convert streams to numeric (remove commas)
    streams_numeric = as.numeric(gsub(",", "", streams)),
    # Create decade categories
    decade = case_when(
      released_year < 2010 ~ "2000s",
      released_year < 2020 ~ "2010s", 
      TRUE ~ "2020s"
    ),
    # Create popularity categories based on streams
    popularity = case_when(
      streams_numeric < 100000000 ~ "Low",
      streams_numeric < 500000000 ~ "Medium",
      TRUE ~ "High"
    ),
    # Clean artist count
    artist_count_clean = ifelse(is.na(artist_count), 1, artist_count),
    # Create collaboration indicator
    is_collaboration = artist_count_clean > 1
  )

cat("After cleaning:", nrow(data_clean), "rows remain\n")

# statistical analysis

# Top artists by number of songs
top_artists <- data_clean %>%
  count(artist.s._name, sort = TRUE) %>%
  head(10)

cat("\nTop 10 artists by number of songs:\n")
print(top_artists)

# Most streamed songs
top_songs <- data_clean %>%
  arrange(desc(streams_numeric)) %>%
  select(track_name, artist.s._name, streams_numeric) %>%
  head(10)

cat("\nTop 10 most streamed songs:\n")
print(top_songs)

# Average audio features by decade
decade_features <- data_clean %>%
  group_by(decade) %>%
  summarise(
    avg_danceability = mean(danceability_., na.rm = TRUE),
    avg_energy = mean(energy_., na.rm = TRUE),
    avg_valence = mean(valence_., na.rm = TRUE),
    avg_acousticness = mean(acousticness_., na.rm = TRUE),
    .groups = 'drop'
  )

cat("\nAverage audio features by decade:\n")
print(decade_features)


# visualizations

# distribution of streams (histogram)
ggplot(data_clean, aes(x = streams_numeric/1000000)) +  # Convert to millions
  geom_histogram(bins = 30, fill = "#1DB954", color = "white", alpha = 0.7) +
  labs(title = "Distribution of Song Streams",
       x = "Streams (millions)",
       y = "Number of Songs") +
  theme_minimal() +
  scale_x_continuous(labels = comma_format())
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/streams_distribution.png", width = 8, height = 5, dpi = 300)

# songs by decade (bar chart)
decade_counts <- data_clean %>%
  count(decade)

ggplot(decade_counts, aes(x = decade, y = n)) +
  geom_col(fill = "#1DB954", alpha = 0.8) +
  geom_text(aes(label = n), vjust = -0.5, size = 4) +
  labs(title = "Number of Songs by Decade",
       x = "Decade",
       y = "Number of Songs") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/songs_by_decade.png", width = 8, height = 5, dpi = 300)

# danceability vs Energy scatter plot
ggplot(data_clean, aes(x = danceability_., y = energy_.)) +
  geom_point(alpha = 0.6, color = "#1DB954", size = 2) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Danceability vs Energy",
       x = "Danceability (%)",
       y = "Energy (%)") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/danceability_vs_energy.png", width = 8, height = 5, dpi = 300)

# top 10 most streamed songs (horizontal bar chart)
top_10_songs <- data_clean %>%
  arrange(desc(streams_numeric)) %>%
  head(10) %>%
  mutate(song_label = paste0(track_name, " - ", artist.s._name))

ggplot(top_10_songs, aes(x = reorder(song_label, streams_numeric), y = streams_numeric/1000000)) +
  geom_col(fill = "#1DB954", alpha = 0.8) +
  coord_flip() +
  labs(title = "Top 10 Most Streamed Songs",
       x = "Song",
       y = "Streams (millions)") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 8))
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/top_10_songs.png", width = 12, height = 8, dpi = 300)

# BPM distribution by decade (box plot)
ggplot(data_clean, aes(x = decade, y = bpm, fill = decade)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("2000s" = "#FF6B6B", "2010s" = "#4ECDC4", "2020s" = "#1DB954")) +
  labs(title = "BPM Distribution by Decade",
       x = "Decade",
       y = "Beats Per Minute (BPM)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/bpm_by_decade.png", width = 8, height = 5, dpi = 300)

# collaboration vs Solo songs (pie chart)
collab_data <- data_clean %>%
  count(is_collaboration) %>%
  mutate(percentage = n / sum(n) * 100,
         label = ifelse(is_collaboration, "Collaboration", "Solo"))

ggplot(collab_data, aes(x = "", y = percentage, fill = label)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  scale_fill_manual(values = c("Collaboration" = "#1DB954", "Solo" = "#FF6B6B")) +
  labs(title = "Solo vs Collaboration Songs",
       fill = "Song Type") +
  theme_void() +
  theme(legend.position = "bottom")
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/solo_vs_collaboration.png", width = 8, height = 6, dpi = 300)

# valence (mood) distribution
ggplot(data_clean, aes(x = valence_.)) +
  geom_histogram(bins = 30, fill = "#4ECDC4", color = "white", alpha = 0.7) +
  labs(title = "Distribution of Song Valence (Mood)",
       x = "Valence (%) - Higher = More Positive/Happy",
       y = "Number of Songs") +
  theme_minimal()
ggsave("/Users/viraldalal/Desktop/Projects/R/spotify_images/valence_distribution.png", width = 8, height = 5, dpi = 300)
