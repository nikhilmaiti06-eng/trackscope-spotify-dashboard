library(tidyverse)
library(janitor)
df <- read.csv("C:/Users/VICTUS/Downloads/dataset.csv")
df <- clean_names(df)
df <- df %>% select(-x)
view(df)

# 1. Popularity distribution
ggplot(df, aes(x = popularity)) +
  geom_histogram(binwidth = 5, fill = "blue", color = "white") +
  labs(title = "Popularity Distribution", x = "Popularity Score", y = "Number of Tracks")

# 2. Danceability distribution
ggplot(df, aes(x = danceability)) +
  geom_histogram(bins = 30, fill = "green", color = "white") +
  labs(title = "Danceability Distribution", x = "Danceability", y = "Number of Tracks")

# 3. Energy distribution
ggplot(df, aes(x = energy)) +
  geom_histogram(bins = 30, fill = "forestgreen", color = "white") +
  labs(title = "Energy Distribution", x = "Energy", y = "Number of Tracks")

# 4. Tempo distribution
ggplot(df, aes(x = tempo)) +
  geom_histogram(bins = 30, fill = "purple", color = "white") +
  labs(title = "Tempo Distribution", x = "Tempo (BPM)", y = "Number of Tracks")

# 5. Mode donut (Major vs Minor)
mode_df <- df %>%
  mutate(mode_label = ifelse(mode == 1, "Major", "Minor")) %>%
  count(mode_label) %>%
  mutate(fraction = n / sum(n),
         ymax = cumsum(fraction),
         ymin = c(0, head(ymax, -1)),
         label_pos = (ymax + ymin) / 2,
         label = paste0(round(fraction * 100, 1), "%"))

ggplot(mode_df, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = mode_label)) +
  geom_rect(color = "white") +
  geom_text(aes(x = 3.5, y = label_pos, label = label), size = 4.5, fontface = "bold") +
  coord_polar(theta = "y") +
  xlim(c(2, 4)) +
  theme_void() +
  labs(title = "Track Modality (Major vs Minor)", fill = "Mode") +
  scale_fill_brewer(palette = "Greens")

# 6. Explicit pie
exp_df <- df %>%
  mutate(explicit_label = ifelse(explicit, "Explicit", "Not Explicit")) %>%
  count(explicit_label) %>%
  mutate(fraction = n / sum(n),
         ypos = cumsum(fraction) - fraction / 2,
         label = paste0(round(fraction * 100, 1), "%"))

ggplot(exp_df, aes(x = "", y = fraction, fill = explicit_label)) +
  geom_col(width = 1, color = "white") +
  geom_text(aes(x = 1, y = ypos, label = label), size = 4.5, fontface = "bold") +
  coord_polar(theta = "y") +
  theme_void() +
  labs(title = "Share of Explicit Tracks", fill = "Explicit") +
  scale_fill_brewer(palette = "Greens")

# 7. Track count by key
ggplot(df, aes(x = factor(key))) +
  geom_bar(fill = "blue") +
  labs(title = "Track Count by Musical Key", x = "Key (Pitch Class)", y = "Number of Tracks")

# 8. Energy vs Loudness
ggplot(df, aes(x = loudness, y = energy)) +
  geom_point(alpha = 0.08, color = "forestgreen") +
  geom_smooth(method = "lm", color = "black", se = FALSE) +
  labs(title = "Energy vs. Loudness", x = "Loudness (dB)", y = "Energy")

# 9. Energy vs Acousticness
ggplot(df, aes(x = acousticness, y = energy)) +
  geom_point(alpha = 0.08, color = "tomato") +
  geom_smooth(method = "lm", color = "steelblue", se = FALSE) +
  labs(title = "Energy vs. Acousticness", x = "Acousticness", y = "Energy")

# 10. Danceability vs Valence
ggplot(df, aes(x = valence, y = danceability)) +
  geom_point(alpha = 0.08, color = "darkorange") +
  geom_smooth(method = "lm", color = "black", se = FALSE) +
  labs(title = "Danceability vs. Valence", x = "Valence (Musical Positiveness)", y = "Danceability")

# 11. Explicit vs Popularity
exp_pop_df <- df %>%
  mutate(explicit_label = ifelse(explicit, "Explicit", "Not Explicit")) %>%
  group_by(explicit_label) %>%
  summarise(avg_popularity = mean(popularity))

ggplot(exp_pop_df, aes(x = explicit_label, y = avg_popularity)) +
  geom_col(fill = "forestgreen", width = 0.5) +
  geom_text(aes(label = round(avg_popularity, 1)), vjust = -0.5, size = 4, fontface = "bold") +
  expand_limits(y = max(exp_pop_df$avg_popularity) * 1.3) +
  labs(title = "Average Popularity: Explicit vs Non-Explicit Tracks", x = "Track Type", y = "Avg Popularity")

# 12. Top 10 genres by average popularity
genre_pop_df <- df %>%
  group_by(track_genre) %>%
  summarise(avg_popularity = mean(popularity)) %>%
  arrange(desc(avg_popularity)) %>%
  slice_head(n = 10)

ggplot(genre_pop_df, aes(x = reorder(track_genre, avg_popularity), y = avg_popularity)) +
  geom_col(fill = "blue") +
  coord_flip() +
  labs(title = "Top 10 Genres by Average Popularity", x = NULL, y = "Avg Popularity")

# 13. Energy vs Loudness, split by Mode
ggplot(df, aes(x = loudness, y = energy, color = factor(mode, labels = c("Minor", "Major")))) +
  geom_point(alpha = 0.08) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Energy vs. Loudness, Split by Mode", x = "Loudness (dB)", y = "Energy", color = "Mode") +
  scale_color_brewer(palette = "Set1")

# 14. Avg Danceability & Energy, top 10 genres
feature_genre_df <- df %>%
  filter(track_genre %in% genre_pop_df$track_genre) %>%
  group_by(track_genre) %>%
  summarise(Danceability = mean(danceability), Energy = mean(energy)) %>%
  pivot_longer(cols = c(Danceability, Energy), names_to = "Feature", values_to = "Value")

ggplot(feature_genre_df, aes(x = track_genre, y = Value, fill = Feature)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Average Danceability and Energy, Top 10 Genres by Popularity", x = NULL, y = "Average Value", fill = "Feature") +
  scale_fill_manual(values=c("Danceability"="blue","Energy"="red"))

# 15. Popularity by Mode, split by Explicit
df_box <- df %>% mutate(mode_label = ifelse(mode == 1, "Major", "Minor"),
                        explicit_label = ifelse(explicit, "Explicit", "Not Explicit"))

ggplot(df_box, aes(x = mode_label, y = popularity, fill = mode_label)) +
  geom_boxplot(show.legend = FALSE, outlier.shape = NA) +
  facet_wrap(~ explicit_label) +
  scale_fill_manual(values = c("Major" = "forestgreen", "Minor" = "grey60")) +
  labs(title = "Popularity by Mode, Split by Explicit Content", x = NULL, y = "Popularity")