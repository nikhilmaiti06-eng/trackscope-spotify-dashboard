# =============================================================================
#  TrackScope  -  Spotify Audio Analytics Dashboard  (R Shiny)
# -----------------------------------------------------------------------------
#  HOW TO RUN
#    1. Put this file (app.R) and dataset.csv in the SAME folder.
#    2. Install packages once:
#         install.packages(c("shiny", "bslib", "plotly", "DT", "dplyr",
#                            "tidyr", "readr", "stringr", "scales"))
#    3. Open app.R in RStudio and click "Run App"  (or shiny::runApp()).
#
#  DATA: Kaggle "spotify-tracks-dataset" (maharshipandya) - 114,000 track-genre
#        records, 114 genres, audio features + popularity.
#
#  PANELS (they follow the Component 1 plan)
#    Overview            catalog KPIs, popularity, mood map, top genres/artists
#    Feature Explorer    correlation matrix (click a cell!) + relationship explorer
#    Genre Lab           genre ranking, genre DNA radar, data-driven genre map
#    Popularity Drivers  how much popularity can be explained, sweet spots
#    Vibe Finder         build-a-vibe playlist + "sound-alike" track discovery
#    Data                filtered table + CSV download + data notes
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(DT)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(scales)
})

# ---- 1. LOAD & PREPARE DATA (runs once at startup) --------------------------

DATA_FILE <- c("dataset.csv", file.path("data", "dataset.csv"))
DATA_FILE <- DATA_FILE[file.exists(DATA_FILE)][1]
if (is.na(DATA_FILE)) {
  stop("dataset.csv not found. Put it in the same folder as app.R (current folder: ",
       getwd(), ")")
}

raw <- read_csv(DATA_FILE, show_col_types = FALSE,
                col_types = cols(explicit = col_character(), .default = col_guess()))
if (names(raw)[1] %in% c("...1", "X", "", "Unnamed: 0")) raw <- raw[, -1]

KEYS <- c("C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B")

tracks <- raw %>%
  mutate(
    artists        = coalesce(artists, "Unknown"),
    album_name     = coalesce(album_name, "Unknown"),
    track_name     = coalesce(track_name, "Unknown"),
    explicit       = explicit %in% c("True", "TRUE", "true", "T"),
    explicit_lab   = if_else(explicit, "Explicit", "Clean"),
    mode_label     = if_else(mode == 1, "Major", "Minor"),
    key_name       = KEYS[key + 1],
    duration_min   = duration_ms / 60000,
    primary_artist = str_extract(artists, "^[^;]+"),
    # records that look like silence / placeholders / non-music
    suspect        = tempo == 0 | time_signature == 0 | duration_ms < 30000,
    mood = case_when(
      valence >= .5 & energy >= .5 ~ "Happy / Energetic",
      valence <  .5 & energy >= .5 ~ "Angry / Intense",
      valence >= .5 & energy <  .5 ~ "Peaceful / Chill",
      TRUE                         ~ "Sad / Melancholic"),
    tempo01 = pmin(pmax((tempo - 50) / 150, 0), 1),
    rid = row_number()
  )

VAR_LABELS <- c(popularity = "Popularity", danceability = "Danceability", energy = "Energy",
                loudness = "Loudness (dB)", speechiness = "Speechiness",
                acousticness = "Acousticness", instrumentalness = "Instrumentalness",
                liveness = "Liveness", valence = "Valence (positivity)",
                tempo = "Tempo (BPM)", duration_min = "Duration (min)")
SHORT_LABELS <- c(popularity = "Popularity", danceability = "Danceability", energy = "Energy",
                  loudness = "Loudness", speechiness = "Speechiness", acousticness = "Acousticness",
                  instrumentalness = "Instrumental", liveness = "Liveness", valence = "Valence",
                  tempo = "Tempo", duration_min = "Duration")
NUM_VARS    <- names(VAR_LABELS)
VAR_CHOICES <- setNames(NUM_VARS, unname(VAR_LABELS))
AUDIO9      <- c("danceability", "energy", "loudness", "speechiness", "acousticness",
                 "instrumentalness", "liveness", "valence", "tempo")
RADAR_LABELS <- c("Danceability", "Energy", "Loudness", "Speechiness", "Acousticness",
                  "Instrumental", "Liveness", "Valence", "Tempo")

clean <- tracks[!tracks$suspect, ]

# genre-level summary (used for the genre map and radar scaling)
genre_stats <- clean %>%
  group_by(track_genre) %>%
  summarise(n = n(), popularity = mean(popularity),
            across(all_of(AUDIO9), mean),
            explicit_share = mean(explicit), zero_pop = mean(popularity == 0),
            .groups = "drop")
GM_MIN <- apply(genre_stats[AUDIO9], 2, min)
GM_MAX <- apply(genre_stats[AUDIO9], 2, max)

# PCA of genres on their (standardised) average sound -> the "genre map"
Zg <- scale(as.matrix(genre_stats[AUDIO9]))
rownames(Zg) <- genre_stats$track_genre
pca <- prcomp(Zg)
sgn1 <- sign(pca$rotation["energy", 1])
sgn2 <- sign(pca$rotation["valence", 2])
genre_map <- tibble(track_genre = genre_stats$track_genre,
                    PC1 = pca$x[, 1] * sgn1, PC2 = pca$x[, 2] * sgn2,
                    popularity = genre_stats$popularity, n = genre_stats$n)
pc_var <- pca$sdev^2 / sum(pca$sdev^2)
pc_axis_title <- function(pc, sgn) {
  rot <- pca$rotation[, pc] * sgn
  neg <- paste(tolower(RADAR_LABELS[order(rot)][1:2]), collapse = " / ")
  pos <- paste(tolower(RADAR_LABELS[order(rot, decreasing = TRUE)][1:2]), collapse = " / ")
  sprintf("PC%d (%.0f%%): %s → %s", pc, 100 * pc_var[pc], neg, pos)
}

# z-scored audio matrix for "sound-alike" search (aligned with `tracks` rows)
ZM <- scale(as.matrix(tracks[AUDIO9]), center = attr(Zg, "scaled:center") * 0 + colMeans(clean[AUDIO9]),
            scale = apply(clean[AUDIO9], 2, sd))

# one row per unique track, most popular first (for search lists / KPIs)
uniq <- clean %>% arrange(desc(popularity)) %>% distinct(track_id, .keep_all = TRUE)
seed_choices <- setNames(uniq$track_id, paste0(uniq$track_name, " — ", uniq$primary_artist))
default_seed <- {
  i <- which(uniq$track_name == "Blinding Lights" & uniq$primary_artist == "The Weeknd")[1]
  uniq$track_id[if (is.na(i)) 1 else i]
}

CAT_POP       <- mean(uniq$popularity)
N_UNIQUE      <- nrow(uniq)
N_ALL_GENRES  <- n_distinct(tracks$track_genre)
ALL_GENRES    <- sort(unique(tracks$track_genre))

# ---- 2. THEME, COLOURS & PLOT HELPERS -----------------------------------------

GREEN <- "#1DB954"; PINK <- "#E8115B"; BLUE <- "#509BF5"; ORANGE <- "#F59B23"
PAL <- c(GREEN, BLUE, PINK, ORANGE, "#AF7DD6", "#2ED3C6", "#FF6437", "#E1E1E1", "#8D67AB", "#A0C15A")

theme <- bs_theme(
  version = 5, bg = "#121212", fg = "#EDEDED", primary = GREEN, secondary = "#2A2A2A",
  success = GREEN, base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif")
) %>% bs_add_rules("
  body { background: radial-gradient(1100px 520px at 8% -8%, #17301f 0%, #121212 58%) fixed; }
  .navbar { background:#0b0b0b !important; border-bottom:1px solid #1f1f1f; }
  .navbar-brand { font-weight:800; letter-spacing:.3px; }
  .brand-dot { display:inline-block; width:12px; height:12px; border-radius:50%; background:#1DB954; margin-right:8px; box-shadow:0 0 12px #1DB954; }
  .card { background:#181818; border:1px solid #262626; border-radius:14px; box-shadow:0 6px 20px rgba(0,0,0,.35); }
  .card-header { background:transparent; border-bottom:1px solid #262626; font-weight:600; letter-spacing:.2px; }
  .bslib-sidebar-layout > .sidebar { background:#0f0f0f; border-right:1px solid #1f1f1f; }
  .bslib-value-box { background:linear-gradient(135deg,#1e1e1e,#161616) !important; border:1px solid #2a2a2a; border-left:4px solid #1DB954; color:#fff !important; }
  .bslib-value-box .value-box-title { text-transform:uppercase; font-size:.7rem; letter-spacing:.09em; opacity:.7; }
  .bslib-value-box .value-box-value { font-weight:800; font-size:1.7rem; }
  .bslib-value-box .value-box-showcase, .bslib-value-box .value-box-showcase * { color:#1DB954 !important; fill:#1DB954 !important; }
  .bslib-value-box .value-box-showcase .fas, .bslib-value-box .value-box-showcase i { color:#1DB954 !important; background:none !important; -webkit-text-fill-color:#1DB954 !important; }
  .kpi-sub { font-size:.78rem; color:#9d9d9d; margin:0; }
  .insight { border-left:3px solid #1DB954; padding:.55rem .8rem; background:rgba(29,185,84,.09); border-radius:6px; font-size:.93rem; margin:.4rem 0; }
  .warn { border-left-color:#F59B23; background:rgba(245,155,35,.09); }
  .muted { color:#9a9a9a; font-size:.82rem; }
  .filter-head { font-size:.72rem; letter-spacing:.14em; color:#1DB954; font-weight:700; margin-bottom:.4rem; }
  .filter-summary { margin-top:.8rem; padding:.7rem; border-radius:10px; background:#181818; border:1px solid #262626; }
  .filter-summary .big { font-size:1.6rem; font-weight:800; color:#1DB954; line-height:1.1; }
  .mini-stat { background:#1f1f1f; border:1px solid #2a2a2a; border-radius:10px; padding:.45rem .7rem; text-align:center; }
  .mini-stat .v { font-size:1.25rem; font-weight:800; color:#fff; }
  .mini-stat .l { font-size:.7rem; text-transform:uppercase; letter-spacing:.08em; color:#9a9a9a; }
  .btn-preset { margin:0 .25rem .35rem 0; }
  table.cluster-table { font-size:.85rem; margin:0; }
  table.cluster-table td, table.cluster-table th { border-color:#262626 !important; vertical-align:middle; color:#dcdcdc; background:transparent; }
  .dot { display:inline-block; width:11px; height:11px; border-radius:50%; margin-right:6px; }
  table.dataTable, table.dataTable td, table.dataTable th { color:#e6e6e6 !important; background:transparent !important; border-color:#262626 !important; }
  table.dataTable tbody tr:hover { background:rgba(29,185,84,.10) !important; }
  .dataTables_wrapper .dataTables_info, .dataTables_wrapper .dataTables_length, .dataTables_wrapper .dataTables_filter, .dataTables_wrapper .dataTables_paginate { color:#bdbdbd !important; }
  .dataTables_wrapper .dataTables_paginate .paginate_button { color:#ddd !important; }
  .dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { background:#202020; color:#eee; border:1px solid #333; border-radius:6px; }
  .selectize-input, .selectize-dropdown { background:#1d1d1d !important; color:#eee !important; border-color:#333 !important; }
  .selectize-dropdown .active { background:#1DB954 !important; color:#000 !important; }
  .selectize-input.full, .selectize-input input { color:#eee !important; }
  .nav-tabs .nav-link.active { background:#181818 !important; color:#1DB954 !important; border-color:#262626 #262626 #181818 !important; }
  a { color:#1DB954; }
")

hex_rgba <- function(hex, a) {
  v <- col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", v[1], v[2], v[3], a)
}
fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")
esc     <- htmltools::htmlEscape
spot_link <- function(id) sprintf('<a href="https://open.spotify.com/track/%s" target="_blank">Open&nbsp;&#9654;</a>', id)

AX <- list(gridcolor = "rgba(255,255,255,0.07)", zerolinecolor = "rgba(255,255,255,0.15)",
           linecolor = "rgba(255,255,255,0.15)")
ax <- function(title = "", ...) {
  a <- c(AX, list(...))
  if (!is.null(title)) a$title <- list(text = title)
  a
}
dark_plot <- function(p, ...) {
  p %>%
    layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           font = list(color = "#D0D0D0", size = 12),
           margin = list(l = 55, r = 20, t = 25, b = 55), ...) %>%
    config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

radar_plot <- function(profiles, labels) {
  p <- plot_ly(type = "scatterpolar")
  i <- 0
  for (nm in names(profiles)) {
    i <- i + 1
    v <- as.numeric(profiles[[nm]])
    p <- add_trace(p, r = c(v, v[1]), theta = c(labels, labels[1]), name = nm,
                   mode = "lines+markers", fill = "toself",
                   line = list(color = PAL[i], width = 2), fillcolor = hex_rgba(PAL[i], .22),
                   marker = list(color = PAL[i], size = 5),
                   hovertemplate = "%{theta}: %{r:.2f}<extra>%{fullData.name}</extra>")
  }
  p %>%
    layout(polar = list(bgcolor = "rgba(0,0,0,0)",
                        radialaxis = list(range = c(0, 1), showticklabels = FALSE,
                                          gridcolor = "rgba(255,255,255,.12)", linecolor = "rgba(255,255,255,.12)"),
                        angularaxis = list(gridcolor = "rgba(255,255,255,.12)", linecolor = "rgba(255,255,255,.2)",
                                           tickfont = list(size = 11, color = "#d8d8d8"))),
           legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08),
           paper_bgcolor = "rgba(0,0,0,0)", font = list(color = "#D0D0D0"),
           margin = list(l = 55, r = 55, t = 25, b = 45)) %>%
    config(displaylogo = FALSE, displayModeBar = FALSE)
}

# 2-D histogram computed in R (fast: sends a small grid to the browser, not 114k points)
bin2d <- function(x, y, nb = 40, xr = range(x), yr = range(y)) {
  if (diff(xr) == 0) xr <- xr + c(-.5, .5)
  if (diff(yr) == 0) yr <- yr + c(-.5, .5)
  xb <- seq(xr[1], xr[2], length.out = nb + 1)
  yb <- seq(yr[1], yr[2], length.out = nb + 1)
  ok <- x >= xr[1] & x <= xr[2] & y >= yr[1] & y <= yr[2]
  ix <- pmin(findInterval(x[ok], xb, rightmost.closed = TRUE), nb)
  iy <- pmin(findInterval(y[ok], yb, rightmost.closed = TRUE), nb)
  cnt <- tabulate(ix + (iy - 1L) * nb, nbins = nb * nb)
  z <- t(matrix(cnt, nb, nb))
  z[z == 0] <- NA
  list(x = (xb[-1] + xb[-(nb + 1)]) / 2, y = (yb[-1] + yb[-(nb + 1)]) / 2, z = z)
}
DENSITY_SCALE <- list(c(0, "#0c2a18"), c(0.25, "#0e5a2c"), c(0.6, "#1DB954"), c(1, "#c8ffd9"))

# random tie-breaking quantile groups (avoids bias when many tracks share a value)
rand_ntile <- function(x, n = 10) {
  o <- sample.int(length(x))
  r <- integer(length(x))
  r[o] <- ntile(x[o], n)
  r
}

need_rows <- function(d, n = 30) {
  validate(need(nrow(d) >= n, "Too few tracks match the current filters — try loosening them in the sidebar."))
}

mini_stat <- function(value, label) div(class = "mini-stat", div(class = "v", value), div(class = "l", label))

# ---- 3. USER INTERFACE -----------------------------------------------------------

RANK_METRICS <- c("Average popularity" = "popularity", "Number of tracks" = "n",
                  "Share of explicit tracks" = "explicit_share",
                  "Share with popularity 0" = "zero_pop",
                  "Avg danceability" = "danceability", "Avg energy" = "energy",
                  "Avg valence (positivity)" = "valence", "Avg acousticness" = "acousticness",
                  "Avg instrumentalness" = "instrumentalness", "Avg speechiness" = "speechiness",
                  "Avg liveness" = "liveness", "Avg loudness (dB)" = "loudness",
                  "Avg tempo (BPM)" = "tempo", "Avg duration (min)" = "duration_min")

PRESETS <- list(
  "Workout"       = c(energy = .90, valence = .65, danceability = .70, acousticness = .05, instrumentalness = 0,   tempo = 140),
  "Deep focus"    = c(energy = .30, valence = .25, danceability = .40, acousticness = .60, instrumentalness = .85, tempo = 100),
  "Party"         = c(energy = .85, valence = .80, danceability = .85, acousticness = .10, instrumentalness = 0,   tempo = 124),
  "Chill evening" = c(energy = .35, valence = .50, danceability = .55, acousticness = .65, instrumentalness = .05, tempo = 95),
  "Sad hours"     = c(energy = .25, valence = .15, danceability = .35, acousticness = .70, instrumentalness = 0,   tempo = 78),
  "Road trip"     = c(energy = .75, valence = .70, danceability = .60, acousticness = .20, instrumentalness = 0,   tempo = 120)
)
preset_id <- function(nm) paste0("preset_", make.names(nm))

filters <- sidebar(
  width = 300, open = "desktop",
  div(class = "filter-head", "FILTERS · APPLY TO EVERY PANEL"),
  selectizeInput("genres", "Genres", choices = ALL_GENRES, multiple = TRUE,
                 options = list(placeholder = paste("All", N_ALL_GENRES, "genres"), plugins = list("remove_button"))),
  sliderInput("pop_range", "Popularity", min = 0, max = 100, value = c(0, 100), step = 1),
  radioButtons("explicit", "Explicit content",
               c("All" = "all", "Explicit only" = "explicit", "Clean only" = "clean"), inline = TRUE),
  radioButtons("mode_f", "Mode",
               c("All" = "all", "Major" = "Major", "Minor" = "Minor"), inline = TRUE),
  sliderInput("tempo_range", "Tempo (BPM)", min = 0, max = 250, value = c(0, 250), step = 5),
  checkboxInput("drop_zero", "Hide tracks with popularity = 0", FALSE),
  checkboxInput("drop_suspect", "Exclude suspect records (silence / no tempo)", TRUE),
  actionButton("reset", "Reset filters", class = "btn-outline-success btn-sm"),
  uiOutput("filter_summary")
)

ui <- page_navbar(
  title = tags$span(tags$span(class = "brand-dot"), "TrackScope"),
  window_title = "TrackScope - Spotify audio analytics",
  theme = theme, sidebar = filters, fillable = FALSE, id = "main_nav",

  # ---------------------------------------------------------------- Overview
  nav_panel("Overview", icon = icon("chart-pie"),
    uiOutput("kpis"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Popularity distribution"), plotlyOutput("pop_hist", height = "300px")),
      card(card_header("Mood map — energy × valence"), plotlyOutput("mood_map", height = "300px"))
    ),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Top 10 genres by average popularity"), plotlyOutput("top_genres", height = "340px")),
      card(card_header("Top 10 artists by average popularity"),
           sliderInput("min_artist_tracks", "Minimum tracks per artist", 1, 30, 8, width = "100%"),
           plotlyOutput("top_artists", height = "280px"))
    )
  ),

  # -------------------------------------------------------- Feature Explorer
  nav_panel("Feature Explorer", icon = icon("diagram-project"),
    layout_columns(col_widths = c(5, 7),
      card(card_header("Correlation matrix — click any cell to explore that pair"),
           plotlyOutput("corr_plot", height = "470px")),
      card(card_header("Relationship explorer"),
        layout_columns(col_widths = c(4, 4, 4),
          selectInput("xvar", "X axis", VAR_CHOICES, "loudness"),
          selectInput("yvar", "Y axis", VAR_CHOICES, "energy"),
          selectInput("colorby", "Colour by (scatter)",
                      c("None" = "none", "Mode" = "mode_label", "Explicit" = "explicit_lab", "Mood" = "mood"))),
        layout_columns(col_widths = c(5, 4, 3),
          radioButtons("plot_type", NULL, c("Density (all tracks)" = "density", "Scatter (sample)" = "scatter"), inline = FALSE),
          sliderInput("n_sample", "Sample size", 2000, 30000, 12000, step = 1000),
          checkboxInput("show_trend", "Trend line", TRUE)),
        plotlyOutput("pair_plot", height = "320px"),
        uiOutput("pair_stats")
      )
    ),
    card(card_header("Compare a feature across groups"),
      layout_columns(col_widths = c(4, 4, 4),
        selectInput("box_var", "Feature", VAR_CHOICES, "popularity"),
        selectInput("box_group", "Group by",
                    c("Mode" = "mode_label", "Explicit" = "explicit_lab", "Mood" = "mood",
                      "Musical key" = "key_name", "Time signature" = "time_signature")),
        div()),
      plotlyOutput("box_plot", height = "320px"))
  ),

  # --------------------------------------------------------------- Genre Lab
  nav_panel("Genre Lab", icon = icon("guitar"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Genre ranking"),
        layout_columns(col_widths = c(5, 4, 3),
          selectInput("rank_metric", "Metric", RANK_METRICS, "popularity"),
          sliderInput("rank_n", "How many", 5, 30, 12, step = 1),
          radioButtons("rank_dir", "Order", c("Highest" = "desc", "Lowest" = "asc"))),
        plotlyOutput("rank_plot", height = "400px"),
        div(class = "muted", "Genres picked in Genre DNA are highlighted in pink.")),
      card(card_header("Genre DNA — compare up to 4 genres"),
        selectizeInput("radar_genres", NULL, choices = ALL_GENRES,
                       selected = c("k-pop", "classical", "hardstyle", "sad"), multiple = TRUE, width = "100%",
                       options = list(maxItems = 4, plugins = list("remove_button"))),
        plotlyOutput("radar_plot", height = "400px"),
        div(class = "muted", "Each axis is scaled across genres: 0 = the genre with the lowest average, 1 = the highest."))
    ),
    card(card_header("Genre map — every genre placed by how it sounds"),
      layout_columns(col_widths = c(3, 9),
        div(sliderInput("k", "Number of genre families", 3, 10, 6, step = 1),
            div(class = "muted", "Genres are grouped by k-means on their average sound. Bubble size = average popularity. Built from the full catalogue (filters don’t change it); genres you filter to or compare are labelled."),
            br(), uiOutput("cluster_table")),
        plotlyOutput("map_plot", height = "560px")))
  ),

  # ------------------------------------------------------ Popularity Drivers
  nav_panel("Popularity Drivers", icon = icon("bullseye"),
    uiOutput("drivers_headline"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("How much of popularity can we explain?"),
           plotlyOutput("r2_plot", height = "300px"),
           div(class = "muted", "R² = share of the variation in popularity that a linear model can explain (0% = nothing, 100% = everything). Models are refit on the tracks matching your filters.")),
      card(card_header("Sweet-spot curves"),
        layout_columns(col_widths = c(6, 6),
          selectInput("sweet_var", "Feature", VAR_CHOICES[VAR_CHOICES != "popularity"], "danceability"),
          checkboxInput("sweet_adj", "Compare within the same genre", FALSE)),
        plotlyOutput("sweet_plot", height = "270px"),
        div(class = "muted", "Tracks are split into 10 equal groups (deciles) by the feature; the line is the average popularity of each group (band = 95% CI)."))
    ),
    layout_columns(col_widths = c(5, 7),
      card(card_header("The explicit-content question"), plotlyOutput("explicit_plot", height = "310px"),
           div(class = "muted", "“Within the same genre” compares explicit and clean tracks only against others in their own genre.")),
      card(card_header("Popularity landscape — two features at once"),
        layout_columns(col_widths = c(6, 6),
          selectInput("land_x", "X feature", VAR_CHOICES[VAR_CHOICES != "popularity"], "danceability"),
          selectInput("land_y", "Y feature", VAR_CHOICES[VAR_CHOICES != "popularity"], "energy")),
        plotlyOutput("land_plot", height = "320px"),
        div(class = "muted", "Green = above the average popularity of the selection, pink = below. Cells are decile × decile."))
    )
  ),

  # -------------------------------------------------------------- Vibe Finder
  nav_panel("Vibe Finder", icon = icon("wand-magic-sparkles"),
    navset_card_tab(
      nav_panel("Build a vibe",
        layout_columns(col_widths = c(4, 8),
          div(
            div(class = "muted", "Start from a mood preset, then fine-tune:"),
            div(lapply(names(PRESETS), function(nm)
              actionButton(preset_id(nm), nm, class = "btn-outline-success btn-sm btn-preset"))),
            sliderInput("v_energy", "Energy", 0, 1, .7, step = .05),
            sliderInput("v_valence", "Valence (positivity)", 0, 1, .6, step = .05),
            sliderInput("v_dance", "Danceability", 0, 1, .6, step = .05),
            sliderInput("v_acoustic", "Acousticness", 0, 1, .2, step = .05),
            sliderInput("v_instr", "Instrumentalness", 0, 1, 0, step = .05),
            sliderInput("v_tempo", "Tempo (BPM)", 60, 200, 120, step = 1),
            sliderInput("vibe_minpop", "Prefer well-known tracks (min popularity)", 0, 90, 30, step = 5),
            sliderInput("vibe_n", "Playlist length", 5, 50, 20, step = 5)),
          div(plotlyOutput("vibe_radar", height = "300px"),
              div(class = "muted", "Target vibe vs. the average of the tracks found."),
              DTOutput("vibe_tbl")))
      ),
      nav_panel("Sound-alikes",
        layout_columns(col_widths = c(4, 8),
          div(
            selectizeInput("seed_track", "Pick a track (search by song or artist)", choices = NULL, width = "100%",
                           options = list(placeholder = "Type to search 89,000+ tracks...", maxOptions = 25)),
            actionButton("surprise", "Surprise me", icon = icon("dice"), class = "btn-outline-success btn-sm"),
            br(), br(),
            checkboxInput("sa_other_genre", "Look outside the seed’s genre(s)", TRUE),
            checkboxInput("sa_skip_artist", "Skip tracks by the same artist", TRUE),
            sliderInput("sa_minpop", "Min popularity", 0, 90, 20, step = 5),
            sliderInput("sa_n", "How many matches", 5, 30, 12, step = 1),
            uiOutput("seed_card")),
          div(plotlyOutput("sa_radar", height = "300px"),
              div(class = "muted", "Seed track vs. the average of its closest matches. Similarity is distance in 9-feature audio space, relative to a typical track."),
              DTOutput("sa_tbl")))
      )
    )
  ),

  # --------------------------------------------------------------------- Data
  nav_panel("Data", icon = icon("table"),
    layout_columns(col_widths = c(8, 4),
      card(card_header(span("Filtered tracks"), downloadButton("dl", "Download CSV", class = "btn-success btn-sm float-end")),
           DTOutput("data_tbl")),
      card(card_header("Data notes"), uiOutput("data_notes")))
  ),

  nav_spacer(),
  nav_item(actionLink("about", "About", icon = icon("circle-info")))
)

# ---- 4. SERVER --------------------------------------------------------------------

server <- function(input, output, session) {

  # ----- global filters ---------------------------------------------------------
  filtered <- reactive({
    req(input$pop_range, input$tempo_range, input$explicit, input$mode_f)
    d <- tracks
    if (isTRUE(input$drop_suspect)) d <- d[!d$suspect, ]
    if (isTRUE(input$drop_zero))    d <- d[d$popularity > 0, ]
    if (length(input$genres))       d <- d[d$track_genre %in% input$genres, ]
    d <- d[d$popularity >= input$pop_range[1] & d$popularity <= input$pop_range[2] &
           d$tempo >= input$tempo_range[1] & d$tempo <= input$tempo_range[2], ]
    if (input$explicit == "explicit") d <- d[d$explicit, ]
    if (input$explicit == "clean")    d <- d[!d$explicit, ]
    if (input$mode_f != "all")        d <- d[d$mode_label == input$mode_f, ]
    d
  }) %>% debounce(250)

  unique_tracks <- reactive({
    d <- filtered()
    d[!duplicated(d$track_id), ]
  })

  observeEvent(input$reset, {
    updateSelectizeInput(session, "genres", selected = character(0))
    updateSliderInput(session, "pop_range", value = c(0, 100))
    updateSliderInput(session, "tempo_range", value = c(0, 250))
    updateRadioButtons(session, "explicit", selected = "all")
    updateRadioButtons(session, "mode_f", selected = "all")
    updateCheckboxInput(session, "drop_zero", value = FALSE)
    updateCheckboxInput(session, "drop_suspect", value = TRUE)
  })

  output$filter_summary <- renderUI({
    d <- filtered()
    div(class = "filter-summary",
        div(class = "big", fmt_int(n_distinct(d$track_id))),
        div(class = "muted", "unique tracks match"),
        div(class = "muted", sprintf("%s records · %d genres", fmt_int(nrow(d)), n_distinct(d$track_genre))))
  })

  observeEvent(input$about, {
    showModal(modalDialog(
      title = "About TrackScope", easyClose = TRUE, footer = modalButton("Close"),
      p("An interactive companion to the Component 1 analysis of Spotify’s track catalogue (Kaggle: spotify-tracks-dataset). It turns the exploratory findings into a tool: filter the catalogue, explore relationships between audio features, compare genres, test what drives popularity and discover tracks by vibe."),
      tags$ul(
        tags$li(strong("Overview"), " - headline numbers, popularity, mood map, top genres and artists."),
        tags$li(strong("Feature Explorer"), " - correlation matrix and any-vs-any feature relationships."),
        tags$li(strong("Genre Lab"), " - rank genres, compare their audio DNA, see the data-driven genre map."),
        tags$li(strong("Popularity Drivers"), " - how much of popularity is explainable, sweet spots, explicit effect."),
        tags$li(strong("Vibe Finder"), " - build a playlist from a mood, or find sound-alikes of any track.")),
      p(class = "muted", "Course project. Not affiliated with or endorsed by Spotify. Audio features are Spotify’s own estimates.")))
  })

  # ----- OVERVIEW ----------------------------------------------------------------
  output$kpis <- renderUI({
    d <- filtered(); need_rows(d, 1)
    u <- unique_tracks()
    secs <- round(mean(u$duration_min) * 60)
    kp <- function(title, value, sub, ic) {
      value_box(title = title, value = value, p(sub, class = "kpi-sub"), showcase = icon(ic), class = "kpi")
    }
    layout_column_wrap(width = "170px", fill = FALSE,
      kp("Unique tracks", fmt_int(nrow(u)), sprintf("of %s in the catalogue", fmt_int(N_UNIQUE)), "music"),
      kp("Genres", n_distinct(d$track_genre), sprintf("of %d", N_ALL_GENRES), "layer-group"),
      kp("Artists", fmt_int(n_distinct(u$primary_artist)), "primary artists", "microphone"),
      kp("Avg popularity", sprintf("%.1f", mean(u$popularity)), if (abs(mean(u$popularity) - CAT_POP) < 0.05) "= catalogue average" else sprintf("%+.1f vs catalogue", mean(u$popularity) - CAT_POP), "fire"),
      kp("Explicit", percent(mean(u$explicit), accuracy = 0.1), "of tracks", "circle-exclamation"),
      kp("Avg length", sprintf("%d:%02d", secs %/% 60, secs %% 60), sprintf("%.0f BPM avg tempo", mean(u$tempo)), "clock")
    )
  })

  output$pop_hist <- renderPlotly({
    u <- unique_tracks(); need_rows(u)
    cnt <- tabulate(u$popularity + 1L, nbins = 101)
    z <- mean(u$popularity == 0)
    plot_ly(x = 0:100, y = cnt, type = "bar", marker = list(color = c(ORANGE, rep(GREEN, 100))),
            hovertemplate = "Popularity %{x}<br>%{y:,} tracks<extra></extra>") %>%
      dark_plot(xaxis = ax("Popularity score"), yaxis = ax("Tracks"),
                annotations = list(list(text = sprintf("%.0f%% of tracks have popularity 0", 100 * z),
                                        x = 1, y = 1, xref = "paper", yref = "paper", xanchor = "right",
                                        showarrow = FALSE, font = list(color = ORANGE, size = 12))))
  })

  output$mood_map <- renderPlotly({
    d <- filtered(); need_rows(d)
    sh <- prop.table(table(factor(d$mood, levels = c("Happy / Energetic", "Angry / Intense", "Peaceful / Chill", "Sad / Melancholic"))))
    b <- bin2d(d$valence, d$energy, 40, c(0, 1), c(0, 1))
    corner <- function(x, y, xa, ya, m) list(x = x, y = y, text = sprintf("%s<br><b>%.0f%%</b>", m, 100 * sh[[m]]),
                                             xanchor = xa, yanchor = ya, showarrow = FALSE, font = list(color = "#fff", size = 12))
    ln <- function(x0, x1, y0, y1) list(type = "line", x0 = x0, x1 = x1, y0 = y0, y1 = y1,
                                        line = list(color = "rgba(255,255,255,.4)", dash = "dot"))
    plot_ly(x = b$x, y = b$y, z = b$z, type = "heatmap", colorscale = DENSITY_SCALE, showscale = FALSE,
            hovertemplate = "~%{z:,} tracks<extra></extra>") %>%
      dark_plot(xaxis = ax("Valence  (sad → happy)", range = c(0, 1)),
                yaxis = ax("Energy  (calm → intense)", range = c(0, 1)),
                shapes = list(ln(.5, .5, 0, 1), ln(0, 1, .5, .5)),
                annotations = list(corner(.99, .99, "right", "top", "Happy / Energetic"),
                                   corner(.01, .99, "left", "top", "Angry / Intense"),
                                   corner(.99, .01, "right", "bottom", "Peaceful / Chill"),
                                   corner(.01, .01, "left", "bottom", "Sad / Melancholic")))
  })

  hbar <- function(df, xcol, ycol, color, xtitle, txt, hover) {
    df[[ycol]] <- factor(df[[ycol]], levels = rev(df[[ycol]]))
    plot_ly(df, x = df[[xcol]], y = df[[ycol]], type = "bar", orientation = "h", marker = list(color = color),
            text = txt, textposition = "outside", cliponaxis = FALSE, hovertext = hover, hoverinfo = "text") %>%
      dark_plot(xaxis = ax(xtitle), yaxis = ax(), margin = list(l = 130, r = 50, t = 10, b = 50))
  }

  output$top_genres <- renderPlotly({
    d <- filtered(); need_rows(d)
    g <- d %>% group_by(track_genre) %>% summarise(n = n(), avg = mean(popularity), .groups = "drop") %>%
      filter(n >= 20) %>% slice_max(avg, n = 10, with_ties = FALSE)
    validate(need(nrow(g) > 0, "No genre has enough tracks under the current filters."))
    hbar(g, "avg", "track_genre", GREEN, "Average popularity", sprintf("%.1f", g$avg),
         sprintf("<b>%s</b><br>Avg popularity %.1f<br>%s tracks", g$track_genre, g$avg, fmt_int(g$n)))
  })

  output$top_artists <- renderPlotly({
    u <- unique_tracks(); need_rows(u)
    a <- u %>% group_by(primary_artist) %>% summarise(n = n(), avg = mean(popularity), .groups = "drop") %>%
      filter(n >= input$min_artist_tracks) %>% slice_max(avg, n = 10, with_ties = FALSE)
    validate(need(nrow(a) > 0, "No artist has that many tracks under the current filters — lower the minimum."))
    hbar(a, "avg", "primary_artist", BLUE, "Average popularity", sprintf("%.1f", a$avg),
         sprintf("<b>%s</b><br>Avg popularity %.1f<br>%d tracks", esc(a$primary_artist), a$avg, a$n))
  })

  # ----- FEATURE EXPLORER -------------------------------------------------------------
  output$corr_plot <- renderPlotly({
    d <- filtered(); need_rows(d, 50)
    cm <- suppressWarnings(cor(d[NUM_VARS], use = "pairwise.complete.obs"))
    cm[is.na(cm)] <- 0
    lab <- unname(SHORT_LABELS[NUM_VARS])
    g <- expand.grid(i = seq_along(lab), j = seq_along(lab))
    ann <- lapply(seq_len(nrow(g)), function(k) {
      v <- cm[g$j[k], g$i[k]]
      list(x = lab[g$i[k]], y = lab[g$j[k]], text = sprintf("%.2f", v), showarrow = FALSE,
           font = list(size = 10, color = if (abs(v) > .55) "#ffffff" else "#cfcfcf"))
    })
    plot_ly(x = lab, y = lab, z = cm, type = "heatmap", source = "corr", zmin = -1, zmax = 1,
            colorscale = list(c(0, PINK), c(0.5, "#202020"), c(1, GREEN)),
            colorbar = list(thickness = 10, len = .8, tickfont = list(color = "#bbb")),
            hovertemplate = "%{y} × %{x}<br>r = %{z:.2f}<extra></extra>") %>%
      dark_plot(xaxis = ax(tickangle = -40, categoryorder = "array", categoryarray = lab),
                yaxis = ax(autorange = "reversed", categoryorder = "array", categoryarray = lab),
                annotations = ann, margin = list(l = 85, r = 10, t = 10, b = 85)) %>%
      event_register("plotly_click")
  })

  observeEvent(event_data("plotly_click", source = "corr"), {
    ev <- event_data("plotly_click", source = "corr")
    if (is.null(ev) || is.null(ev$x) || is.null(ev$y)) return()
    pick <- function(v) {
      if (is.character(v)) NUM_VARS[match(v, SHORT_LABELS[NUM_VARS])]
      else NUM_VARS[as.integer(round(v)) + 1L]
    }
    xv <- pick(ev$x[[1]]); yv <- pick(ev$y[[1]])
    if (is.na(xv) || is.na(yv) || xv == yv) return()
    updateSelectInput(session, "xvar", selected = xv)
    updateSelectInput(session, "yvar", selected = yv)
    showNotification(sprintf("Loaded: %s vs %s", VAR_LABELS[[xv]], VAR_LABELS[[yv]]), duration = 2.5, type = "message")
  })

  output$pair_plot <- renderPlotly({
    d <- filtered(); need_rows(d, 50)
    xv <- input$xvar; yv <- input$yvar
    validate(need(xv != yv, "Pick two different features."))
    x <- d[[xv]]; y <- d[[yv]]
    xr <- as.numeric(quantile(x, c(.002, .998))); yr <- as.numeric(quantile(y, c(.002, .998)))
    if (input$plot_type == "density") {
      b <- bin2d(x, y, 50, xr, yr)
      p <- plot_ly(x = b$x, y = b$y, z = b$z, type = "heatmap", colorscale = DENSITY_SCALE, showscale = FALSE,
                   hovertemplate = "~%{z:,} tracks<extra></extra>")
    } else {
      set.seed(1)
      s <- d[sample.int(nrow(d), min(input$n_sample, nrow(d))), ]
      if (input$colorby == "none") {
        p <- plot_ly(x = s[[xv]], y = s[[yv]], type = "scattergl", mode = "markers",
                     marker = list(color = GREEN, size = 4, opacity = .35), hoverinfo = "skip")
      } else {
        p <- plot_ly(x = s[[xv]], y = s[[yv]], color = as.factor(s[[input$colorby]]), colors = PAL,
                     type = "scattergl", mode = "markers", marker = list(size = 4, opacity = .4), hoverinfo = "skip")
      }
    }
    if (isTRUE(input$show_trend)) {
      fit <- lm(y ~ x)
      p <- add_lines(p, x = xr, y = coef(fit)[1] + coef(fit)[2] * xr, inherit = FALSE, showlegend = FALSE,
                     line = list(color = PINK, width = 3), hoverinfo = "skip")
    }
    dark_plot(p, xaxis = ax(VAR_LABELS[[xv]], range = xr), yaxis = ax(VAR_LABELS[[yv]], range = yr),
              legend = list(orientation = "h", y = 1.12))
  })

  output$pair_stats <- renderUI({
    d <- filtered(); need_rows(d, 50)
    xv <- input$xvar; yv <- input$yvar
    req(xv != yv)
    r   <- suppressWarnings(cor(d[[xv]], d[[yv]]))
    validate(need(!is.na(r), "These features don’t vary enough under the current filters."))
    rho <- suppressWarnings(cor(d[[xv]], d[[yv]], method = "spearman"))
    sl  <- unname(coef(lm(d[[yv]] ~ d[[xv]]))[2])
    strength <- as.character(cut(abs(r), c(-Inf, .1, .3, .5, .7, Inf),
                                 labels = c("negligible", "weak", "moderate", "strong", "very strong")))
    xl <- tolower(VAR_LABELS[[xv]]); yl <- tolower(VAR_LABELS[[yv]])
    txt <- if (abs(r) < .1) {
      sprintf("No meaningful linear relationship between %s and %s (r = %+.2f).", xl, yl, r)
    } else {
      sprintf("A %s %s relationship (r = %+.2f): tracks with higher %s tend to have %s %s. It accounts for about %.0f%% of the variation.",
              strength, if (r > 0) "positive" else "negative", r, xl, if (r > 0) "higher" else "lower", yl, 100 * r^2)
    }
    tagList(
      layout_column_wrap(width = 1 / 4, fill = FALSE,
        mini_stat(sprintf("%+.2f", r), "Pearson r"), mini_stat(sprintf("%+.2f", rho), "Spearman ρ"),
        mini_stat(percent(r^2, accuracy = 0.1), "R²"), mini_stat(fmt_int(nrow(d)), "Records")),
      div(class = "insight", txt))
  })

  output$box_plot <- renderPlotly({
    d <- filtered(); need_rows(d, 50)
    set.seed(2)
    s <- d[sample.int(nrow(d), min(30000, nrow(d))), ]
    g <- input$box_group
    lv <- if (g == "key_name") KEYS else sort(unique(as.character(s[[g]])))
    plot_ly(x = factor(as.character(s[[g]]), levels = lv), y = s[[input$box_var]], color = factor(as.character(s[[g]]), levels = lv),
            colors = PAL, type = "box", boxpoints = FALSE) %>%
      dark_plot(xaxis = ax(), yaxis = ax(VAR_LABELS[[input$box_var]]), showlegend = FALSE)
  })

  # ----- GENRE LAB -----------------------------------------------------------------------
  genre_agg <- reactive({
    filtered() %>% group_by(track_genre) %>%
      summarise(n = n(), popularity = mean(popularity), across(all_of(c(AUDIO9, "duration_min")), mean),
                explicit_share = mean(explicit), zero_pop = mean(popularity == 0), .groups = "drop")
  })

  fmt_metric <- function(m, v) {
    if (m %in% c("explicit_share", "zero_pop")) percent(v, accuracy = 0.1)
    else if (m == "n") fmt_int(v)
    else if (m %in% c("popularity", "loudness", "tempo")) sprintf("%.1f", v)
    else sprintf("%.2f", v)
  }

  output$rank_plot <- renderPlotly({
    g <- genre_agg(); m <- input$rank_metric
    if (m != "n") g <- g[g$n >= 20, ]
    validate(need(nrow(g) > 0, "No genre has enough tracks under the current filters."))
    g <- head(g[order(g[[m]], decreasing = input$rank_dir == "desc"), ], input$rank_n)
    g$track_genre <- factor(g$track_genre, levels = rev(g$track_genre))
    hl <- ifelse(as.character(g$track_genre) %in% input$radar_genres, PINK, GREEN)
    plot_ly(x = g[[m]], y = g$track_genre, type = "bar", orientation = "h", marker = list(color = hl),
            text = fmt_metric(m, g[[m]]), textposition = "outside", cliponaxis = FALSE,
            hovertext = sprintf("<b>%s</b><br>%s: %s<br>%s tracks", g$track_genre, names(RANK_METRICS)[RANK_METRICS == m], fmt_metric(m, g[[m]]), fmt_int(g$n)),
            hoverinfo = "text") %>%
      dark_plot(xaxis = ax(names(RANK_METRICS)[RANK_METRICS == m]), yaxis = ax(), margin = list(l = 110, r = 60, t = 10, b = 50))
  })

  output$radar_plot <- renderPlotly({
    sel <- input$radar_genres
    validate(need(length(sel) >= 1, "Pick at least one genre above."))
    m <- filtered() %>% filter(track_genre %in% sel) %>% group_by(track_genre) %>%
      summarise(across(all_of(AUDIO9), mean), .groups = "drop")
    validate(need(nrow(m) > 0, "None of the selected genres has tracks under the current filters."))
    sc <- sweep(as.matrix(m[AUDIO9]), 2, GM_MIN[AUDIO9])
    sc <- pmin(pmax(sweep(sc, 2, (GM_MAX - GM_MIN)[AUDIO9], "/"), 0), 1)
    profiles <- setNames(lapply(seq_len(nrow(m)), function(i) sc[i, ]), m$track_genre)
    radar_plot(profiles, RADAR_LABELS)
  })

  clusters <- reactive({
    k <- input$k
    set.seed(42)
    km <- kmeans(Zg, centers = k, nstart = 25)
    gm <- genre_map
    ord <- order(tapply(gm$PC1, km$cluster, mean))
    gm$cluster <- match(km$cluster, ord)
    lab <- vapply(seq_len(k), function(ci) {
      z <- colMeans(Zg[gm$cluster == ci, , drop = FALSE])
      idx <- order(abs(z), decreasing = TRUE)[1:2]
      paste(ifelse(z[idx] > 0, "high", "low"), tolower(RADAR_LABELS[idx]), collapse = ", ")
    }, "")
    list(data = gm, labels = lab, k = k)
  })

  output$map_plot <- renderPlotly({
    cl <- clusters(); gm <- cl$data
    p <- plot_ly()
    for (ci in seq_len(cl$k)) {
      s <- gm[gm$cluster == ci, ]
      p <- add_trace(p, data = s, x = ~PC1, y = ~PC2, type = "scatter", mode = "markers",
                     name = sprintf("%d · %s", ci, cl$labels[ci]),
                     marker = list(size = 7 + s$popularity / 3.2, color = PAL[ci], opacity = .85,
                                   line = list(color = "#121212", width = 1)),
                     hoverinfo = "text",
                     text = sprintf("<b>%s</b><br>Family %d<br>Avg popularity %.1f<br>%s tracks", s$track_genre, ci, s$popularity, fmt_int(s$n)))
    }
    lbl <- unique(c(input$radar_genres, input$genres,
                    gm$track_genre[c(which.min(gm$PC1), which.max(gm$PC1), which.min(gm$PC2), which.max(gm$PC2))]))
    lg <- gm[gm$track_genre %in% lbl, ]
    p %>%
      add_trace(data = lg, x = ~PC1, y = ~PC2, type = "scatter", mode = "text", text = ~track_genre,
                textposition = "top center", textfont = list(color = "#ffffff", size = 12),
                showlegend = FALSE, hoverinfo = "skip", inherit = FALSE) %>%
      dark_plot(xaxis = ax(pc_axis_title(1, sgn1)), yaxis = ax(pc_axis_title(2, sgn2)),
                legend = list(orientation = "h", y = -0.18), margin = list(l = 60, r = 20, t = 10, b = 110))
  })

  output$cluster_table <- renderUI({
    cl <- clusters(); gm <- cl$data
    rows <- lapply(seq_len(cl$k), function(ci) {
      s <- gm[gm$cluster == ci, ]
      top <- head(s$track_genre[order(-s$popularity)], 6)
      tags$tr(
        tags$td(span(class = "dot", style = paste0("background:", PAL[ci]))),
        tags$td(tags$b(cl$labels[ci]), tags$br(),
                span(class = "muted", sprintf("%d genres · avg pop %.0f · e.g. %s", nrow(s), mean(s$popularity), paste(top, collapse = ", ")))))
    })
    tags$table(class = "table table-sm cluster-table", tags$tbody(rows))
  })

  # ----- POPULARITY DRIVERS --------------------------------------------------------------
  r2_calc <- reactive({
    d <- filtered(); need_rows(d, 300)
    y <- d$popularity
    validate(need(sd(y) > 0, "Popularity does not vary under the current filters."))
    X <- scale(cbind(as.matrix(d[AUDIO9]), log_dur = log1p(d$duration_ms / 1000)))
    X[is.nan(X)] <- 0
    kd <- if (n_distinct(d$key) > 1) model.matrix(~ factor(key), d)[, -1, drop = FALSE] else NULL
    extra <- cbind(explicit = as.numeric(d$explicit), mode = d$mode, kd)
    Xf <- cbind(X, extra)
    tss <- sum((y - mean(y))^2)
    r2 <- function(M) { f <- lm.fit(cbind(1, M), y); 1 - sum(f$residuals^2) / tss }
    audio <- r2(X)
    plus  <- r2(Xf)
    if (n_distinct(d$track_genre) > 1) {
      gi <- as.integer(factor(d$track_genre))
      gmean <- function(M) { M <- as.matrix(M); (rowsum(M, gi, reorder = TRUE) / tabulate(gi))[gi, , drop = FALSE] }
      ym <- gmean(y)[, 1]
      eta <- 1 - sum((y - ym)^2) / tss
      Xw <- Xf - gmean(Xf); yw <- y - ym
      f <- lm.fit(Xw, yw)
      r2w <- 1 - sum(f$residuals^2) / sum(yw^2)
      genre_only <- eta
      full <- eta + (1 - eta) * r2w
    } else {
      genre_only <- NA_real_; full <- NA_real_
    }
    tibble(label = c("Audio features only", "+ explicit, mode & key", "Genre only", "Audio + explicit + genre"),
           r2 = c(audio, plus, genre_only, full),
           color = c(BLUE, BLUE, GREEN, PINK))
  })

  output$drivers_headline <- renderUI({
    r <- r2_calc()
    if (is.na(r$r2[3])) {
      div(class = "insight warn", "Only one genre is selected, so the genre comparison is unavailable — widen the genre filter to see how much genre matters.")
    } else {
      div(class = "insight", HTML(sprintf("In this selection, <b>sound alone explains just %.1f%%</b> of popularity, while <b>knowing the genre explains %.1f%%</b>. Popularity is shaped far more by <i>where</i> a track lives than by <i>how</i> it sounds.",
                                          100 * r$r2[1], 100 * r$r2[3])))
    }
  })

  output$r2_plot <- renderPlotly({
    r <- r2_calc()
    r$r2[is.na(r$r2)] <- 0
    r$label <- factor(r$label, levels = rev(r$label))
    plot_ly(r, x = ~r2 * 100, y = ~label, type = "bar", orientation = "h", marker = list(color = r$color),
            text = sprintf("%.1f%%", 100 * r$r2), textposition = "outside", cliponaxis = FALSE, hoverinfo = "text",
            hovertext = sprintf("%s<br>R² = %.1f%%", r$label, 100 * r$r2)) %>%
      dark_plot(xaxis = ax("Variation in popularity explained (R², %)", range = c(0, max(30, 120 * max(r$r2)))),
                yaxis = ax(), margin = list(l = 165, r = 50, t = 10, b = 55))
  })

  output$sweet_plot <- renderPlotly({
    d <- filtered(); need_rows(d, 300)
    v <- input$sweet_var
    set.seed(7)
    y <- d$popularity
    if (isTRUE(input$sweet_adj)) y <- y - ave(y, d$track_genre)
    dec <- rand_ntile(d[[v]], 10)
    s <- tibble(dec, x = d[[v]], y) %>% group_by(dec) %>%
      summarise(xm = median(x), ym = mean(y), se = sd(y) / sqrt(n()), n = n(), .groups = "drop")
    ref <- if (isTRUE(input$sweet_adj)) 0 else mean(y)
    plot_ly(s, x = ~xm) %>%
      add_ribbons(ymin = ~ym - 1.96 * se, ymax = ~ym + 1.96 * se, fillcolor = hex_rgba(GREEN, .22),
                  line = list(color = "transparent"), hoverinfo = "skip", showlegend = FALSE) %>%
      add_lines(y = ~ym, line = list(color = GREEN, width = 3), hoverinfo = "skip", showlegend = FALSE) %>%
      add_markers(y = ~ym, marker = list(color = GREEN, size = 9, line = list(color = "#121212", width = 1)),
                  hoverinfo = "text", showlegend = FALSE,
                  text = ~sprintf("Decile %d (median %s = %s)<br>%s: %+.1f", dec, tolower(VAR_LABELS[[v]]), signif(xm, 3),
                                  if (isTRUE(input$sweet_adj)) "popularity vs genre avg" else "avg popularity", if (isTRUE(input$sweet_adj)) ym else ym)) %>%
      dark_plot(xaxis = ax(paste0(VAR_LABELS[[v]], "  (decile medians)")),
                yaxis = ax(if (isTRUE(input$sweet_adj)) "Popularity vs genre average (pts)" else "Average popularity"),
                shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = ref, y1 = ref,
                                   line = list(color = "rgba(255,255,255,.4)", dash = "dash"))))
  })

  output$explicit_plot <- renderPlotly({
    d <- filtered(); need_rows(d, 300)
    validate(need(length(unique(d$explicit)) == 2, "Needs both explicit and clean tracks — set the Explicit filter to “All”."))
    me <- mean(d$popularity[d$explicit]); mc <- mean(d$popularity[!d$explicit])
    xw <- as.numeric(d$explicit); xw <- xw - ave(xw, d$track_genre)
    yw <- d$popularity - ave(d$popularity, d$track_genre)
    within <- if (sum(xw^2) > 0) sum(xw * yw) / sum(xw^2) else NA_real_
    v <- c(me - mc, within); v[is.na(v)] <- 0
    plot_ly(x = c("Overall difference", "Within the same genre"), y = v, type = "bar",
            marker = list(color = c(BLUE, GREEN)), text = sprintf("%+.1f pts", v), textposition = "outside",
            cliponaxis = FALSE, hoverinfo = "text",
            hovertext = c(sprintf("Explicit avg %.1f vs clean avg %.1f", me, mc), "Average gap between explicit and clean tracks of the same genre")) %>%
      dark_plot(xaxis = ax(), yaxis = ax("Explicit advantage (pts)", range = c(min(0, min(v) * 1.4), max(1, max(v) * 1.4))),
                annotations = list(list(text = sprintf("Explicit %.1f  vs  Clean %.1f", me, mc), x = .5, y = 1.04, xref = "paper", yref = "paper",
                                        showarrow = FALSE, font = list(color = "#cfcfcf", size = 12))))
  })

  output$land_plot <- renderPlotly({
    d <- filtered(); need_rows(d, 500)
    xv <- input$land_x; yv <- input$land_y
    validate(need(xv != yv, "Pick two different features."))
    set.seed(11)
    g <- 8
    cx <- rand_ntile(d[[xv]], g); cy <- rand_ntile(d[[yv]], g)
    agg <- tibble(cx, cy, pop = d$popularity) %>% group_by(cx, cy) %>%
      summarise(pop = mean(pop), n = n(), .groups = "drop") %>% filter(n >= 20)
    mat <- matrix(NA_real_, g, g)
    mat[cbind(agg$cy, agg$cx)] <- agg$pop
    lab <- function(v, c) sprintf("D%d · %s", 1:g, format(signif(as.numeric(tapply(v, c, median)), 2), trim = TRUE))
    xl <- lab(d[[xv]], cx); yl <- lab(d[[yv]], cy)
    ann <- lapply(seq_len(nrow(agg)), function(k) list(x = xl[agg$cx[k]], y = yl[agg$cy[k]], text = sprintf("%.0f", agg$pop[k]),
                                                       showarrow = FALSE, font = list(size = 10, color = "#ffffff")))
    plot_ly(x = xl, y = yl, z = mat, type = "heatmap", zmid = mean(d$popularity),
            colorscale = list(c(0, PINK), c(0.5, "#262626"), c(1, GREEN)),
            colorbar = list(thickness = 10, len = .8, title = list(text = "Avg pop."), tickfont = list(color = "#bbb")),
            hovertemplate = "X ≈ %{x}<br>Y ≈ %{y}<br>Avg popularity %{z:.1f}<extra></extra>") %>%
      dark_plot(xaxis = ax(paste(VAR_LABELS[[xv]], "(low → high)"), categoryorder = "array", categoryarray = xl, tickangle = -35),
                yaxis = ax(paste(VAR_LABELS[[yv]], "(low → high)"), categoryorder = "array", categoryarray = yl),
                annotations = ann, margin = list(l = 95, r = 10, t = 10, b = 90))
  })

  # ----- VIBE FINDER ---------------------------------------------------------------------------
  lapply(names(PRESETS), function(nm) {
    observeEvent(input[[preset_id(nm)]], {
      p <- PRESETS[[nm]]
      updateSliderInput(session, "v_energy", value = p[["energy"]])
      updateSliderInput(session, "v_valence", value = p[["valence"]])
      updateSliderInput(session, "v_dance", value = p[["danceability"]])
      updateSliderInput(session, "v_acoustic", value = p[["acousticness"]])
      updateSliderInput(session, "v_instr", value = p[["instrumentalness"]])
      updateSliderInput(session, "v_tempo", value = p[["tempo"]])
    })
  })

  vibe_target <- reactive(c(energy = input$v_energy, valence = input$v_valence, danceability = input$v_dance,
                            acousticness = input$v_acoustic, instrumentalness = input$v_instr,
                            tempo01 = min(max((input$v_tempo - 50) / 150, 0), 1)))
  VIBE_COLS   <- c("energy", "valence", "danceability", "acousticness", "instrumentalness", "tempo01")
  VIBE_LABELS <- c("Energy", "Valence", "Danceability", "Acousticness", "Instrumental", "Tempo")

  vibe_res <- reactive({
    d <- filtered(); d <- d[d$popularity >= input$vibe_minpop, ]
    need_rows(d, 5)
    tg <- vibe_target()
    M <- as.matrix(d[VIBE_COLS])
    dist <- sqrt(rowSums(sweep(M, 2, tg)^2))
    o <- order(dist)
    o <- o[seq_len(min(length(o), input$vibe_n * 8))]
    d <- d[o, ]; d$dist <- dist[o]
    d <- d[!duplicated(d$track_id), ]
    head(d, input$vibe_n)
  })

  output$vibe_radar <- renderPlotly({
    r <- vibe_res()
    radar_plot(list("Target vibe" = as.numeric(vibe_target()),
                    "Average of results" = colMeans(r[VIBE_COLS])), VIBE_LABELS)
  })

  tbl_opts <- list(pageLength = 10, dom = "tip", scrollX = TRUE,
                   columnDefs = list(list(className = "dt-center", targets = 3:5)))

  output$vibe_tbl <- renderDT({
    r <- vibe_res()
    df <- data.frame(Track = esc(r$track_name), Artist = esc(r$artists), Genre = r$track_genre,
                     Popularity = r$popularity, Match = round(100 * (1 - pmin(r$dist, 1)), 1),
                     Open = spot_link(r$track_id), check.names = FALSE)
    datatable(df, escape = FALSE, rownames = FALSE, selection = "none", options = tbl_opts) %>%
      formatStyle("Match", background = styleColorBar(c(0, 100), "rgba(29,185,84,.45)"),
                  backgroundSize = "100% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center")
  })

  updateSelectizeInput(session, "seed_track", choices = seed_choices, selected = default_seed, server = TRUE)
  observeEvent(input$surprise, {
    pick <- sample(uniq$track_id[uniq$popularity >= 50], 1)
    updateSelectizeInput(session, "seed_track", choices = seed_choices, selected = pick, server = TRUE)
  })

  seed_info <- reactive({
    req(input$seed_track)
    i <- which(tracks$track_id == input$seed_track)
    validate(need(length(i) > 0, "Track not found."))
    list(rows = i, row = tracks[i[1], ], genres = unique(tracks$track_genre[i]))
  })

  output$seed_card <- renderUI({
    s <- seed_info(); r <- s$row
    div(class = "insight",
        tags$b(r$track_name), tags$br(), r$artists, tags$br(),
        span(class = "muted", sprintf("%s · popularity %d · %s · %.0f BPM · %s", paste(s$genres, collapse = ", "),
                                      r$popularity, r$mood, r$tempo, if (r$explicit) "explicit" else "clean")), tags$br(),
        tags$a(href = paste0("https://open.spotify.com/track/", r$track_id), target = "_blank", "Open in Spotify ▶"))
  })

  neighbours <- reactive({
    s <- seed_info(); r <- s$row
    d <- filtered()
    pool <- d[d$track_id != r$track_id & d$popularity >= input$sa_minpop, ]
    if (isTRUE(input$sa_other_genre)) pool <- pool[!pool$track_genre %in% s$genres, ]
    if (isTRUE(input$sa_skip_artist)) pool <- pool[pool$primary_artist != r$primary_artist, ]
    need_rows(pool, 5)
    z0 <- ZM[r$rid, ]
    dist <- sqrt(rowSums(sweep(ZM[pool$rid, , drop = FALSE], 2, z0)^2))
    o <- order(dist)[seq_len(min(nrow(pool), input$sa_n * 8))]
    pool <- pool[o, ]; pool$dist <- dist[o]
    pool$sim <- 100 * pmax(0, 1 - pool$dist / median(dist))
    pool <- pool[!duplicated(pool$track_id), ]
    head(pool, input$sa_n)
  })

  output$sa_tbl <- renderDT({
    r <- neighbours()
    df <- data.frame(Track = esc(r$track_name), Artist = esc(r$artists), Genre = r$track_genre,
                     Popularity = r$popularity, Similarity = round(r$sim, 1),
                     Open = spot_link(r$track_id), check.names = FALSE)
    datatable(df, escape = FALSE, rownames = FALSE, selection = "none", options = tbl_opts) %>%
      formatStyle("Similarity", background = styleColorBar(c(0, 100), "rgba(29,185,84,.45)"),
                  backgroundSize = "100% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center")
  })

  output$sa_radar <- renderPlotly({
    s <- seed_info(); r <- s$row; n <- neighbours()
    cols <- c("energy", "valence", "danceability", "acousticness", "instrumentalness", "tempo01")
    radar_plot(list("Seed track" = as.numeric(r[cols]), "Avg of matches" = colMeans(n[cols])), VIBE_LABELS)
  })

  # ----- DATA TAB --------------------------------------------------------------------------------
  show_cols <- c("track_name", "artists", "album_name", "track_genre", "popularity", "explicit",
                 "danceability", "energy", "valence", "acousticness", "instrumentalness",
                 "loudness", "tempo", "duration_min", "mode_label", "key_name", "track_id")

  output$data_tbl <- renderDT({
    d <- filtered()[, show_cols]
    datatable(d, rownames = FALSE, selection = "none", filter = "none",
              options = list(pageLength = 15, scrollX = TRUE, dom = "frtip")) %>%
      formatRound(c("danceability", "energy", "valence", "acousticness", "instrumentalness", "duration_min"), 3) %>%
      formatRound(c("loudness", "tempo"), 1)
  })

  output$dl <- downloadHandler(
    filename = function() paste0("trackscope_filtered_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) write.csv(filtered()[, show_cols], file, row.names = FALSE))

  output$data_notes <- renderUI({
    n_sus <- sum(tracks$suspect); n_zero <- sum(tracks$popularity == 0)
    n_multi <- sum(tapply(tracks$track_genre, tracks$track_id, function(x) length(unique(x))) > 1)
    tagList(
      tags$ul(
        tags$li(sprintf("%s records but only %s unique tracks: a track can appear once per genre tag (%s tracks appear in 2+ genres).",
                        fmt_int(nrow(tracks)), fmt_int(n_distinct(tracks$track_id)), fmt_int(n_multi))),
        tags$li(sprintf("%s records (%.1f%%) have popularity 0 — often new or unplayed tracks. Genre rankings by average popularity are strongly affected by these (use the sidebar toggle).",
                        fmt_int(n_zero), 100 * n_zero / nrow(tracks))),
        tags$li(sprintf("%s “suspect” records (tempo 0, no time signature or shorter than 30 s) look like silence or placeholders; they are excluded by default.", fmt_int(n_sus))),
        tags$li("There is no release date, so trends over time are not possible."),
        tags$li("Audio features (danceability, energy, valence...) are Spotify’s own algorithmic estimates, not measurements."),
        tags$li("Source: Kaggle — spotify-tracks-dataset by maharshipandya.")),
      div(class = "insight", "Correlation is not causation: patterns here describe the catalogue, they do not prove what makes a track popular."))
  })
}

shinyApp(ui, server)
