# TrackScope: Spotify Audio Analytics Dashboard

An interactive R Shiny dashboard for exploring 114,000 Spotify tracks across 114 genres.

**Live app:** https://ritam8627.shinyapps.io/Trackscope/

## Key finding

Genre explains about 25% of a track's popularity, while all audio features together explain only about 2.3%. Popularity depends far more on where a track lives than on how it sounds.

## Panels

**Overview:** catalogue KPIs, popularity distribution, energy and valence mood map, top genres and artists.

**Feature Explorer:** clickable correlation matrix, any-vs-any feature relationships, group comparisons.

**Genre Lab:** rank genres by any metric, genre DNA radar charts, genre map (PCA and k-means).

**Popularity Drivers:** variance explained, sweet-spot curves, explicit-content effect, popularity landscape.

**Vibe Finder:** build a playlist from a mood, or find sound-alikes of any track.

**Data:** filtered table with CSV download and data-quality notes.

Global filters: genre, popularity, explicit content, mode, tempo.

## Tech

R, Shiny, bslib, plotly, DT, dplyr, tidyr, readr, stringr, scales

## Data

Kaggle Spotify Tracks Dataset (maharshipandya): 114,000 records, 114 genres, about 89,700 unique tracks.

## Run locally

Put app.R and dataset.csv in the same folder, install the packages once with install.packages(c("shiny","bslib","plotly","DT","dplyr","tidyr","readr","stringr","scales")), then open app.R in RStudio and click Run App.

## Author

Ritam Kumar Maity, M.Sc. Data Science, Chennai Mathematical Institute
