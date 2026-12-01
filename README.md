# TrackScope: Spotify Audio Analytics Dashboard (R Shiny)

An interactive dashboard for exploring 114,000 Spotify tracks across 114 genres: how audio features relate to each other, how genres differ, and what (little) sound explains about popularity.

**Live dashboard:** https://ritam8627.shinyapps.io/Trackscope/ (may take 20 to 40 seconds to wake up)

**Dataset:** Spotify Tracks Dataset by maharshipandya on Kaggle (114,000 tracks, 114 genres, 21 columns): https://www.kaggle.com/datasets/maharshipandya/-spotify-tracks-dataset . The file dataset.csv in this repository is the same data, kept here only so the app can run. For a readable preview with column descriptions, please use the Kaggle page.

![TrackScope](images/full_ui.jpg)

## Panels

| Overview | Feature Explorer |
|---|---|
| ![Overview](images/overview.jpg) | ![Features](images/features.jpg) |
| **Genre Lab** | **Popularity Drivers** |
| ![Genre](images/genre.jpg) | ![Drivers](images/drivers.jpg) |
| **Vibe Finder** | **Sound-alike search** |
| ![Vibe](images/vibe.jpg) | ![Sound-alike](images/soundalike.jpg) |

Overview shows catalogue KPIs, the popularity distribution, a mood map and top genres and artists. Feature Explorer has a clickable correlation matrix and any-versus-any density plots with trend lines. Genre Lab ranks genres, draws a Genre DNA radar and a data-driven genre map (PCA and k-means). Popularity Drivers compares how much of popularity audio features explain versus genre, with sweet-spot curves and the explicit-content effect. Vibe Finder builds a playlist from mood sliders and finds sound-alikes of any track. A Data tab gives the filtered table and a CSV download.

## Key findings

Sound alone explains about 2% of popularity, while genre explains about 25%. The 114,000 records are about 89,600 unique tracks, since tracks repeat across genres, and around 11% have popularity 0. Energy correlates +0.76 with loudness and -0.74 with acousticness.

## Reports

- [Component 1: proposal and exploratory analysis](Project_Component1_MDS202626.pdf)
- [Component 2: dashboard report](Project_Component2_MDS202626.pdf)

## Run locally

Keep `app.R` and `dataset.csv` (Kaggle spotify-tracks-dataset by maharshipandya) in the same folder, install `shiny`, `bslib`, `plotly`, `DT`, `dplyr`, `tidyr`, `readr`, `stringr` and `scales`, then run `shiny::runApp()`.

Author: Ritam Kumar Maity, M.Sc. Data Science, Chennai Mathematical Institute.
