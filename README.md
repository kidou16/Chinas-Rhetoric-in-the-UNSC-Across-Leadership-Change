# China's Rhetoric in the UNSC Across Leadership Change

## Overview
This project analyzes the rhetorical shifts in China's speeches at the United Nations Security Council (UNSC) from 2003 to 2023. The analysis specifically focuses on comparing the rhetoric before and after Xi Jinping's ascension to power in 2013 ("Before Xi" vs. "After Xi").

The project utilizes R for text mining, topic modeling, and sentiment analysis to uncover patterns in diplomatic languge and strategic priorities.

## Poster
![Poster Preview](./poster-preview.png)

## Features & Analyses

The R script (`UNdata.R`) performs the following key analyses:

1.  **Proportion of Speeches**: Calculates and visualizes the share of UNSC speeches delivered by China, the USA, and Russia over the 20-year period.
2.  **Topic Modeling (STM)**:
    *   Uses Structural Topic Modeling to identify 10 key topics in China's speeches.
    *   Analyzes the prevalence of these topics to see which themes became more or less frequent after 2013.
3.  **Sentiment Analysis**:
    *   Tracks the average sentiment of China's speeches over time using the Syuzhet method.
4.  **Comparative Geographic Focus**:
    *   Generates heatmaps showing which countries were mentioned most frequently by China and the USA in both eras.
5.  **Keyword Analysis**:
    *   Examines the frequency of specific strategic keywords (e.g., "humanitarian", "terrorist", "pandemic", "south") in the "After Xi" era.

## Prerequisites

To run this code, you need R installed along with the following packages:
- `quanteda`, `quanteda.textstats`, `stm`, `syuzhet`
- `ggplot2`, `dplyr`, `tidyr`, `scales`, `ggpubr`
- `maps`, `mapproj`, `countrycode`

The script automatically checks for and attempts to install missing packages.

## Data Requirement
The script expects a `datafiles` directory containing:
- `docs.RData`: The raw corpus data.
- `docs_meta.RData`: Metadata associated with the speeches.

*Note: These data files are large and not included in the repository.*

## Usage

1.  Clone the repository.
2.  Ensure your data files are placed in a folder named `datafiles` within the project directory.
3.  Open `UNdata.R` in RStudio or run it via the R console.
