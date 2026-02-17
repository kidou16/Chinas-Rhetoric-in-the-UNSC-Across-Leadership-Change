packages <- c(
  "quanteda", "quanteda.textstats", "stm", "syuzhet", 
  "ggplot2", "dplyr", "tidyr", "scales", "broom", "ggpubr",
  "maps", "mapproj", "countrycode", "wordcloud", "RColorBrewer"
)

install.packages(setdiff(packages, rownames(installed.packages())))

# Load all packages for the session
invisible(lapply(packages, library, character.only = TRUE))

# Use relative path for portability
setwd("./datafiles") 

load("docs.RData")
load("docs_meta.RData")

all(raw_docs$filename == meta_speeches$filename)
all(meta_speeches$filename == raw_docs$filename)
meta_speeches$content <- raw_docs$content
corp <- corpus(meta_speeches,
               docid_field = "filename",
               text_field = "content")

summary(corp)

docvars(corp, "year") <- as.integer(format(as.Date(docvars(corp, "date")), "%Y"))

# Subset the main corpus for the years 2003-2023
corpus_2003_2023 <- corpus_subset(corp, year >= 2003 & year <= 2023)

# Create country-specific corpora for comparative analysis
china_corp <- corpus_subset(corp, country_org == "China" & year >= 2003 & year <= 2023)
usa_corp <- corpus_subset(corp, country_org == "United States Of America" & year >= 2003 & year <= 2023)
russia_corp <- corpus_subset(corp, country_org == "Russian Federation" & year >= 2003 & year <= 2023)

# Add a variable to the China corpus to distinguish the pre-Xi and Xi eras
docvars(china_corp, "xi_era") <- ifelse(docvars(china_corp, "year") < 2013, 
                                        "Before Xi", 
                                        "After Xi")


# Analysis 1: PROPORTION OF SPEECHES BY COUNTRY
# Calculate the total number of speeches per year
all_speech_by_year <- table(docvars(corpus_2003_2023)$year)

# Calculate speeches per year for each country
china_by_year <- table(docvars(china_corp)$year)
usa_by_year <- table(docvars(usa_corp)$year)
russia_by_year <- table(docvars(russia_corp)$year)

# data frame with speech counts and shares
speech_df <- data.frame(
  year = as.integer(names(all_speech_by_year)),
  all_speeches = as.integer(all_speech_by_year),
  china_speeches = as.integer(china_by_year[names(all_speech_by_year)]),
  usa_speeches = as.integer(usa_by_year[names(all_speech_by_year)]),
  russia_speeches = as.integer(russia_by_year[names(all_speech_by_year)])
)

# Replace any NA values with 0 (for years a country may not have spoken)
speech_df[is.na(speech_df)] <- 0

# Calculate the proportion of speeches for each country
speech_df$china_share <- speech_df$china_speeches / speech_df$all_speeches
speech_df$usa_share <- speech_df$usa_speeches / speech_df$all_speeches
speech_df$russia_share <- speech_df$russia_speeches / speech_df$all_speeches

# Reshape data into a "long" format for plotting
speech_df_long <- tidyr::pivot_longer(speech_df, 
                                      cols = c(china_share, usa_share, russia_share),
                                      names_to = "country",
                                      values_to = "share")

# Create a clean factor for country names for the plot legend
speech_df_long$country <- factor(speech_df_long$country,
                                 levels = c("china_share", "usa_share", "russia_share"),
                                 labels = c("China", "USA", "Russia"))

# Create the plot
p <- ggplot(speech_df_long, aes(x = year, y = share, color = country, linetype = country)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(title = "Share of Speeches in UNSC by Country (2003-2023)",
       y = "Proportion of Speeches",
       x = "Year",
       caption = "Source: UN Security Council speeches dataset") +
  scale_y_continuous(labels = percent_format(), 
                     limits = c(0, max(speech_df_long$share, na.rm = TRUE) * 1.1)) +
  scale_x_continuous(breaks = seq(2003, 2023, by = 5)) +
  scale_color_manual(values = c("China" = "#E41A1C", "USA" = "#1F78B4", 
                                "Russia" = "#FF7F00")) +
  scale_linetype_manual(values = c("China" = "solid", "USA" = "solid", 
                                   "Russia" = "dotdash")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(color = "gray40", size = 12),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", hjust = 0),
    legend.position = "bottom",
    legend.title = element_blank()
  )

print(p)

#Analysis 2: Topic Modelling

#removed filler words
custom_stopwords <- c(stopwords("english"), 
                      "mr", "meeting", "council", "rules", "members", "draft", 
                      "resolution", "president", "chinese", "spoke", "now", 
                      "representative", "nations", "united", "parties", 
                      "security", "china", "international","give","floor",
                      "agenda","accordance","consideration","council's","item","participate","s",
                      "invite","provisional","secretary-general","dialogue","process")

# Create a new, clean Document-Feature Matrix (DFM)
china_dfm_clean <- tokens(china_corp, 
                          remove_punct = TRUE, 
                          remove_numbers = TRUE, 
                          remove_symbols = TRUE) %>%
  tokens_remove(pattern = custom_stopwords) %>%
  dfm()

# Convert the clean DFM to the stm package format
stm_dfm_clean <- convert(china_dfm_clean, to = "stm")

# Run the topic model on the clean data
topic_model_clean <- stm(stm_dfm_clean$documents, stm_dfm_clean$vocab, K = 10,
                         prevalence = ~ xi_era, 
                         data = stm_dfm_clean$meta,
                         init.type = "Spectral",
                         verbose = FALSE)


# Extract the topic proportions into a data frame
topic_proportions <- data.frame(
  topic = 1:10,
  proportion = colMeans(topic_model_clean$theta)
)

# Get the top 5 keywords for each topic to create clean labels
topic_labels <- labelTopics(topic_model_clean, n = 5)
topic_labels_formatted <- apply(topic_labels$prob, 1, function(x) paste(x, collapse = ", "))

# Add the clean labels to our data frame
topic_proportions$labels <- paste("Topic", topic_proportions$topic, ":", topic_labels_formatted)

# Create a clear bar chart with ggplot2
fixed_summary_plot <- ggplot(topic_proportions, aes(x = proportion, y = reorder(labels, proportion))) +
  geom_col(fill = "#E41A1C") +
  labs(
    title = "Top Topics in China's UNSC Speeches",
    subtitle = "Relative prevalence of each theme across all speeches",
    x = "Expected Topic Proportion",
    y = "Topic"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.title = element_text(face = "bold")
  )

# Print the new, readable summary plot
print(fixed_summary_plot)


# Analyze how topic prevalence differs between eras
prep_clean <- estimateEffect(1:10 ~ xi_era, topic_model_clean,
                             meta = stm_dfm_clean$meta, uncertainty = "Global")


# Get the summary of the effect model
model_summary <- summary(prep_clean)

# Initialize an empty data frame to store results
effect_data <- data.frame()

# Loop through each topic to extract the effect of the 'xi_era' variable
for(i in 1:length(model_summary$tables)) {
  
  # Get the results table for one topic
  topic_table <- model_summary$tables[[i]]
  
  # The effect is in the second row (the first is the intercept)
  effect_row <- topic_table[2, ]
  
  # Combine into a temporary data frame
  temp_df <- data.frame(
    term = paste("Topic", i),
    estimate = effect_row["Estimate"],
    conf.low = effect_row["2.5%"],
    conf.high = effect_row["97.5%"]
  )
  
  # Add the results for this topic to our main data frame
  effect_data <- rbind(effect_data, temp_df)
}


# Creating a plot 
fixed_effect_plot <- ggplot(effect_data, aes(x = estimate, y = reorder(term, estimate))) +
  geom_point(size = 3, color = "#E41A1C") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2, color = "#E41A1C") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey") +
  labs(
    title = "Change in Topic Prevalence: After Xi vs. Before Xi",
    subtitle = "Comparing the proportion of each topic in China's UNSC speeches",
    x = "Estimated Change (Negative = Less Frequent, Positive = More Frequent)",
    y = "Topic"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.title = element_text(face = "bold")
  )
print(fixed_effect_plot)



#Analysis 3: Sentiment Analysis
sentiment_scores <- get_sentiment(as.character(china_corp), method = "syuzhet")

# Add the sentiment scores to the China corpus docvars
docvars(china_corp, "sentiment") <- sentiment_scores

# Aggregate sentiment scores by year to find the annual average
sentiment_by_year <- docvars(china_corp) %>%
  group_by(year) %>%
  summarise(avg_sentiment = mean(sentiment, na.rm = TRUE))

# Plot the average sentiment over time
sentiment_plot <- ggplot(sentiment_by_year, aes(x = year, y = avg_sentiment)) +
  geom_line(color = "red", size = 1.2) +
  geom_point(size = 2.5, color = "black") +
  geom_smooth(method = "loess", se = FALSE, color = "grey40", linetype = "dashed") +
  labs(title = "Average Sentiment of China's UNSC Speeches Over Time",
       x = "Year",
       y = "Average Sentiment Score") +
  theme_minimal()
print(sentiment_plot)



# Analysis 4: COMPARATIVE MAPS
if (!"ggpubr" %in% rownames(installed.packages())) {
  install.packages("ggpubr")
}
library(ggpubr)

# Create the four subset corpora
china_corp_before <- corpus_subset(corp, country_org == "China" & year >= 2003 & year < 2013)
china_corp_after <- corpus_subset(corp, country_org == "China" & year >= 2013 & year <= 2023)
usa_corp_before <- corpus_subset(corp, country_org == "United States Of America" & year >= 2003 & year < 2013)
usa_corp_after <- corpus_subset(corp, country_org == "United States Of America" & year >= 2013 & year <= 2023)

# Create the correctly structured dictionary
all_countries <- unique(codelist$country.name.en)
all_countries <- all_countries[!is.na(all_countries)]
all_countries <- c(all_countries, "U.S.", "U.K.", "United Kingdom", "North Korea", "South Korea")
all_countries <- unique(all_countries)
country_list_named <- as.list(all_countries)
names(country_list_named) <- all_countries
country_dict <- dictionary(country_list_named)

# Helper function to run the counting process
get_mention_counts <- function(corpus) {
  dfm <- tokens(corpus) %>%
    tokens_lookup(dictionary = country_dict, case_insensitive = TRUE) %>%
    dfm()
  counts <- colSums(dfm)
  df <- data.frame(country = names(counts), mentions = as.numeric(counts))
  return(df)
}

# all four corpora
china_mentions_before <- get_mention_counts(china_corp_before)
china_mentions_after <- get_mention_counts(china_corp_after)
usa_mentions_before <- get_mention_counts(usa_corp_before)
usa_mentions_after <- get_mention_counts(usa_corp_after)

# REMOVE SELF MENTIONS
us_names_to_remove <- c("united states", "usa", "united states of america", "u.s.", "u.s.a.")
china_mentions_before <- china_mentions_before %>% filter(country != "china")
china_mentions_after <- china_mentions_after %>% filter(country != "china")
usa_mentions_before <- usa_mentions_before %>% filter(!country %in% us_names_to_remove)
usa_mentions_after <- usa_mentions_after %>% filter(!country %in% us_names_to_remove)

# Helper function to prepare data for joining.
prepare_for_join <- function(mention_df) {
  mention_df %>%
    mutate(country = tools::toTitleCase(country)) %>%
    mutate(iso3c = countrycode(country, origin = 'country.name', destination = 'iso3c')) %>%
    filter(!is.na(iso3c))
}

# Prepare all four datasets
china_join_before <- prepare_for_join(china_mentions_before)
china_join_after <- prepare_for_join(china_mentions_after)
usa_join_before <- prepare_for_join(usa_mentions_before)
usa_join_after <- prepare_for_join(usa_mentions_after)

# Prepare map data
world_map <- map_data("world")
world_map_join_data <- world_map %>%
  mutate(region = case_when(region == "USA" ~ "United States", TRUE ~ region)) %>%
  mutate(iso3c = countrycode(region, origin = 'country.name', destination = 'iso3c')) %>%
  filter(!is.na(iso3c))

# Join all four datasets
china_map_before <- left_join(world_map_join_data, china_join_before, by = "iso3c")
china_map_after <- left_join(world_map_join_data, china_join_after, by = "iso3c")
usa_map_before <- left_join(world_map_join_data, usa_join_before, by = "iso3c")
usa_map_after <- left_join(world_map_join_data, usa_join_after, by = "iso3c")

# Find the max mention count to sync color scales
max_china <- max(c(china_join_before$mentions, china_join_after$mentions), na.rm = TRUE)
max_usa <- max(c(usa_join_before$mentions, usa_join_after$mentions), na.rm = TRUE)

# Manual breaks and labels for the legend
legend_breaks <- c(1, 10, 100, 500, 1000, 2000, 4000)
legend_labels <- c("1", "10", "100", "500", "1k", "2k", "4k")

# Create the four map plots
p1 <- ggplot(data = china_map_before, aes(x = long, y = lat, group = group, fill = mentions)) +
  geom_polygon(color = "grey60", size = 0.1) +
  scale_fill_gradient(low = "#fee0d2", high = "#b2182b", na.value = "lightgrey", trans = "log1p", limits = c(1, max_china)) +
  labs(title = "China: Before Xi (2003-2012)") + theme_void() + theme(legend.position = "none", plot.title = element_text(face = "bold", hjust = 0.5))

p2 <- ggplot(data = china_map_after, aes(x = long, y = lat, group = group, fill = mentions)) +
  geom_polygon(color = "grey60", size = 0.1) +
  scale_fill_gradient(low = "#fee0d2", high = "#b2182b", na.value = "lightgrey", name = "China Mentions", trans = "log1p", breaks = legend_breaks, labels = legend_labels, limits = c(1, max_china)) +
  labs(title = "China: After Xi (2013-2023)") + theme_void() + theme(legend.position = "bottom", plot.title = element_text(face = "bold", hjust = 0.5), legend.key.width = unit(1.2, 'cm'))

p3 <- ggplot(data = usa_map_before, aes(x = long, y = lat, group = group, fill = mentions)) +
  geom_polygon(color = "grey60", size = 0.1) +
  scale_fill_gradient(low = "#deebf7", high = "#08519c", na.value = "lightgrey", trans = "log1p", limits = c(1, max_usa)) +
  labs(title = "USA: Before Xi Era (2003-2012)") + theme_void() + theme(legend.position = "none", plot.title = element_text(face = "bold", hjust = 0.5))

p4 <- ggplot(data = usa_map_after, aes(x = long, y = lat, group = group, fill = mentions)) +
  geom_polygon(color = "grey60", size = 0.1) +
  scale_fill_gradient(low = "#deebf7", high = "#08519c", na.value = "lightgrey", name = "USA Mentions", trans = "log1p", breaks = legend_breaks, labels = legend_labels, limits = c(1, max_usa)) +
  labs(title = "USA: After Xi Era (2013-2023)") + theme_void() + theme(legend.position = "bottom", plot.title = element_text(face = "bold", hjust = 0.5), legend.key.width = unit(1.2, 'cm'))

# Arrange all four maps into a single grid without A,B,C,D labels
final_plot_grid <- ggarrange(p1, p2, p3, p4, ncol = 2, nrow = 2)

# Print the final arranged plot
print(final_plot_grid)


#Analysis 5: Keyless Analysis
custom_stopwords <- c(stopwords("english"), 
                      "mr", "meeting", "council", "rules", "members", "draft", 
                      "resolution", "president", "chinese", "spoke", "now", 
                      "representative", "nations", "united", "issue", "parties", 
                      "work", "security", "china", "international",
                      "give", "floor", "agenda", "accordance","syrian","prior",
                      "delegation","objection","consideration","item","2006","2008",
                      "council's","seat","understanding","ctc","invitation","2005",
                      "countries","people")

dfm_after_xi <- tokens(china_corp_after, remove_punct = TRUE) %>%
  tokens_remove(pattern = custom_stopwords) %>%
  dfm()

# Define the four words you want to plot
selected_keywords <- c("humanitarian", "terrorist", "pandemic", "south")

# Filter the DFM to only include our selected keywords
dfm_selected_words <- dfm_select(dfm_after_xi, pattern = selected_keywords)

# Get the total counts for these words
word_counts <- colSums(dfm_selected_words)

# Create a data frame for plotting
plot_data <- data.frame(
  feature = names(word_counts),
  n_target = as.numeric(word_counts)
)

# Print the data to see the counts
print("Total counts for selected keywords in the 'After Xi' era:")
print(plot_data)

selected_words_barchart <- ggplot(plot_data, aes(x = reorder(feature, n_target), y = n_target)) +
  geom_col(fill = "#b2182b") + # Use the green color for 'After Xi'
  coord_flip() + # Flip coordinates to make bars horizontal for easy reading
  labs(
    title = "Occurrences of Selected Keywords in the 'After Xi' Era (2013-2023)",
    subtitle = "Excluding countries and common procedural words",
    x = "Keyword",
    y = "Total Occurrences in the Period"
  ) +
  theme_bw() +
  theme(
    axis.title.y = element_blank(),
    plot.title = element_text(face = "bold", size = 16),
    axis.text = element_text(size = 11)
  )

print(selected_words_barchart)
