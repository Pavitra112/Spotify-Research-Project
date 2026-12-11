# 1. Environment setup
library(tidyverse)
dir.create("Figures", showWarnings = FALSE)
dir.create("Results", showWarnings = FALSE)
alpha <- 0.05

# 2. Dataset import and inspection
spotify <- read_csv("Spotify-2000.csv")
head(spotify)
dim(spotify)
names(spotify)
glimpse(spotify)
summary(spotify)
colSums(is.na(spotify))
sum(is.na(spotify))
sum(duplicated(spotify))
range(spotify$Year, na.rm = TRUE)

# 3. Data preparation
research_data <- spotify %>%
  select(Danceability, Popularity) %>% drop_na()
summary(research_data)
nrow(research_data)

long_data <- research_data %>%
  pivot_longer(everything(), names_to = "Variable" , values_to = "Score")
