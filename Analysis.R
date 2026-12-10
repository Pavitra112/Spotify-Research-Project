# Load the permitted library
library(tidyverse)

# Import the Spotify dataset
spotify <- read_csv("Spotify-2000.csv")
# Display the first six records
head(spotify)

# Check the number of rows and columns
dim(spotify)

# Display column names
names(spotify)

# Examine variable types
glimpse(spotify)

# Generate descriptive summaries
summary(spotify)

# Missing values in each column
colSums(is.na(spotify))

# Total missing values
sum(is.na(spotify))

# Number of duplicate rows
sum(duplicated(spotify))
