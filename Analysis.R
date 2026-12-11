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

# 4. Descriptive statistics
descriptive_statistics <- long_data %>%
  group_by(Variable) %>%
  summarise(Sample_Size = n(), Minimum = min(Score),Q1 = quantile(Score, 0.25), Median = median(Score),Mean = mean(Score), Q3 = quantile(Score, 0.75),Maximum = max(Score), SD = sd(Score), IQR = IQR(Score),Range = max(Score) - min(Score), .groups = "drop") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(descriptive_statistics, width = Inf)
write_csv(descriptive_statistics, "Results/Descriptive_Statistics.csv")

# 5. Common visualisation settings
theme_set(theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold", hjust = 0.5),plot.subtitle = element_text(hjust = 0.5),axis.title = element_text(face = "bold"),panel.grid.minor = element_blank(),plot.caption = element_text(colour = "grey40", hjust = 0)))
feature_colours <- c(Danceability = "#1DB954",Popularity = "#4472C4")
stat_colours <- c(Mean = "#D62728", Median = "#17365D")
source_text <- "Source: Spotify-2000 dataset"

# Reusable function for displaying and exporting figures
save_figure <- function(plot, filename, w = 9, h = 6) { print(plot) 
  ggsave(paste0("Figures/", filename, ".png"), plot = plot,width = w, height = h, dpi = 300, bg = "white")}

# Figure 1: Scatter plot with linear regression
scatter_plot <- ggplot(research_data,aes(Danceability, Popularity)) + geom_point(aes(colour = "Music tracks"), alpha = 0.4, size = 1.8) + geom_smooth(aes(colour = "Linear regression"), method = "lm", formula = y ~ x, se = TRUE, level = 0.95,fill = "#A8D5BA", linewidth = 1.2) +scale_colour_manual(name = "Legend", values = c("Music tracks" = "#1DB954", "Linear regression" = "#17365D")) + labs(title = "Relationship Between Danceability and Popularity",subtitle = paste("Sample size:", nrow(research_data)), x = "Danceability Score (0–100)", y = "Popularity Score (0–100)",caption = paste0(source_text, ". Shaded area: 95% confidence interval.")) + theme(legend.position = "bottom")
save_figure(scatter_plot, "Figure_1_Scatter_Plot", 10)
