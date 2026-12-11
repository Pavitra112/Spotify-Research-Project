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

# Figures 2 and 3: Histograms with mean and median
create_histogram <- function(variable, colour) {
  m <- mean(research_data[[variable]])
  md <- median(research_data[[variable]])
ggplot(research_data, aes(x = .data[[variable]])) + 
  geom_histogram(binwidth = 5, boundary = 0,fill = colour, colour = "white", alpha = 0.85) + 
  geom_vline(aes(xintercept = m, colour = "Mean"), linewidth = 1, linetype = "dashed") + 
  geom_vline(aes(xintercept = md, colour = "Median"),linewidth = 1, linetype = "dotted") + 
  scale_colour_manual(name = "Statistics", values = stat_colours) + 
  labs(title = paste("Distribution of", variable, "Scores"), 
       subtitle = paste("Mean =", round(m, 2), "| Median =", md),x = paste(variable, "Score (0–100)"), y = "Frequency (Number of Tracks)", caption = source_text) +
  theme(legend.position = "bottom")}
danceability_histogram <- create_histogram("Danceability", "#1DB954")
popularity_histogram <- create_histogram("Popularity", "#4472C4")
save_figure(danceability_histogram, "Figure_2_Danceability_Histogram")
save_figure(popularity_histogram, "Figure_3_Popularity_Histogram")

# Figure 4: Comparative box plots
box_plot <- ggplot(long_data, aes(Variable, Score, fill = Variable)) + geom_boxplot(width = 0.45, alpha = 0.8, outlier.colour = "#D62728", outlier.shape = 16, outlier.size = 2) + stat_summary(fun = mean, geom = "point", shape = 18, size = 3, colour = "black") +scale_fill_manual(values = feature_colours) +
  labs(title = "Comparison of Danceability and Popularity",subtitle = "Distribution, median and potential outliers",x = "Musical Feature", y = "Score (0–100)", fill = "Variable",caption = paste0(source_text, ". Black diamonds represent means; red points represent potential outliers.")) +theme(legend.position = "bottom")
save_figure(box_plot, "Figure_4_Boxplots")

# 6. Potential outlier assessment using the IQR method
outlier_summary <- long_data %>% group_by(Variable) %>%
  summarise(Q1 = quantile(Score, 0.25), Q3 = quantile(Score, 0.75),IQR = Q3 - Q1, Lower_Bound = Q1 - 1.5 * IQR,Upper_Bound = Q3 + 1.5 * IQR,Outliers = sum(Score < Lower_Bound | Score > Upper_Bound),
Outlier_Percentage = Outliers / n() * 100, .groups = "drop")
print(outlier_summary, width = Inf)
write_csv(outlier_summary, "Results/Outlier_Summary.csv")

# Figure 5: Normal Q-Q plots
qq_plot <- ggplot(long_data, aes(sample = Score, colour = Variable)) +stat_qq(alpha = 0.6, size = 1.5) +stat_qq_line(colour = "#D62728", linewidth = 1) +facet_wrap(~ Variable, scales = "free_y") +
scale_colour_manual(values = feature_colours) +labs(title = "Normal Q-Q Plots of Selected Variables",
subtitle = "Assessment of distributional characteristics",x = "Theoretical Normal Quantiles", y = "Observed Score Quantiles",colour = "Variable", caption = source_text) + theme(legend.position = "bottom", strip.text = element_text(face = "bold", size = 12))
save_figure(qq_plot, "Figure_5_QQ_Plots", 10, 5)

# Calculate moment-based skewness
calculate_skewness <- function(x) {
  x <- x[!is.na(x)]
mean((x - mean(x))^3) / mean((x - mean(x))^2)^(3/2)}
skewness_summary <- long_data %>% group_by(Variable) %>%
  summarise(Skewness = calculate_skewness(Score), .groups = "drop")
print(skewness_summary)

# Figure 6: Residual plot
linear_model <- lm(Popularity ~ Danceability, data = research_data)
residual_data <- research_data %>%
  mutate(Fitted = fitted(linear_model), Residual = residuals(linear_model))
residual_plot <- ggplot(residual_data, aes(Fitted, Residual)) +geom_point(colour = "#4472C4", alpha = 0.4, size = 1.8) +geom_hline(yintercept = 0, colour = "#D62728",linetype = "dashed", linewidth = 1) +
geom_smooth(method = "loess", formula = y ~ x,se = FALSE, colour = "#1DB954", linewidth = 1) +
  labs(title = "Residuals Against Fitted Values",subtitle = "Assessment of linearity and variance patterns",
    x = "Fitted Popularity Score", y = "Residual (Score Points)",
    caption = paste0(source_text,". Red: zero reference; green: LOESS trend."))
save_figure(residual_plot, "Figure_6_Residual_Plot")
Coefficient of determination and correlation matrix
r_squared <- unname(pearson_result$estimate)^2
print(r_squared)
print(r_squared * 100)
print(round(cor(research_data, method = "pearson"), 4))

# 7. Statistical hypothesis testing
# H0: Population Pearson correlation equals zero.
# H1: Population Pearson correlation does not equal zero.
pearson_result <- cor.test(research_data$Danceability,research_data$Popularity, method = "pearson", alternative = "two.sided", conf.level = 0.95)
spearman_result <- cor.test(research_data$Danceability,research_data$Popularity, method = "spearman",alternative = "two.sided", exact = FALSE)
print(pearson_result)
print(spearman_result)

# 8. Statistical results table
statistical_results <- tibble(
  Test = c("Pearson correlation", "Spearman correlation"),
  Sample_Size = nrow(research_data),
  Correlation = c(unname(pearson_result$estimate),unname(spearman_result$estimate)),Test_Statistic = c(unname(pearson_result$statistic),unname(spearman_result$statistic)),
  Degrees_of_Freedom = c(unname(pearson_result$parameter), NA_real_),
  P_Value = c(pearson_result$p.value, spearman_result$p.value),
  CI_Lower = c(pearson_result$conf.int[1], NA_real_),
  CI_Upper = c(pearson_result$conf.int[2], NA_real_),
  Significance_Level = alpha) %>%
  mutate(Decision = if_else(P_Value < alpha,
    "Reject H0", "Do not reject H0"))
print(statistical_results, width = Inf)
write_csv(statistical_results, "Results/Table_2_Correlation_Results.csv")


# 9. Final hypothesis decision
cat("\n===== HYPOTHESIS TESTING DECISION =====\n")
cat("Decision:", ifelse(pearson_result$p.value < alpha,
    "Reject H0", "Do not reject H0"), "\n")
cat("Sample size:", nrow(research_data), "\n")
cat("Pearson correlation:", round(pearson_result$estimate, 4), "\n")
cat("Spearman correlation:", round(spearman_result$estimate, 4), "\n")
cat("Pearson p-value:", pearson_result$p.value, "\n")
cat("R-squared:", round(r_squared, 4), "\n")
cat("Variation accounted for:", round(r_squared * 100, 2), "%\n")

# 10. Software environment and reproducibility
print(sessionInfo())
print(citation())
print(citation("tidyverse"))
print(citation("ggplot2"))
cat("\n===== ANALYSIS COMPLETED =====\n")

system2(
  "Rscript",
  args = "Analysis.R",
  stdout = "Report.log",
  stderr = "Report.log"
)
