df <- read.csv("C:/Users/Ethnotech/Downloads/IPL2025Batters.csv")
View(df)

install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")

library(dplyr)
library(tidyr)
library(ggplot2)
library(corrplot)


# 1...----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Plot 1
hist(runs_data, 
     main = "1. Run Distribution Across the Tournament", 
     xlab = "Total Runs Scored", 
     ylab = "Number of Batters",
     col = "royalblue", border = "white",
     cex.main = 1.3, font.main = 2)






# 2..----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Get top 10 highest scores
top_10_runs <- sort(runs_data, decreasing = TRUE)[1:10]

# Plot 2
barplot(top_10_runs, 
        names.arg = paste("Rank", 1:10), 
        main = "2. Elite Performers: Top 10 Run Scorers", 
        xlab = "Player Standing", 
        ylab = "Runs Scored", 
        col = "forestgreen", border = "white",
        las = 1, cex.main = 1.3, font.main = 2)




# 3..----

runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Plot 3
boxplot(runs_data, 
        main = "3. Statistical Spread of Batting Scores", 
        ylab = "Runs Scored", 
        col = "gold", 
        border = "darkorange",
        horizontal = TRUE,
        cex.main = 1.3, font.main = 2)







# 4...----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Calculate the split
avg_val <- mean(runs_data, na.rm = TRUE)
above_avg <- sum(runs_data > avg_val, na.rm = TRUE)
below_avg <- sum(runs_data <= avg_val, na.rm = TRUE)

# Plot 4
pie(c(above_avg, below_avg), 
    labels = c(paste("Above Average\n(", above_avg, " Batters)", sep=""), 
               paste("Below Average\n(", below_avg, " Batters)", sep="")), 
    main = "4. Batter Performance vs Tournament Average", 
    col = c("#2ecc71", "#e74c3c"),
    cex.main = 1.3, font.main = 2)





# 5...----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Plot 5
plot(density(runs_data, na.rm = TRUE), 
     main = "5. Tournament Density Profile of Runs", 
     xlab = "Runs Scored", 
     ylab = "Density Probability",
     col = "darkred", lwd = 3,
     cex.main = 1.3, font.main = 2)





# 6...----
polygon(density(runs_data, na.rm = TRUE), col = "mistyrose")


# Safely pull the runs column
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Plot 6
stripchart(runs_data, 
           method = "jitter", 
           jitter = 0.2, 
           pch = 19, 
           main = "6. Dot Density: Individual Scoring Clusters", 
           xlab = "Runs Scored", 
           col = "darkblue",
           cex.main = 1.3, font.main = 2)





# 7...----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Get top 15 scores sorted lowest to highest for vertical stacking
top_15 <- sort(runs_data, decreasing = TRUE)[1:15]
reversed_15 <- rev(top_15)

# Plot 7
dotchart(reversed_15, 
         labels = paste("Rank", 15:1),
         main = "7. Performance Benchmarks: Top 15 Scores", 
         xlab = "Runs Scored",
         pch = 19, col = "purple", lcolor = "gray85",
         pt.cex = 1.3, cex.main = 1.3, font.main = 2)






# 8...----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]
sorted_runs <- sort(runs_data)

# Plot 8
plot(sorted_runs, type = "s",
     main = "8. Cumulative Performance Growth Curve", 
     xlab = "Batters (Sorted Lowest to Highest)", 
     ylab = "Runs Scored", 
     col = "darkorchid", lwd = 3,
     cex.main = 1.3, font.main = 2)


# 9...----
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Compute the distribution
ecdf_data <- ecdf(runs_data)

# Plot 9
plot(ecdf_data, 
     main = "9. Player Percentiles: Cumulative Distribution", 
     xlab = "Runs Scored", 
     ylab = "Proportion of League (Percentile)", 
     col = "darkcyan", lwd = 3, 
     verticals = TRUE, do.points = FALSE,
     cex.main = 1.3, font.main = 2)

# Reference line at 50% (The Median benchmark)
abline(h = 0.5, col = "gray50", lty = 2, lwd = 1.5)


#10...----
# Safely pull the runs column
runs_data <- df[, grep("Runs|runs|RUNS", colnames(df))]

# Plot 10
plot(runs_data, 
     main = "10. Sequential Run Profile & Squad Trend", 
     xlab = "Player Index (Row Number)", 
     ylab = "Runs Scored", 
     pch = 16, col = "deepskyblue3",
     cex.main = 1.3, font.main = 2)

# Add a smooth presentation trend line
lines(lowess(runs_data), col = "firebrick1", lwd = 3)
