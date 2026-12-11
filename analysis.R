# 7COM1079 Group 26 - dataset ds212: country_wise_latest.csv
# RQ: Is there a difference in the mean of Deaths / 100 Cases between Europe and Africa?
# How to run: put this file in the same folder as country_wise_latest.csv,
# set that folder as the working directory (RStudio: Session > Set Working Directory),
# then click "Source".

covid <- read.csv("country_wise_latest.csv", check.names = FALSE)
cat("Rows:", nrow(covid), " Columns:", ncol(covid), "\n")

# Keep only the two WHO regions we compare (filtering done in R, not Excel)
sub <- subset(covid, `WHO Region` %in% c("Europe", "Africa"))
sub$Region <- factor(sub$`WHO Region`, levels = c("Europe", "Africa"))
sub$DeathRate <- sub$`Deaths / 100 Cases`
print(table(sub$Region))
print(aggregate(DeathRate ~ Region, data = sub,
                FUN = function(x) round(c(mean = mean(x), median = median(x), sd = sd(x)), 2)))

# ---- Plot functions ----
draw_boxplot <- function() {
  old <- par(mar = c(5, 5.5, 4, 2)); on.exit(par(old))   # room for the side label
  boxplot(DeathRate ~ Region, data = sub, col = c("#9ecae1", "#fdae6b"),
          ylim = c(0, max(sub$DeathRate) * 1.4),   # empty space at the top for the values
          main = "COVID-19 deaths per 100 confirmed cases:\nEurope vs Africa",
          xlab = "WHO Region",
          ylab = "COVID-19 deaths per\n100 confirmed cases (%)")
  means <- tapply(sub$DeathRate, sub$Region, mean)
  medians <- tapply(sub$DeathRate, sub$Region, median)
  points(1:2, means, pch = 23, bg = "red", col = "black", cex = 1.6)   # mean = red diamond
  legend("topleft", bty = "n", cex = 0.85,                              # values
         legend = sprintf("%s: Mean = %.2f, Median = %.2f", names(means), means, medians))
  legend("topright", legend = c("Median (thick line)", "Mean (red diamond)"),
         lty = c(1, NA), lwd = c(3, NA), pch = c(NA, 23), pt.bg = c(NA, "red"), bty = "n", cex = 0.85)
}
draw_histogram <- function() {
  old <- par(mar = c(5, 5.5, 4, 2)); on.exit(par(old))
  x <- sub$DeathRate
  top <- ceiling(max(hist(x, breaks = 15, plot = FALSE)$counts) / 5) * 5   # y-axis covers tallest bar
  h <- hist(x, breaks = 15, col = "#deebf7", border = "black",
            ylim = c(0, top), xlim = c(0, 18), xaxt = "n",   # x-axis extends beyond the data
            main = "Distribution of COVID-19 deaths per 100 confirmed cases\n(Europe and Africa, n = 104 countries)",
            xlab = "COVID-19 deaths per 100 confirmed cases (%)",
            ylab = "Frequency (number of countries)")
  axis(1, at = seq(0, 18, 2))
  xfit <- seq(min(x), max(x), length = 200)
  yfit <- dnorm(xfit, mean = mean(x), sd = sd(x)) * diff(h$mids[1:2]) * length(x)
  lines(xfit, yfit, col = "blue", lwd = 2)   # normal curve overlay
  legend("topright", legend = "Normal curve", col = "blue", lwd = 2, bty = "n")
}

# 1. Boxplot (shows outliers) - on screen and saved as PNG
draw_boxplot()
png("boxplot.png", width = 1600, height = 1200, res = 200); draw_boxplot(); dev.off()

# 2. Histogram of the dependent variable with normal curve - on screen and saved
draw_histogram()
png("histogram.png", width = 1600, height = 1200, res = 200); draw_histogram(); dev.off()

# Normality check (supports what the histogram shows)
print(shapiro.test(sub$DeathRate))

# Data is not normally distributed -> non-parametric Wilcoxon / Mann-Whitney U test
result <- wilcox.test(DeathRate ~ Region, data = sub)
print(result)
if (result$p.value < 0.05) {
  cat("p < 0.05: reject the null hypothesis\n")
} else {
  cat("p >= 0.05: fail to reject the null hypothesis\n")
}
