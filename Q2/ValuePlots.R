players <- read.csv("data/players_cleaned.csv")
countries <- read.csv("data/countries_grouped.csv")

players$group <- countries$group[match(players$country_of_citizenship, countries$country)]
players$value_m <- players$market_value_in_eur/10^6

plot_data <- players[players$group %in% c("A", "B") & !is.na(players$value_m) & players$value_m > 0, ]

group_colours <- c(A = "steelblue", B = "orange")
set.seed(1)

# Scatterplot
# Scatterplot
png("Q2/Value_AvsB_scatter.png", width = 16, height = 7, units = "cm", res = 300, pointsize = 10)
par(mfrow = c(1, 2), mar = c(3.2, 3.6, 1.6, 0.4), mgp = c(2.1, 0.6, 0)) # two plots side by side
for (g in c("A", "B")) {
    d <- plot_data[plot_data$group == g, ]
    plot(jitter(d$height_in_cm, amount = 0.3), d$value_m,
         log = "y", yaxt = "n",
         pch = 16, cex = 0.5, col = adjustcolor(group_colours[g], alpha.f = 0.3), 
         xlim = range(plot_data$height_in_cm), ylim = range(plot_data$value_m), 
         xlab = "Player height (cm)",
         ylab = "Market value (million euros, log scale)")
    axis(2, at = 10^(-2:2), labels = c("0.01", "0.1", "1", "10", "100"))
    mtext(paste0("Group ", g, " (n = ", nrow(d), ")"), side = 3, line = 0.3)
}
dev.off()

cat(sapply(split(plot_data, plot_data$group), function(d) cor(d$height_in_cm, d$value_m, method = "spearman")))
# -0.000887261 -0.0161257

# Barplot
group_AB <- factor(plot_data$group, levels = c("A", "B"))
height_cm <- factor(plot_data$height_in_cm, levels = 170:195)

avg_value <- tapply(plot_data$value_m, list(group_AB, height_cm), median) 

png("Q2/Value_AvsB_bar.png", width = 16, height = 6, units = "cm", res = 300, pointsize = 10)
par(mar = c(3.2, 3.6, 0.4, 0.4), mgp = c(2.1, 0.6, 0))
bar_colours <- c("steelblue", "orange") 
barplot(avg_value, beside = TRUE, col = bar_colours,
        las = 2, cex.names = 0.8,
        xlab = "Player height (cm)",
        ylab = "Median value (million euros)", ylim = c(0, max(avg_value, na.rm = TRUE) * 1.2)) 
legend("topleft", bty = "n", cex = 0.9, horiz = TRUE,
       fill = bar_colours,
       legend = paste("Group", rownames(avg_value)))
dev.off()