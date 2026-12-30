players <- read.csv("data/players_cleaned.csv")
countries <- read.csv("data/countries_grouped.csv")

players$group <- countries$group[match(players$country_of_citizenship, countries$country)]
players$value_m <- players$market_value_in_eur/10^6

plot_data <- players[players$group %in% c("A", "B") & !is.na(players$value_m) & players$value_m > 0, ]

group_colours <- c(A = "blue", B = "red")
set.seed(1)

png("Q2/heights_vs_value.png", width = 16, height = 7, units = "cm", res = 300, pointsize = 10)
par(mfrow = c(1, 2), mar = c(3.2, 3.6, 1.6, 0.4), mgp = c(2.1, 0.6, 0)) # two plots side by side

for (g in c("A", "B")) {
    d <- plot_data[plot_data$group == g, ]
    plot(d$value_m, jitter(d$height_in_cm, amount = 0.3), 
         log = "x", xaxt = "n",
         pch = 16, cex = 0.5, col = adjustcolor(group_colours[g], alpha.f = 0.3), 
         xlim = range(plot_data$value_m), ylim = range(plot_data$height_in_cm), 
         xlab = "Market value (million euros, log scale)",
         ylab = "Player height (cm)")
    axis(1, at = 10^(-2:2), labels = c("0.01", "0.1", "1", "10", "100"))
    mtext(paste0("Group ", g, " (n = ", nrow(d), ")"), side = 3, line = 0.3)
}

dev.off()

cat(sapply(split(plot_data, plot_data$group), function(d) cor(d$height_in_cm, d$value_m, method = "spearman")))
# .000887261 -0.01453929