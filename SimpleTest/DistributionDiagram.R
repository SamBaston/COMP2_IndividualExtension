players <- read.csv("data/players_cleaned.csv")

# Group players into UK vs Germany
uk <- c("England", "Scotland", "Wales", "Northern Ireland")
group <- ifelse(players$country_of_citizenship %in% uk, "UK", players$country_of_citizenship)
group <- factor(group, levels = c("UK", "Germany"))
n <- table(group) 
counts <- table(group, factor(players$height_in_cm, levels = 170:200)) 
pct <- 100 * counts / as.vector(n) # convert to % of each group

png("SimpleTest/heights_UKvsGermany.png", width = 16, height = 6, units = "cm", res = 300, pointsize = 10)
par(mar = c(3.2, 3.6, 0.4, 0.4), mgp = c(2.1, 0.6, 0))
bar_colours <- c("steelblue", "orange") # UK, Germany
barplot(pct, beside = TRUE, col = bar_colours,
        las = 2, cex.names = 0.8, 
        xlab = "Player height (cm)",
        ylab = "Players in group (%)", ylim = c(0, max(pct) * 1.1))
legend("topleft", bty = "n", cex = 0.9,
       fill = bar_colours,
       legend = paste0(names(n), " (n = ", as.vector(n), ")"))
dev.off()