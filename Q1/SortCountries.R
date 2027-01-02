players <- read.csv("data/players_cleaned.csv")

ends_3or8 <- (players$height_in_cm %% 10) %in% c(3, 8) # TRUE if height ends in a 3 or an 8

n <- tapply(ends_3or8, players$country_of_citizenship, length) # number of players in each country
k <- tapply(ends_3or8, players$country_of_citizenship, sum) # number of players in each country whose height ends in a 3 or an 8

# starting guesses
w <- 0.3
p_A <- 0.4
p_B <- 0.2

for (i in 1:1000) {
    # probability of each country belonging to group A, given the current guesses
    like_A <- w * dbinom(k, n, p_A)
    like_B <- (1 - w) * dbinom(k, n, p_B)
    prob_A <- like_A / (like_A + like_B)

    # update guesses
    w <- mean(prob_A)
    p_A <- sum(prob_A * k) / sum(prob_A * n)
    p_B <- sum((1 - prob_A) * k) / sum((1 - prob_A) * n)
}

cat("w =", round(w, 3), ", p_A =", round(p_A, 3), ", p_B =", round(p_B, 3), "\n")
# w = 0.109 , p_A = 0.341 , p_B = 0.216

countries_grouped <- data.frame(
    country = names(n),
    n = as.vector(n),
    k = as.vector(k),
    proportion = round(as.vector(k / n), 3),
    prob_A = round(as.vector(prob_A), 3),
    group = ifelse(n < 30, "unclear", ifelse(prob_A >= 0.9, "A", ifelse(prob_A <= 0.1, "B", "unclear")))
)
countries_grouped <- countries_grouped[order(-countries_grouped$prob_A), ] # most likely group A first

write.csv(countries_grouped, "data/countries_grouped.csv", row.names = FALSE)