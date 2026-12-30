players <- read.csv("data/players_cleaned.csv")

# Group players into UK vs Germany
uk <- c("England", "Scotland", "Wales", "Northern Ireland")
group <- ifelse(players$country_of_citizenship %in% uk, "UK", players$country_of_citizenship)
group <- factor(group, levels = c("UK", "Germany"))

ends_3or8 <- (players$height_in_cm %% 10) %in% c(3, 8) # TRUE if height ends in a 3 or an 8

p <- 0.2 # probability of success under H0 
num_iters <- 10^6 
set.seed(1) 

for (g in levels(group)) {
    in_group <- if (g == "All") seq_len(nrow(players)) else which(group == g)
    n <- length(in_group) # number of players
    obs_freq <- sum(ends_3or8[in_group]) # observed number ending in 3 or 8
    expectation <- n * p

    # simulate Y under H0
    y_results <- numeric(num_iters)
    for (i in 1:num_iters) {
        y_results[i] <- sum(runif(n) < p)
    }

    # values at least as far from the expectation as the observed value
    deviation <- abs(obs_freq - expectation)
    low_extreme <- floor(round(expectation - deviation, 6)) # round first to remove floating point error
    high_extreme <- ceiling(round(expectation + deviation, 6))
    extreme <- (0:n <= low_extreme) | (0:n >= high_extreme)

    counts <- table(factor(y_results, levels = 0:n)) 
    p_value <- (sum(counts[extreme]) + 1) / (num_iters + 1) # simulated p-value
    p_exact <- sum(dbinom(0:n, n, p)[extreme]) # exact p-value, as a check

    cat(g, ": n =", n, ", observed =", obs_freq, ", expected =", expectation,
        ", proportion =", round(obs_freq / n, 3),
        ", simulated p =", p_value, ", exact p =", signif(p_exact, 4), "\n")
    
    # UK : n = 2698 , observed = 890 , expected = 539.6 , proportion = 0.33 , simulated p = 9.99999e-07 , exact p = 1.594e-56 
    # Germany : n = 1393 , observed = 295 , expected = 278.6 , proportion = 0.212 , simulated p = 0.2840027 , exact p = 0.2838 
}