# load players data
players <- read.csv(gzfile("data/players.csv.gz"), stringsAsFactors = FALSE)

# Clean player data - active in the 2025 season, drop missing heights, drop impossible height values
LB <- 100
UB  <- 250
players_cleaned <- subset(
  players,
  last_season == 2025 & height_in_cm >= LB & height_in_cm <= UB,
  select = c(player_id, name, height_in_cm, country_of_citizenship, current_club_name)
)
keep <- c("player_id", "name", "height_in_cm", "country_of_citizenship", "current_club_name")
players <- players[, keep]

# export to csv
write.csv(players_cleaned, "data/players_cleaned.csv", row.names = FALSE)
