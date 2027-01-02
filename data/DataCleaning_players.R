# load players data
players <- read.csv(gzfile("data/players.csv.gz"), stringsAsFactors = FALSE)

# Clean player data - drop missing heights, impossible height values, and blank nationalities
LB <- 100
UB  <- 250
players_cleaned <- subset(
  players,
  height_in_cm >= LB & height_in_cm <= UB & country_of_citizenship != "",
  select = c(player_id, name, height_in_cm, country_of_citizenship, current_club_name, 
  current_club_domestic_competition_id, market_value_in_eur, last_season, position, date_of_birth)
)

turkiye <- players_cleaned$country_of_citizenship == "Türkiye"
players_cleaned$country_of_citizenship[turkiye] <- "Turkey"

no_league <- players_cleaned$current_club_domestic_competition_id == ""
players_cleaned$current_club_domestic_competition_id[no_league] <- "Unknown"

# export to csv
write.csv(players_cleaned, "data/players_cleaned.csv", row.names = FALSE)
