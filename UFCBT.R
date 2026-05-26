library(dplyr)
large_dataset <- read.csv("/Users/SMGT 430 Data/large_dataset.csv")
# dataset containing all UFC fights and all weight classes until beginning of 2024
cleaned_data <- large_dataset[, 2:5] 
# only keeps columns 2-5, which are the only columns relevant to the project
remaining_data <- read.csv("/Users/SMGT 430 Data/UFCBradleyTerry.csv")
# dataset I manually compiled containing all UFC lightweight fights from beginning of 2024 to present
remaining_data <- remaining_data |>
  mutate(winner = ifelse(winner == r_fighter, 1, 0))
# converts winner column to either a 1 or 0, 1 being if the red corner fighter wins and 0 being the blue corner fighter
lightweight_fights <- cleaned_data |>
  filter(weight_class == "Lightweight")
# only includes lightweight fights from the larger dataset
lightweight_fights <- lightweight_fights |>
  mutate(winner = ifelse(winner == "Red", 1, 0))
# converts winner column to either a 1 or 0, 1 being if the red corner fighter wins and 0 being the blue corner fighter
lightweight_fights <- lightweight_fights[, 1:3]
# removes weight class column as it is no longer needed
combined_dataset <- rbind(remaining_data, lightweight_fights)
# combines both datasets together
# creating a standing where each fighter has their wins and losses and total # of fights
standings_r <- combined_dataset |>
  group_by(r_fighter) |>
  summarize(wins = sum(winner),games = n()) |>
  ungroup()

standings_r <- standings_r |> mutate(losses = games - wins)

standings_b <- combined_dataset |>
  group_by(b_fighter) |>
  summarize(losses = sum(winner),games = n()) |>
  ungroup()

standings_b <- standings_b |> mutate(wins = games - losses)

standings <- standings_r |>
  full_join(standings_b, by = c("r_fighter" = "b_fighter")) |>
  mutate(wins = coalesce(wins.x,0) + coalesce(wins.y,0),
         losses = coalesce(losses.x,0) + coalesce(losses.y,0),
         games = coalesce(games.x,0) + coalesce(games.y,0)) |>
  select(r_fighter, wins,losses,games)

all_fighters <- sort(unique(c(combined_dataset$r_fighter, combined_dataset$b_fighter)))

combined_dataset$r_fighter <- factor(combined_dataset$r_fighter, levels = all_fighters)
combined_dataset$b_fighter <- factor(combined_dataset$b_fighter, levels = all_fighters)

fighters_red_matrix  <- model.matrix(~ r_fighter, data = combined_dataset)
fighters_blue_matrix <- model.matrix(~ b_fighter, data = combined_dataset)

fight_matrix <- fighters_red_matrix - fighters_blue_matrix
fight_data <- as.data.frame(fight_matrix[,-1])
names(fight_data) <- sort(unique(c(combined_dataset$r_fighter, combined_dataset$b_fighter)))[-1]
logistic_model <- glm(combined_dataset$winner ~ ., data = fight_data, family = binomial())
summary(logistic_model)
logistic_model$coefficients[is.na(logistic_model$coefficients)] <- 0
beta <- coef(logistic_model)
#evaluating win prob of next upcoming fight
e = beta["`Charles Oliveira`"] - beta["`Mateusz Gamrot`"]
e = as.numeric(e)
exp(e) / (1 + exp(e))

#evaluating win prob of champion vs top contender according to model
e = beta["`Ilia Topuria`"] - beta["`Paddy Pimblett`"]
e = as.numeric(e)
exp(e) / (1 + exp(e))

#evaluating win prob of two other top contenders
e = beta["`Justin Gaethje`"] - beta["`Arman Tsarukyan`"]
e = as.numeric(e)
exp(e) / (1 + exp(e))

#evaluating win prob of two former champions
e = beta["`BJ Penn`"] - beta["`Frankie Edgar`"]
e = as.numeric(e)
exp(e) / (1 + exp(e))
model1 <- lm(beta ~ standings$wins)
summary(model1)
plot(standings$wins, beta, xlab = "Number of Wins", ylab = "Beta Value", main = "Number of Wins vs Beta Value")
abline(model1, col = "red")
model2 <- lm(beta ~ standings$losses)
summary(model2)
plot(standings$losses, beta, xlab = "Number of Losses", ylab = "Beta Value", main = "Number of Losses vs Beta Value")
abline(model2, col = "red")
beta <- sort(beta, decreasing = TRUE)
barplot(head(beta, 10), main = "Top Fighters by Beta", xlab = "Fighter Name", ylab = "Beta Value", col = "darkgreen", cex.names = 0.8)
barplot(tail(beta, 10), main = "Top Fighters by Beta", xlab = "Fighter Name", ylab = "Beta Value", col = "darkred", cex.names = 0.8)
top_15_contenders_beta <- c(beta["`Ilia Topuria`"], beta["`Islam Makhachev`"], beta["`Arman Tsarukyan`"],
                            beta["`Max Holloway`"], beta["`Charles Oliveira`"], beta["`Justin Gaethje`"],
                            beta["`Dan Hooker`"], beta["`Paddy Pimblett`"], beta["`Mateusz Gamrot`"],
                            beta["`Beneil Dariush`"], beta["`Rafael Fiziev`"], beta["`Renato Moicano`"],
                            beta["`Michael Chandler`"], beta["`Benoit Saint Denis`"], beta["`Grant Dawson`"],
                            beta["`Mauricio Ruffy`"])
barplot(top_15_contenders_beta, main = "Top 15 Contenders in Lightweight Division", xlab = "Fighter Name", ylab = "Beta Value", col = "blue", cex.names = 0.67)
previous_champions_beta <- c(beta["`Jens Pulver`"], beta["`Sean Sherk`"], beta["`BJ Penn`"],
                             beta["`Frankie Edgar`"], beta["`Benson Henderson`"], beta["`Anthony Pettis`"],
                             beta["`Rafael Dos Anjos`"], beta["`Eddie Alvarez`"], beta["`Conor McGregor`"],
                             beta["`Khabib Nurmagomedov`"], beta["`Charles Oliveira`"], beta["`Islam Makhachev`"],
                             beta["`Ilia Topuria`"])
previous_champions_beta <- sort(previous_champions_beta, decreasing = TRUE)
barplot(previous_champions_beta, main = "Previous UFC Lightweight Champions' Betas", xlab = "Fighter Name", ylab = "Beta Value", col = "blue", cex.names = 0.7)
