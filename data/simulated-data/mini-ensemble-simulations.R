library(data.table)

baseline <- rnorm(2500, 0 , 8)

event <- rnorm(1000, 0, 3)

slope <- 0.03*(1:1000)

event2 <- (event+slope)+10

sim_mini_simple <- c(rep(c(baseline, event2), 100), baseline)

plot(sim_mini_simple[1:7500])

fwrite(data.frame(y = sim_mini_simple), "data/simulated-data/simple-mini-simulation.csv")
