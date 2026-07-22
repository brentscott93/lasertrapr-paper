library(data.table)
library(ggplot2)
library(cowplot)
library(ggtext)

set.seed(1993)

basesize <- 9
theme_set(theme_cowplot(basesize)+theme(plot.title = element_text(hjust = 0.5, size = 7)))

num_events <- 500
k0 <- 30 #rate
d <-  1.1
trap_stiffness <- 0.025
volts_to_nm <- 66
attach_rate <- 3
hz <- 20000

bell_eq <- function(F, k0, d){
  k0*exp((-F*d)/4.1)
}

all_f <- vector()
all_ton <- vector()
all_nm <- vector()
sim_data_list <- vector("list")
for(i in seq_len(num_events)){
  F <- round(runif(n = 1, min = 0, max = 8), 2) #pN for event
  exp_rate <- bell_eq(F, 30, 1)
  event_ton <- rexp( n = 1, rate = exp_rate)
  event_dp <- round(event_ton*hz, 0)
  event_nm <- F/trap_stiffness
  event_signal_motor <- rnorm(event_dp, 100+event_nm, sd = 1)
  event_signal_transducer <- rnorm(event_dp, 0, sd = 3)
#
  baseline_time <- rexp(n = 1, rate = attach_rate)+0.1
  baseline_dp <- round(baseline_time*hz)
  baseline_signal_motor <- rnorm(baseline_dp, 100, 10)
  baseline_signal_transducer <- rnorm(baseline_dp, 0, 8)
#
  motor <- c(baseline_signal_motor, event_signal_motor)
  transducer <- c(baseline_signal_transducer, event_signal_transducer)
  #
  sim_data_list[[i]] <- data.table(motor = motor,
                                  transducer = transducer)
  all_f[[i]] <- F
  all_ton[[i]] <- event_ton
  all_nm[[i]] <- event_nm
}


sim_data_list[[(i+1)]] <- data.table(
  motor = rnorm(10000, 100, 10),
  transducer = rnorm(10000, 0, 8)
)

sim_data <- rbindlist(sim_data_list)


sim_f_ton <- data.table(F = all_f, ton = all_ton)

## ggplot()+
##   geom_line(aes(x = seq_len(nrow(sim_data)), y = sim_data$motor))+
##   geom_line(aes(x = seq_len(nrow(sim_data)), y = sim_data$transducer))

## plot(all_f, all_ton, log = "y")
##
#uncomment to write simualation file
#
## write(paste0("k1: ", trap_stiffness), file = file.path("data", "simulated-data", "ifc-sim.txt"), append = TRUE)
## write(paste0("k2: ", trap_stiffness), file = file.path("data", "simulated-data", "ifc-sim.txt"), append = TRUE)
## #
## write(paste0("v2nm1: ", volts_to_nm), file = file.path("data", "simulated-data", "ifc-sim.txt"), append = TRUE)
## write(paste0("v2nm2: ", volts_to_nm), file = file.path("data", "simulated-data", "ifc-sim.txt"), append = TRUE)
## #
## write(paste0("hz: ", hz), file = file.path("data", "simulated-data", "ifc-sim.txt"), append = TRUE)
## write(paste0("FB-motor-bead: ", 1), file = file.path("data", "simulated-data", "ifc-sim.txt"), append = TRUE)
## fwrite(sim_data[, .(motor = motor/volts_to_nm,
##                      transducer = transducer/volts_to_nm)],
##        file = file.path("data", "simulated-data", "ifc-sim.txt"),
##        append = TRUE,
##        sep = "\t",
##        col.names = TRUE)



bell_model_base <- sapply(seq(0, 8, by = 0.01), bell_eq, k0 = 30, d = 1.1)
bell_model_base_df <- data.table(x = seq(0, 8, by = 0.01),
                                 y = 1/bell_model_base)

gg_a <-
ggplot()+
  geom_line(data = bell_model_base_df, aes(x, y))+
  xlab("Force (pN)")+
  ylab("Attachment Duration (s)")+
  coord_cartesian(ylim = c(0, 1.5))+
  ggtitle("Define a Bell-Evans Model")

gg_a2 <- gg_a+
  geom_richtext(aes(x = 0,
                    y = 1.5,
                hjust = 0,
                vjust = 1,
                label = "y = k<sub>0</sub> + exp(Fd/kT) <br> k<sub>0</sub> = 30 s<sup>-1</sup> <br> d = 1.1 nm"),
                color = "black",
                label.color = "white",
                size = 3)



gg_b <-
  gg_a +
  geom_point(aes(x = all_f, y = all_ton), alpha = 0.8, shape = 16)+
  ggtitle("Sample distribution to generate binding events")+
  coord_cartesian(ylim = c(0, 1.5))


gg_c <-
ggplot(sim_data[1:60000], aes(x = 1:60000/hz))+
  geom_line(aes(y = motor))+
  geom_line(aes(y = transducer))+
  ggtitle("Simulate isometric force clamp data")+
  xlab("Time (s)")+
  ylab("Position (nm)")


ifc_sim_plot <- readRDS("data/simulated-data/project_lasertrapr-paper_ifc_simulations/summary/figures/2025-12-16_ifc-bell-plots.rds")
ifc_fit_lines <- fread("data/simulated-data/project_lasertrapr-paper_ifc_simulations/summary/2025-12-16_ifc-predict-line.csv")

ifc_measured_events <- fread("data/simulated-data/project_lasertrapr-paper_ifc_simulations/summary/2025-12-16_project_lasertrapr-paper_ifc_simulations_all-measured-events.csv")
ifc_ribbon <- fread("data/simulated-data/project_lasertrapr-paper_ifc_simulations/summary/2025-12-16_ifc-ci-ribbon.csv")

gg_d <- ifc_sim_plot+
  geom_line(data = ifc_fit_lines, aes(x = F, y = t), color = "#FF303e")+
  scale_y_continuous()+
  ggtitle("Data analyzed, fit, and plot exported from app")+
  coord_cartesian(ylim = c(0, 1.5))+
  theme_cowplot(basesize)+
  theme(plot.title = element_text(hjust = 0.5, size = 7),
        legend.position = "none",
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(color = "white"))

gg_d$layers[[2]]$aes_params$size <- 3

gg_d_final <-
gg_d +
  geom_point(aes(x = all_f, y = all_ton), color = "black", size = 0.5, alpha = 0.5, shape = 16)+
  geom_line(data = ifc_fit_lines, aes(x = F, y = t),
            color = "#FF303e",
            linewidth = 1)+
  geom_ribbon(data = ifc_ribbon,
              aes(x = F, ymin = tmin, ymax = tmax), alpha = 0.2, fill = "#FF303e")+
  geom_line(data = bell_model_base_df, aes(x, y), linewidth = 0.5)

plot_grid(gg_a2, gg_b, gg_c, gg_d_final, labels = letters, ncol = 1)

png("img/figure-5.png", width = 3.5, height = 7.5, units = "in", res = 300)
plot_grid(gg_a2, gg_b, gg_c, gg_d_final, labels = letters, ncol = 1, label_size = 10)
dev.off()




## ggplot()+
##   geom_point(data = ifc_measured_events, aes(x = force_pn, time_on_s), color = "#FF303e", size = 3)+
##   geom_point(aes(x = all_f, y = all_ton), color = "black", size = 1.5)+
##   geom_line(data = ifc_fit_lines, aes(x = F, y = t),
##             color = "#FF303e",
##             linewidth = 1.5)+
##   geom_ribbon(data = ifc_ribbon,
##               aes(x = F, ymin = tmin, ymax = tmax), alpha = 0.2, fill = "#FF303e")+
##   geom_line(data = bell_model_base_df, aes(x, y), size = 1)
