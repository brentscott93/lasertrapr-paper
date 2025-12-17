library(data.table)
library(ggplot2)
library(cowplot)
library(RcppRoll)
library(RColorBrewer)

basesize <- 6
theme_set(theme_cowplot(basesize)+theme(plot.title = element_text(hjust = 0.5, size = 7)))

trap_data <- fread("data/scott-marang-2021_myoV-WT/trap-data.csv")


hz <- 5000

raw_data <- trap_data[1:30000,
                      .(Time = 1:30000/hz,
                        nm = processed_bead)]


gg_a <-
ggplot(raw_data)+
  geom_line(aes(x = Time,
                y = nm), linewidth = 0.4)+
  draw_line(x = c(-0.1, -0.1),
            y = c(-20, 20),
            color = "black" )+
  draw_line(x = c(0, 1),
            y = rep(min(raw_data$nm)-5, 2),
            color = "black" )+
  annotate("text", x = -0.1, y = 0, label = "40 nm", vjust = -0.5, angle = 90, size = 3)+
  annotate("text", x = 0.5, y = min(raw_data$nm)-5, vjust = 1.25, label = "1 s", size = 3)+
  coord_cartesian(y = c(min(raw_data$nm-20), NA))+
  ggtitle("Single molecule experimental dataset")+
  theme_void(base_size = basesize)+
  theme(
    plot.title = element_text(hjust = 0.5, size = 7, face = "bold")
  )

## running windows
w_width <- 150
run_mean <- na.omit(RcppRoll::roll_meanl(trap_data$processed_bead, n = w_width, by = w_width/2))
run_var <- na.omit(RcppRoll::roll_varl(trap_data$processed_bead, n = w_width, by = w_width/2))

running_table <- data.table(run_mean = run_mean,
                            run_var = run_var)


gg_b <-
ggplot(running_table)+
  geom_point(aes(run_mean, run_var), shape = 16, alpha = 0.35, size = 0.5)+
  xlab("Mean (nm)")+
  ylab("Variance")+
  ggtitle("Running window transformation")


## hidden markov model
#make guesses of how the 2 guassians will be distributed
sd_run_mean <- sd(run_mean)
mean_run_var <- mean(run_var)
sd_run_var <- sd(run_var)

hmm_initial_parameters <- c(0.98, 0.02,      #Initial state probabilities
                            0.98, 0.02,      #transition probs s1 to s1/s2. These are guesses knowing they are stable states
                            0.02, 0.98)      #transition probs s2 to s1/s2. Again a guess
hmm_initial_parameters
estimate_hmm_gaussians <- c(mean_run_var, sd_run_var, 0, sd_run_mean,
                            mean_run_var/2, sd_run_var/2, 5, sd_run_mean)


#there is some random number generating with certain parameters so set.seed to replicate results
#if random.start = T, but here is set to FALSE
set.seed(1234)

#define HM-Model
hmm <- depmixS4::depmix(list(run_var~1,
                             run_mean~1),
                 data = running_table,
                 nstates = 2,
                 family = list(stats::gaussian(),
                               stats::gaussian()))

hmm <- depmixS4::setpars(hmm, c(hmm_initial_parameters, estimate_hmm_gaussians))

hmm_fit <- depmixS4::fit(hmm, emcontrol = depmixS4::em.control(random.start = FALSE), verbose=F)

hmm_sum_fit <- summary(hmm_fit)
hmm_posterior <- depmixS4::posterior(hmm_fit, type = "viterbi")


running_table[, State := as.factor(hmm_posterior$state)]

gg_c <-
  ggplot(running_table) +
  geom_point(aes(run_mean, run_var, color = State), alpha = 0.35, shape = 16, size = 0.5)+
  xlab("Mean (nm)")+
  ylab("Variance")+
  scale_color_manual(values = brewer.pal(3, "Dark2"))+
  ggtitle("HM-Model performs state classification")



#changepoint
#finds lengths of events in number of running windows
run_length_encoding <- rle(hmm_posterior$state)

#converting to a tibble
rle_object <- as.data.table(do.call("cbind", run_length_encoding))
rle_object[, cumsum := cumsum(lengths)]

conversion <- round(length(trap_data$processed_bead)/length(running_table$run_mean), 0)

event1_start_estimate <- c(floor((rle_object$cumsum[5]-1)*conversion), ceiling((rle_object$cumsum[5])*conversion))
event_start <- raw_data[event1_start_estimate[1]:event1_start_estimate[2]]
event_start[, dp := .I]

event1_stop_estimate <- c(floor((rle_object$cumsum[6]+0.5)*conversion), ceiling((rle_object$cumsum[6]+2)*conversion))
event_stop <- raw_data[event1_stop_estimate[1]:event1_stop_estimate[2]]
event_stop[, dp := .I]

cpt_start <- changepoint::cpt.meanvar(event_start$nm)
cpt_stop <- changepoint::cpt.meanvar(event_stop$nm)

cpt_start <- changepoint::cpts(cpt_start)
cpt_stop <- changepoint::cpts(cpt_stop)

gg_start <-
  ggplot(event_start)+
  geom_line(aes(x = dp, y = nm ))+
  geom_vline(xintercept = cpt_start, color = "green")+
    xlab("Datapoints")+
  ## ggtitle("Start of event window")+
    theme_linedraw(basesize)+
    theme(
      plot.title = element_text(hjust = 0.5, size = 9)
     )


gg_stop <-
  ggplot(event_stop)+
  geom_line(aes(x = dp, y = nm ))+
  geom_vline(xintercept = cpt_stop, color = "red")+
    xlab("Datapoints")+
  ## ggtitle("End of event window")+
    scale_y_continuous(position = "right")+
    theme_linedraw(basesize)+
  theme(
      plot.title = element_text(hjust = 0.5, size = 9)
  )

title_d <- ggdraw() +
  draw_label(
    "Changepoint applied into transition windows",
    fontface = 'bold',
    size = 7,
    x = 0.5,
    vjust = 0.5
    )+
   theme(
    # add margin on the left of the drawing canvas,
    # so title is aligned with left edge of first plot
    plot.margin = margin(0, 0, 0, 0)
  )


gg_cp <- plot_grid(gg_start, gg_stop, nrow = 1)

gg_d <- plot_grid(title_d, gg_cp, nrow = 2, rel_heights = c(0.105, 1))



## row1 <- plot_grid(gg_a, gg_b, nrow  = 1, labels = c("a", "b"), rel_widths = c(2, 1))
row2 <- plot_grid(gg_b, gg_c, gg_d, nrow = 1, labels = c("b", "c", "d"), rel_widths = c(1, 1.25, 1.5), label_size = 10)


raw_data[, population := "baseline"]
raw_data[, time_dp := .I]

measured_events <- data.table::fread("data/scott-marang-2021_myoV-WT/measured-events.csv")
measured_events <- measured_events[cp_event_start_dp >= 1 & cp_event_stop_dp <= 30000]

events <- list()
for(i in 1:nrow(measured_events)){
  event_data <- raw_data[time_dp >= measured_events$start[[i]] & time_dp <= measured_events$stop[[i]]]
  event_data[, population := paste0("event", measured_events$index[[i]])]
  events[[i]] <- event_data[, .(time_dp, population, nm)]
}
events <- data.table::rbindlist(events)

all_data <- raw_data[, .(time_dp, nm, population)] |> rbind(events)


analyzed_trace <-
ggplot(all_data, aes(time_dp/hz, nm, color = population))+
  geom_line(size = 0.4)+
  scale_color_manual(values = c("black", rep(brewer.pal(3, "Dark2")[2], nrow(measured_events))))+
  draw_line(x = c(-0.1, -0.1),
            y = c(-20, 20),
            color = "black" )+
  draw_line(x = c(0, 1),
            y = rep(min(raw_data$nm)-5, 2),
            color = "black" )+
  annotate("text", x = -0.1, y = 0, label = "40 nm", vjust = -0.5, angle = 90, size = 3)+
  annotate("text", x = 0.5, y = min(raw_data$nm)-5, vjust = 1.25, label = "1 s", size = 3)+
  coord_cartesian(y = c(min(raw_data$nm-20), NA))+
  ggtitle("Experimental dataset analyzed")+
  theme_void(base_size = basesize)+
  theme(
    plot.title = element_text(hjust = 0.5, size = 7, face = "bold"),
    legend.position = "none"
  )


#sim hitch color #0063BF
#sim no hitch color# #BF071D

sim_colorz <- c("#0063BF", "#BF071D")

sim_hitch_trace <- readRDS("data/simulated-data/5nm-step_2nm-hitch_70-hz-adp_5-hz-atp_simulations_2023-08-10_obs-01_52.2075-53.2227.rds")+
  draw_line(x = c(-0.02, -0.02),
            y = c(-20, 20),
            color = "black" )+
  draw_line(x = c(0, 0.5),
            y = rep(-30, 2),
            color = "black" )+
  annotate("text", x = -0.02, y = 0, label = "40 nm", vjust = -0.5, angle = 90, size = 3)+
  annotate("text", x = 0.25, y = -30, vjust = 1.25, label = "0.5 s", size = 3)+
  coord_cartesian(ylim = c(-40, NA), xlim = c(-0.1, NA))+
  ggtitle("Sim data with substeps")+
  theme_void(base_size = basesize)+
  theme(
    plot.title = element_text(hjust = 0.5, size = 7, face = "bold"),
    legend.position = "none"
  )


## sim_hitch_trace


sim_no_hitch_trace <- readRDS("data/simulated-data/7nm-step-no-hitch_200ms-on_simulations_2023-08-10_obs-02_64.0583-64.8437.rds")+
  draw_line(x = c(-0.02, -0.02),
            y = c(-20, 20),
            color = "black" )+
  draw_line(x = c(0, 0.5),
            y = rep(-35, 2),
            color = "black" )+
  annotate("text", x = -0.02, y = 0, label = "40 nm", vjust = -0.5, angle = 90, size = 3)+
  annotate("text", x = 0.25, y = -35, vjust = 1.25, label = "0.5 s", size = 3)+
  coord_cartesian(ylim = c(-45, NA), xlim = c(-0.1, NA))+
  ggtitle("Sim data with no substeps")+
  theme_void(base_size = basesize)+
  theme(
    plot.title = element_text(hjust = 0.5, size = 7, face = "bold"),
    legend.position = "none"
  )

## sim_no_hitch_trace

gg_sim_trace <- plot_grid(sim_hitch_trace, sim_no_hitch_trace, labels = c("f", "g"), label_size = 10, nrow = 1)

sim_ee <- readRDS("data/simulated-data/2023-08-10_13-20-19.731603_ensemble-average-plot.rds")+
  xlab("Relative Time (s)")+
  ylab("Position (nm)")+
  ggtitle("Post-synchronization ensemble averages")+
  theme_cowplot(basesize)+
  theme(plot.title = element_text(hjust = 0.5, size = 7, face = "bold"),
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(size = 7, face = "bold", color  = "white"),
        legend.position = "none"
    )
## sim_ee

sim_traces_and_ee <- plot_grid(gg_sim_trace, sim_ee, nrow = 2, labels = c(NA, "h"), label_size = 10, rel_heights = c(1, 2))


top <- plot_grid(gg_a,
          row2,
          analyzed_trace,
          nrow = 3, rel_heights = c(0.6, 0.85, 0.6), labels = c("a", NA, "e"), label_size = 10)



sim_all_meaured_events <- fread("/home/brent/git/lasertrapr-paper/data/simulated-data/2023-08-10_project_lasertrapr-paper-fig2-simulations_all-measured-events.csv")


seven_norm <- data.frame(x = rnorm(1000, 7, sd = sd(sim_all_meaured_events$displacement_nm)))

gg_total_step <-
  ggplot(sim_all_meaured_events)+
  stat_ecdf(aes(x = displacement_nm, color = conditions), show.legend = FALSE, pad = FALSE)+
  stat_ecdf(data = seven_norm, aes(x = x), color = "black", linetype = "dashed")+
  xlab("Displacement (nm)")+
  ylab("Cumulative Probability")+
  ggtitle("Total Displacement")+
  scale_color_manual(values = sim_colorz)

gg_ton <-
  ggplot(sim_all_meaured_events)+
  stat_ecdf(aes(x = time_on_ms, color = conditions), show.legend = FALSE, pad = FALSE)+
  xlab("Time (ms)")+
  ylab("Cumulative Probability")+
  ggtitle("Attachment Duration")+
  scale_color_manual(values = sim_colorz)


substeps <- fread("data/simulated-data/2023-08-10_figure-2_ensemble-average-substeps.csv")

gg_substep1 <-
ggplot(substeps)+
  stat_ecdf(aes(x = substep_1_nm, color = conditions), show.legend = FALSE, pad = FALSE)+
  xlab("Displacement (nm)")+
  ylab("Cumulative Probability")+
  ggtitle("Substep 1")+
  scale_color_manual(values = sim_colorz)

gg_substep2 <-
ggplot(substeps)+
  stat_ecdf(aes(x = substep_2_nm, color = conditions), show.legend = FALSE, pad = FALSE)+
  xlab("Displacement (nm)")+
  ylab("Cumulative Probability")+
  ggtitle("Substep 2")+
  scale_color_manual(values = sim_colorz)

grid_top <- plot_grid(gg_total_step, gg_ton, nrow = 1, labels = c("i", "j"), label_size = 10)
grid_bottom <- plot_grid(gg_substep1, gg_substep2, nrow = 1, labels = c("k", "l"), label_size = 10)


bottom_right <- plot_grid(grid_top, grid_bottom, nrow = 2)

bottom <- plot_grid(sim_traces_and_ee, bottom_right, nrow = 1)

## bottom



png(filename = "img/figure-2.png", width = 180, height = 180, units = "mm", res = 200)
plot_grid(top, bottom, nrow = 2, rel_heights = c(1, 0.8))
dev.off()
