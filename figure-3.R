library(data.table)
library(ggplot2)
library(cowplot)
library(RcppRoll)
library(RColorBrewer)

basesize <- 9
theme_set(theme_cowplot(basesize)+theme(plot.title = element_text(hjust = 0.5, size = 7)))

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

gg_sim_trace <- plot_grid(sim_hitch_trace, sim_no_hitch_trace, labels = c("a", "b"), label_size = 10, nrow = 1)

sim_ee <- readRDS("data/lasertrapr/project_lasertrapr-paper-fig2-simulations/summary/figures/2025-12-31_16-44-39.352536_ensemble-average-plot.rds")+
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

sim_traces_and_ee <- plot_grid(gg_sim_trace, sim_ee, nrow = 2, labels = c(NA, "c"), label_size = 10, rel_heights = c(1, 2))





sim_all_meaured_events <- fread("data/lasertrapr/project_lasertrapr-paper-fig2-simulations/summary/2025-12-22_project_lasertrapr-paper-fig2-simulations_all-measured-events.csv")


seven_norm <- data.frame(x = rnorm(10000, 7, sd = sd(sim_all_meaured_events$displacement_nm)))

emperical_dist <- lasertrapr::fit_normal_variable(sim_all_meaured_events, var = "displacement_nm")


gg_total_step <-
  ggplot(sim_all_meaured_events)+
  ## stat_ecdf(data = seven_norm, aes(x = x),
  ##           color = "black",
  ##           alpha = 0.1,
  ##           linetype = "solid",
  ##           linewidth = 4)+
  stat_ecdf(aes(x = displacement_nm,
                color = conditions),
            show.legend = FALSE,
            pad = FALSE,
            alpha = 0.5,
            linewidth = 1.5)+
  stat_ecdf(data = emperical_dist,
            aes(x = fitted_displacement_nm,
                color = conditions),
            show.legend = FALSE,
            linetype = "dashed",
            linewidth = 0.75,
            pad = FALSE)+
  xlab("Displacement (nm)")+
  ylab("Cumulative Probability")+
  ggtitle("Total Displacement")+
  scale_color_manual(values = sim_colorz)



sim_all_meaured_events$time_on_s <- sim_all_meaured_events$time_on_ms/1000

sim_ton <- lasertrapr::fit_attachment_durations(data = sim_all_meaured_events, colorz = sim_colorz)


gg_ton <-
sim_ton$gg+
  ## xlab("Time (ms)")+
  ylab("Cumulative Probability")+
  ggtitle("Attachment Duration")+
  theme_cowplot(basesize)+
  theme(plot.title = element_text(hjust = 0.5, size = 7),
        legend.position = "none")

gg_ton$layers[[1]]$aes_params$linewidth <- 1.5
gg_ton$layers[[2]]$aes_params$linewidth <- 0.75

gg_ton$layers[[1]]$aes_params$alpha <- 0.5
gg_ton$layers[[2]]$aes_params$alpha <- 1

gg_ton

substeps <- fread("data/lasertrapr/project_lasertrapr-paper-fig2-simulations/summary/2025-12-31_all-substeps-ensemble-average.csv")

emperical_substep1 <- lasertrapr::fit_normal_variable(substeps, var = "substep_1_nm" )
emperical_substep2 <- lasertrapr::fit_normal_variable(substeps, var = "substep_2_nm" )

gg_substep1 <-
  ggplot()+
  stat_ecdf(data = substeps,
            aes(x = substep_1_nm,
                color = conditions),
            linewidth = 1.5,
            alpha = 0.5,
            show.legend = FALSE,
            pad = FALSE)+
  stat_ecdf(data = emperical_substep1,
            aes(x = fitted_substep_1_nm,
                color = conditions),
            linetype = "dashed",
            linewidth = 0.75,
            show.legend = FALSE,
            pad = FALSE)+
  xlab("Displacement (nm)")+
  ylab("Cumulative Probability")+
  ggtitle("Substep 1")+
  scale_color_manual(values = sim_colorz)

gg_substep2 <-
  ggplot()+
  stat_ecdf(data = substeps,
            aes(x = substep_2_nm,
                color = conditions),
            linewidth = 1.5,
            alpha = 0.5,
            show.legend = FALSE,
            pad = FALSE)+
  stat_ecdf(data = emperical_substep2,
            aes(x = fitted_substep_2_nm,
                color = conditions),
            linetype = "dashed",
            linewidth = 0.75,
            show.legend = FALSE,
            pad = FALSE)+
  xlab("Displacement (nm)")+
  ylab("Cumulative Probability")+
  ggtitle("Substep 2")+
  scale_color_manual(values = sim_colorz)

grid_top <- plot_grid(gg_total_step, gg_ton, nrow = 1, labels = c("d", "e"), label_size = 10)
grid_bottom <- plot_grid(gg_substep1, gg_substep2, nrow = 1, labels = c("f", "g"), label_size = 10)


bottom_right <- plot_grid(grid_top, grid_bottom, nrow = 2)

bottom <- plot_grid(sim_traces_and_ee, bottom_right, nrow = 1)

## bottom



png(filename = "img/figure-3-new.png", width = 180, height = 100, units = "mm", res = 200)
bottom
dev.off()
